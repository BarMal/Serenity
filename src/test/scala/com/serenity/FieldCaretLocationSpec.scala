package com.serenity

import java.awt.{Dimension, GraphicsEnvironment, Rectangle}
import javax.swing.SwingUtilities

import cats.effect.unsafe.implicits.global
import com.serenity.config.WindowChromeMode
import com.serenity.keystroke.events.*
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{DisplayExclusive, TestFonts, TestMeasure}
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.renderer.RendererCursorOverlay
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import com.serenity.ui.terminal.SwingWindow
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where the window tells the input method the text being entered is, which is where its candidate window goes (#2349):
  * the focused field's caret, and the document's when the document has focus. Needs a display.
  */
class FieldCaretLocationSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val cells = CellMetrics(8, 16, 13)
  private val font  = TestFonts.monospaced(13f)

  private def settle(): Unit =
    SwingUtilities.invokeAndWait(() => ())
    SwingUtilities.invokeAndWait(() => ())

  /** The caret in canvas pixels, as each state in turn is shown by one window. */
  private def caretsOf(states: List[AppState]): List[Rectangle] =
    assume(!GraphicsEnvironment.isHeadless, "A caret's place on screen needs a real window, which needs a display")
    DisplayExclusive:
      val window = new SwingWindow(
        new Dimension(640, 480),
        cells,
        WindowChromeMode.Custom,
        cells,
        env = Map("XDG_SESSION_TYPE" -> "x11")
      )
      val caches = TestMeasure.renderCaches()
      try
        window.start()
        settle()
        states.map { state =>
          val _ = RendererCursorOverlay.renderWithCursorOverlay(
            state,
            window,
            font,
            font,
            font,
            cells,
            None,
            Damage.Everything,
            caches,
            SkiaRasterSurfaceFactory
          )
          settle()
          val location = window.canvas.getInputMethodRequests.getTextLocation(null)
          val origin   = window.canvas.getLocationOnScreen
          new Rectangle(location.x - origin.x, location.y - origin.y, location.width, location.height)
        }
      finally
        window.stop()
        settle()

  private def statesAfter(events: Event*): List[AppState] =
    val manager = createStateManager("FieldCaretLocationSpec")
    manager.applyEvent(ResizeEvent(ViewportSize(80, 28))).unsafeRunSync()
    events.toList.map { event =>
      manager.applyEvent(event).unsafeRunSync()
      manager.getCurrentState.unsafeRunSync()
    }

  "The input method" should "be told the caret of the field that has focus, as it moves" in {
    val states = statesAfter(InsertChar('x'), OpenFind, InsertChar('a'), ImeComposing("かな", Nil, None))
    val List(document, empty, typed, composing) = caretsOf(states): @unchecked
    empty.y should be > document.y
    typed.y shouldBe empty.y
    typed.x should be > empty.x
    composing.x should be > typed.x
  }

  it should "be told the document's caret again once the field has gone" in {
    val states                           = statesAfter(InsertChar('x'), OpenFind, Escape)
    val List(document, field, afterward) = caretsOf(states): @unchecked
    field should not be document
    afterward shouldBe document
  }
