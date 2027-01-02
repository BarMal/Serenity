package com.serenity.ui.renderer

import java.io.StringWriter

import cats.effect.unsafe.implicits.global
import com.serenity.StateManagerTestSupport
import com.serenity.keystroke.events.*
import com.serenity.state.manager.{DamageProducer, RenderCaches}
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.layout.{CellMetrics, OverlayRow, OverlaySegment, ViewportSize}
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import com.serenity.ui.tui.{TerminalEmulator, TerminalRenderSurface, TuiFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The caret is where typing goes: in the focused field, and in the document when no field has focus. */
class FieldCaretSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private val viewport = ViewportSize(80, 28)
  private val font     = TestFontSpecs.logical("Monospaced", 13f)
  private val metrics  = TestMeasure.cellMetrics(font)

  private def statesAfter(events: Event*): List[AppState] =
    val manager = createStateManager("FieldCaretSpec")
    manager.applyEvent(ResizeEvent(viewport)).unsafeRunSync()
    events.toList.map { event =>
      manager.applyEvent(event).unsafeRunSync()
      manager.getCurrentState.unsafeRunSync()
    }

  final private class Window:

    private val target = new FakeRenderTarget(
      metrics,
      viewport,
      viewport.width * metrics.charWidth,
      viewport.height * metrics.lineHeight,
      DeviceScale(1.0, 1.0),
      keepsItsImage = true
    )

    private val caches: RenderCaches = TestMeasure.renderCaches()

    def carets(state: AppState, damage: Damage = Damage.Everything): List[CaretPaint] =
      val _ = RendererCursorOverlay.renderWithCursorOverlay(
        state,
        target,
        font,
        font,
        font,
        metrics,
        None,
        damage,
        caches,
        SkiaRasterSurfaceFactory
      )
      target.overlayCarets.last

    def picture: Vector[Int] = target.baseOnly.last.argb.toVector

    /** Whether the caret is in the picture the carets go over, where a blink does not take it away. */
    def isSteady(caret: CaretPaint): Boolean =
      val image = target.baseOnly.last
      image.argb(caret.rect.yPx * image.widthPx + caret.rect.xPx) == caret.color.argb

    def blinked(state: AppState, visible: Boolean): List[CaretPaint] =
      val _ =
        RendererCursorOverlay.renderCursorOnly(state, visible, target, font, font, font, metrics, None, caches)
      target.overlayCarets.last

    /** The carets as a window that draws them over its last frame asks for them, as the SDL window does. */
    def caretsOverLastFrame(state: AppState): Option[List[CaretPaint]] =
      RendererCursorOverlay.caretsOver(
        state,
        SurfaceView.sizedOnce(target),
        target.caretCanvases,
        font,
        font,
        font,
        metrics,
        None,
        caches
      )

  "A focused field" should "show the one caret, and move it as text is typed" in {
    for open <- List[Event](OpenFind, ToggleCommandRunner) do
      val List(document, empty, typed) = statesAfter(InsertChar('x'), open, InsertChar('a')): @unchecked
      val window                       = new Window
      val inDocument                   = window.carets(document)
      val inField                      = window.carets(empty)
      val afterTyping                  = window.carets(typed)
      withClue(s"$open: ") {
        List(inDocument, inField, afterTyping).map(_.size) shouldBe List(1, 1, 1)
        inField.head.rect should not be inDocument.head.rect
        afterTyping.head.rect.yPx shouldBe inField.head.rect.yPx
        afterTyping.head.rect.xPx should be > inField.head.rect.xPx
        afterTyping.head.color shouldBe inDocument.head.color
      }
  }

  it should "blink its caret as the document's does" in {
    val state  = statesAfter(InsertChar('x'), OpenFind, InsertChar('a')).last
    val window = new Window
    val shown  = window.carets(state)
    window.blinked(state, visible = false) shouldBe empty
    window.blinked(state, visible = true) shouldBe shown
  }

  it should "keep the one caret when a window draws the carets over a frame it already has" in {
    val List(document, inField) = statesAfter(InsertChar('x'), OpenFind): @unchecked
    val window                  = new Window
    List(document, inField).foreach { state =>
      val shown = window.carets(state)
      shown should have size 1
      window.caretsOverLastFrame(state) shouldBe Some(shown)
    }
    window.caretsOverLastFrame(inField) should not be Some(new Window().carets(document))
  }

  it should "give the caret back to the document when it closes" in {
    val List(document, _, closed) = statesAfter(InsertChar('x'), OpenFind, Escape): @unchecked
    val window                    = new Window
    val before                    = window.carets(document)
    val _                         = window.carets(statesAfter(InsertChar('x'), OpenFind).last)
    window.carets(closed) shouldBe before
  }

  it should "have the terminal's own cursor straight after the text typed in it" in {
    for (typed, cells) <- List("ab" -> 2, "日本" -> 4) do
      val state         = statesAfter((InsertChar('x') :: OpenFind :: typed.toList.map(InsertChar(_)))*).last
      val writer        = new StringWriter()
      val surface       = new TerminalRenderSurface(viewport.width, viewport.height, writer, CellMetrics.cellUnit)
      val _             = TuiFrames.paint(state, surface, viewport, TestMeasure.renderCaches())
      val terminal      = TerminalEmulator.blank(viewport.width, viewport.height).consume(writer.toString)
      val (column, row) = terminal.find(typed).getOrElse(fail(s"'$typed' is not on the screen:\n${terminal.render}"))
      withClue(terminal.render) {
        (terminal.cursor.col, terminal.cursor.row, terminal.cursor.visible) shouldBe (column + cells, row, true)
      }
  }

  "The document's caret" should "be steady while settings are browsed, and gone once a field takes the caret" in {
    val open    = InsertChar('x') :: ToggleCommandRunner :: "settings".toList.map(InsertChar(_)) ::: List(Enter)
    val steps   = open ::: List(InsertChar('f'), DeleteBackward, InsertChar('f'), Escape, Escape, Escape)
    val states  = statesAfter(steps*)
    val window  = new Window
    val whole   = new Window
    val inPlace = window.carets(states.head).head
    val steady = states.zip(states.head :: states).map { (state, before) =>
      val shown = window.carets(state, DamageProducer.forTransition(before, state))
      val _     = whole.carets(state)
      withClue(s"${state.commandRunnerSurface.map(_.content)}: ") {
        shown should have size 1
        window.picture shouldBe whole.picture
        window.isSteady(inPlace) shouldBe (state.hasCommandRunnerDomain && shown.head.rect == inPlace.rect)
      }
      window.isSteady(inPlace)
    }
    steady.drop(open.size - 1).take(4) shouldBe List(true, false, true, false)
  }

  "The caret of a row drawn in segments" should "follow all the measured text before it, the earlier segments included" in {
    val row = OverlayRow(
      plainText = "Settings search: size",
      cursorColumn = Some("Settings search: size".length),
      segments = List(OverlaySegment("Settings search:"), OverlaySegment("size", selected = true))
    )
    val advances = TestMeasure.renderCaches().measuredAdvances
    val ui       = TestFontSpecs.logical("SansSerif", 13f)
    def caretAt(column: Int): Int =
      OverlayRowPainter
        .caretOf(row.copy(cursorColumn = Some(column)), 5, 0, 60, ui, metrics, advances, measuresText = true)
        .map(_.xPx)
        .getOrElse(fail("no caret"))
    val rowStart = metrics.toPixelX(5)
    caretAt("Settings search: ".length) shouldBe rowStart + math.round(advances.advanceOf("Settings search: ", ui))
    caretAt("Settings search: size".length) shouldBe rowStart + math.round(
      advances.advanceOf("Settings search: size", ui)
    )
  }
