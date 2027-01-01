package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.config.SummonConfig
import com.serenity.input.PendingInput
import com.serenity.keystroke.events.{
  MouseButton,
  MouseClick,
  MouseDrag,
  MouseMove,
  MousePress,
  MouseRenderMetrics,
  MouseWheel,
  ScrollLeft,
  ScrollRight
}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.ui.layout.CellMetrics
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What SDL's mouse, wheel, focus and window events become, held against the Swing handler's behaviour for the same
  * gestures. Key numbers come from the SDL headers' output (`SdlGolden`), not from the binding under test.
  */
class SdlInputTranslationSpec extends AnyFlatSpec with Matchers:

  private val code      = (name: String) => SdlGolden(name).toInt
  private val leftShift = code("SDL_KMOD_LSHIFT")

  private val metrics   = CellMetrics(8, 16, 13)
  private val uiMetrics = CellMetrics(10, 20, 15)

  private val settings = SdlInputTranslation.Settings(
    () => metrics,
    () => uiMetrics,
    wheelScrollLines = () => 3,
    SdlKeyGestures.Settings(() => SummonConfig(), () => false)
  )

  private def run(events: SdlEvent*): List[PendingInput] =
    events
      .foldLeft((SdlInputTranslation.State.initial, List.empty[PendingInput])) {
        case ((state, out), event) =>
          val (next, produced) = SdlInputTranslation.step(state, SdlEvent.Stamped(event, 0L), settings)
          (next, out ++ produced)
      }
      ._2

  private def ready(events: PendingInput*): List[PendingInput] = events.toList

  private def move(x: Float, y: Float) = SdlEvent.MouseMotion(x, y, 0f, 0f)

  private def button(down: Boolean, which: Int, clicks: Int = 1, x: Float = 83.9f, y: Float = 35f) =
    SdlEvent.MouseButton(down, which, clicks, x, y)

  private def wheel(x: Float, y: Float, mouseX: Float = 16f, mouseY: Float = 32f) =
    SdlEvent.MouseWheel(x, y, x.toInt, y.toInt, mouseX, mouseY, flipped = false)

  private def shiftDown = SdlEvent.Key(down = true, repeat = false, scancode = 0, key = code("SDLK_LSHIFT"), leftShift)
  private def shiftUp   = SdlEvent.Key(down = false, repeat = false, scancode = 0, key = code("SDLK_LSHIFT"), 0)

  "SdlInputTranslation" should "report a pointer move at the cell and pixel under it" in {
    run(move(83.9f, 35f)) shouldBe ready(PendingInput.Ready(MouseMove(10, 2, Some(83), Some(35))))
  }

  it should "report the pointer in logical pixels where SDL gives it in the desktop's own" in {
    val at2x = settings.copy(units = () => WindowUnits(2.0))
    List(move(167.8f, 70f), button(down = true, which = 1, x = 167.8f, y = 70f), wheel(0f, 1f, 167.8f, 70f))
      .flatMap(event =>
        SdlInputTranslation.step(SdlInputTranslation.State.initial, SdlEvent.Stamped(event, 0L), at2x)._2
      )
      .shouldBe(
        List(
          PendingInput.Ready(MouseMove(10, 2, Some(83), Some(35))),
          PendingInput.Ready(MousePress(10, 2, Some(83), Some(35))),
          PendingInput.Ready(MouseWheel(10, 2, -3, Some(83), Some(35)))
        )
      )
  }

  it should "report a press with the button it was made with" in {
    run(button(down = true, which = 1)).collect { case PendingInput.Ready(p: MousePress) => p.button } shouldBe
      List(MouseButton.Primary)
    run(button(down = true, which = 2)).collect { case PendingInput.Ready(p: MousePress) => p.button } shouldBe
      List(MouseButton.Middle)
    run(button(down = true, which = 3)).collect { case PendingInput.Ready(p: MousePress) => p.button } shouldBe
      List(MouseButton.Secondary)
    run(button(down = true, which = 4)).collect { case PendingInput.Ready(p: MousePress) => p.button } shouldBe
      List(MouseButton.Other)
  }

  it should "report a press at the cell and pixel under it" in {
    run(button(down = true, which = 1)) shouldBe
      ready(PendingInput.Ready(MousePress(10, 2, Some(83), Some(35))))
  }

  it should "report which press of a double click it is" in {
    run(button(down = true, which = 1, clicks = 2)) shouldBe
      ready(PendingInput.Ready(MousePress(10, 2, Some(83), Some(35), clickCount = 2)))
  }

  it should "report motion with a button held as a drag by that button" in {
    run(button(down = true, which = 3), move(90f, 40f)).last shouldBe
      PendingInput.Ready(MouseDrag(11, 2, Some(90), Some(40), button = MouseButton.Secondary))
  }

  it should "report a release with no motion since the press as a click, with its count and the metrics" in {
    run(button(down = true, which = 1, clicks = 2), button(down = false, which = 1, clicks = 2)).last shouldBe
      PendingInput.Ready(
        MouseClick(
          10,
          2,
          Some(83),
          Some(35),
          clickCount = 2,
          renderMetrics = Some(MouseRenderMetrics(metrics, uiMetrics))
        )
      )
  }

  it should "report no click for a release that ends a drag, as Swing reports none" in {
    val out = run(button(down = true, which = 1), move(90f, 40f), button(down = false, which = 1))

    out.collect { case PendingInput.Ready(_: MouseClick) => () } shouldBe empty
  }

  it should "report motion as a move again once the button is released" in {
    run(button(down = true, which = 1), button(down = false, which = 1), move(90f, 40f)).last shouldBe
      PendingInput.Ready(MouseMove(11, 2, Some(90), Some(40)))
  }

  it should "forget a held button when the window loses focus, so its release is not a click" in {
    val out = run(
      button(down = true, which = 1),
      SdlEvent.Window(SdlEvent.WindowKind.FocusLost, 0, 0),
      move(90f, 40f),
      button(down = false, which = 1)
    )

    out.collect { case PendingInput.Ready(_: MouseDrag | _: MouseClick) => () } shouldBe empty
    out.collect { case PendingInput.Ready(m: MouseMove) => m } should have size 1
  }

  it should "carry Shift on a pointer event while a Shift key is held, and drop it once released" in {
    run(shiftDown, move(8f, 16f)).last shouldBe PendingInput.Ready(MouseMove(1, 1, Some(8), Some(16), shiftDown = true))
    run(shiftDown, shiftUp, move(8f, 16f)).last shouldBe PendingInput.Ready(MouseMove(1, 1, Some(8), Some(16)))
  }

  it should "scroll a vertical wheel notch by the configured lines, up as negative lines" in {
    run(wheel(0f, 1f)) shouldBe ready(PendingInput.Ready(MouseWheel(2, 2, -3, Some(16), Some(32))))
    run(wheel(0f, -1f)) shouldBe ready(PendingInput.Ready(MouseWheel(2, 2, 3, Some(16), Some(32))))
  }

  it should "scroll by the wheel setting in force when the notch arrives, not when the translation was set up" in {
    val lines = new AtomicInteger(3)
    val live  = settings.copy(wheelScrollLines = () => lines.get())
    lines.set(7)
    val produced =
      SdlInputTranslation.step(SdlInputTranslation.State.initial, SdlEvent.Stamped(wheel(0f, -1f), 0L), live)._2

    produced shouldBe ready(PendingInput.Ready(MouseWheel(2, 2, 7, Some(16), Some(32))))
  }

  it should "sum the fractions of a notch a trackpad reports until they make one" in {
    run(wheel(0f, -0.5f)) shouldBe empty
    run(wheel(0f, -0.5f), wheel(0f, -0.5f)) shouldBe ready(PendingInput.Ready(MouseWheel(2, 2, 3, Some(16), Some(32))))
  }

  it should "scroll horizontally on the wheel's own horizontal axis" in {
    run(wheel(1f, 0f)) shouldBe ready(PendingInput.Ready(ScrollRight(3)))
    run(wheel(-2f, 0f)) shouldBe ready(PendingInput.Ready(ScrollLeft(6)))
  }

  it should "scroll a vertical wheel horizontally while Shift is held, as Swing does" in {
    run(shiftDown, wheel(0f, -1f)) shouldBe ready(PendingInput.Ready(ScrollRight(3)))
    run(shiftDown, wheel(0f, 1f)) shouldBe ready(PendingInput.Ready(ScrollLeft(3)))
  }

  it should "type a committed character and leave a key press that types nothing to its text event" in {
    run(SdlEvent.TextInput("a")) shouldBe
      ready(PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('a'), Set.empty)))
    run(SdlEvent.Key(down = true, repeat = false, scancode = 0, key = code("SDLK_A"), 0)) shouldBe empty
  }

  it should "produce nothing for window, clipboard and unmodelled events, a resize included" in {
    val resize = SdlEvent.Window(SdlEvent.WindowKind.Resized, 800, 600)
    run(
      resize,
      SdlEvent.Window(SdlEvent.WindowKind.PixelSizeChanged, 1600, 1200),
      SdlEvent.Window(SdlEvent.WindowKind.FocusGained, 0, 0),
      SdlEvent.Window(SdlEvent.WindowKind.MouseEnter, 0, 0),
      SdlEvent.ClipboardUpdate,
      SdlEvent.Unknown(0)
    ) shouldBe empty
  }

end SdlInputTranslationSpec
