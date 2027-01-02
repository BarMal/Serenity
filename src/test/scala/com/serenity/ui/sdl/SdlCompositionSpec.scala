package com.serenity.ui.sdl

import com.serenity.config.SummonConfig
import com.serenity.input.PendingInput
import com.serenity.keystroke.events.{Event, ImeCancelled, ImeCommit, ImeComposing}
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}
import com.serenity.state.models.CompositionClause
import com.serenity.ui.layout.CellMetrics
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What an input method does in an SDL window, as the editor's events. The orders are those SDL's Wayland code sends:
  * it passes on a pre-edit and a commit as the compositor sends them, then an empty pre-edit if the update had none.
  */
class SdlCompositionSpec extends AnyFlatSpec with Matchers:

  private val cells = CellMetrics(8, 16, 13)

  private val settings = SdlInputTranslation.Settings(
    () => cells,
    () => cells,
    wheelScrollLines = () => 3,
    SdlKeyGestures.Settings(() => SummonConfig(), () => false)
  )

  private def editing(text: String, start: Int = -1, length: Int = -1): SdlEvent =
    SdlEvent.TextEditing(text, start, length)
  private def text(committed: String): SdlEvent = SdlEvent.TextInput(committed)

  /** The events each batch turns into, what is left owing at a batch's end included. */
  private def translated(batches: List[SdlEvent]*): List[List[Event]] =
    batches.toList
      .foldLeft((SdlInputTranslation.State.initial, List.empty[List[PendingInput]])) {
        case ((start, done), batch) =>
          val (reached, inputs) = batch.foldLeft((start, List.empty[PendingInput])) {
            case ((state, taken), event) =>
              val (next, produced) = SdlInputTranslation.step(state, SdlEvent.Stamped(event, 0L), settings)
              (next, taken ++ produced)
          }
          val (settled, owed) = SdlInputTranslation.settle(reached)
          (settled, done :+ (inputs ++ owed))
      }
      ._2
      .map(_.collect { case PendingInput.Ready(event) => event })

  private def composing(whole: String, caret: Option[Int] = None): ImeComposing =
    ImeComposing(whole, List(CompositionClause(0, whole.length, false)), caret)

  "Text being composed in an SDL window" should "be shown as it changes, with the input method's caret" in {
    translated(List(editing("k", 1, 0)), List(editing("ka", 1, 0))) shouldBe
      List(List(composing("k", Some(1))), List(composing("ka", Some(1))))
  }

  it should "mark the clause the input method is converting, and put the caret after it" in {
    translated(List(editing("abcdef", 2, 3))) shouldBe List(
      List(
        ImeComposing(
          "abcdef",
          List(CompositionClause(0, 2, false), CompositionClause(2, 5, true), CompositionClause(5, 6, false)),
          Some(5)
        )
      )
    )
  }

  it should "count what SDL counts in characters as the editor counts it" in {
    translated(List(editing("😀ab", 1, 1))) shouldBe List(
      List(
        ImeComposing(
          "😀ab",
          List(CompositionClause(0, 2, false), CompositionClause(2, 3, true), CompositionClause(3, 4, false)),
          Some(3)
        )
      )
    )
  }

  it should "stay inside the text when SDL points past its end" in {
    translated(List(editing("ab", 1, 9))) shouldBe
      List(List(ImeComposing("ab", List(CompositionClause(0, 1, false), CompositionClause(1, 2, true)), Some(2))))
    translated(List(editing("ab", 7, 0))) shouldBe List(List(composing("ab", Some(2))))
  }

  it should "be committed as one edit" in {
    translated(List(editing("kanji")), List(text("漢字"), editing(""))) shouldBe
      List(List(composing("kanji")), List(ImeCommit("漢字")))
  }

  it should "be committed when the input method clears it first" in {
    translated(List(editing("kanji")), List(editing(""), text("漢字"))) shouldBe
      List(List(composing("kanji")), List(ImeCommit("漢字")))
  }

  it should "go on after a commit when the input method composes the next word at once" in {
    // sway sends the new pre-edit ahead of the commit it follows; other compositors may send it after.
    translated(List(editing("kan")), List(editing("ji"), text("漢"))) shouldBe
      List(List(composing("kan")), List(composing("ji"), ImeCommit("漢"), composing("ji")))
    translated(List(editing("kan")), List(text("漢"), editing("ji"))) shouldBe
      List(List(composing("kan")), List(ImeCommit("漢"), composing("ji")))
  }

  it should "be cancelled when the input method drops it" in {
    translated(List(editing("k")), List(editing(""))) shouldBe List(List(composing("k")), List(ImeCancelled))
  }

  it should "be cancelled when the window loses the focus" in {
    val lost = SdlEvent.Window(SdlEvent.WindowKind.FocusLost, 0, 0)
    translated(List(editing("k")), List(lost), List(editing(""))) shouldBe
      List(List(composing("k")), List(ImeCancelled), Nil)
  }

  it should "be settled before a click that comes after it" in {
    val press          = SdlEvent.MouseButton(down = true, button = 1, clicks = 1, x = 8f, y = 16f)
    val List(_, after) = translated(List(editing("k")), List(editing(""), press)): @unchecked
    after.head shouldBe ImeCancelled
    after should have size 2
  }

  "Text typed with nothing being composed" should "still be keystrokes, whatever empty pre-edits come with it" in {
    val (state, inputs) =
      SdlInputTranslation.step(SdlInputTranslation.State.initial, SdlEvent.Stamped(text("a"), 0L), settings)
    inputs shouldBe List(PendingInput.Keystroke(KeyStrokeInfo(InputKey.Character, Some('a'), Set.empty)))
    val (after, nothing) = SdlInputTranslation.step(state, SdlEvent.Stamped(editing(""), 0L), settings)
    nothing shouldBe empty
    SdlInputTranslation.settle(after)._2 shouldBe empty
  }
