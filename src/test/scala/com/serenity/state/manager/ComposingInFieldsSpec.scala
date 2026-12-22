package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.CommandPaletteProbe
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{SharedDictionary, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

/** Text an input method is still composing over a focused field (#2349): it is held beside the field, whose own text,
  * and whatever is searched with it, changes only on commit.
  */
class ComposingInFieldsSpec extends AnyFlatSpec with Matchers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val clauses = List(CompositionClause(0, 1, selected = true))

  private def statesAfter(events: Event*): List[AppState] =
    val manager = StateManager
      .apply(
        LoggerFactory[IO].getLoggerFromName("ComposingInFieldsSpec"),
        dictionaryCache = SharedDictionary.default,
        layoutMeasurerFor = TestMeasure.layoutMeasurerFor
      )
      .unsafeRunSync()
    events.toList.map(event => (manager.applyEvent(event) *> manager.getCurrentState).unsafeRunSync())

  private def after(events: Event*): AppState = statesAfter(events*).last

  "Composing over the command palette" should "hold the pre-edit for it and leave its query and rows alone" in {
    val states              = statesAfter(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", clauses, Some(1)))
    val (opened, composing) = (states(1), states(2))
    composing.focusedFieldPreedit.map(shown => (shown.text, shown.clauses, shown.caret)) shouldBe
      Some(("か", clauses, Some(1)))
    CommandPaletteProbe.picker(composing) shouldBe CommandPaletteProbe.picker(opened)
    composing.runtime.composition shouldBe None
  }

  it should "say the palette, and nothing else, has to be painted again" in {
    val states = statesAfter(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", Nil, None))
    DamageProducer.forTransition(states(1), states(2)) shouldBe
      Damage.Surface(states(2).commandPickerSurface.map(_.id).getOrElse(fail("no palette")))
  }

  it should "end with the commit, which goes into the query" in {
    val state = after(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", Nil, None), ImeCommit("か"))
    state.focusedFieldPreedit shouldBe None
    CommandPaletteProbe.queryText(state) shouldBe Some("か")
  }

  it should "end with a cancel, or when the input method has nothing left" in
    List(ImeCancelled, ImeComposing("", Nil, None)).foreach { ending =>
      val state = after(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", Nil, None), ending)
      state.focusedFieldPreedit shouldBe None
      CommandPaletteProbe.queryText(state) shouldBe Some("")
    }

  it should "not be shown once something else has focus" in {
    val state = after(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", Nil, None), Escape)
    state.focusedFieldPreedit shouldBe None
  }

  it should "take over from a composition the document had" in {
    val state =
      after(InsertChar('x'), ImeComposing("k", Nil, None), ToggleCommandRunner, ImeComposing("か", Nil, None))
    state.runtime.composition shouldBe None
    state.focusedFieldPreedit.map(_.text) shouldBe Some("か")
  }

  "Composing over Find" should "leave the query alone until the commit" in {
    val state = after(InsertChar('x'), OpenFind, ImeComposing("か", Nil, None))
    state.focusedFieldPreedit.map(_.text) shouldBe Some("か")
    state.runtime.uiSurfaces.map(_.content).collect {
      case SurfaceContent.ModalWorkflow(find: Modal.Find) => find.query.text
    } shouldBe List("")
  }

  "Composing over the document" should "hold nothing for a field" in {
    val state = after(InsertChar('x'), ImeComposing("か", Nil, None))
    state.focusedFieldPreedit shouldBe None
    state.runtime.composition.map(_.text) shouldBe Some("か")
  }
