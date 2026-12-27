package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.CommandPaletteProbe
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

/** Text an input method is still composing over a focused field (#2349): it is held beside the field, whose own text,
  * and whatever is searched with it, changes only on commit.
  */
class ComposingInFieldsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val clauses = List(CompositionClause(0, 1, selected = true))

  private def after(events: Event*): AppState =
    val manager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLoggerFromName("ComposingInFieldsSpec"),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
    )
      .unsafeRunSync()
    events.foreach(event => manager.applyEvent(event).unsafeRunSync())
    manager.getCurrentState.unsafeRunSync()

  "Composing over the command palette" should "hold the pre-edit for it and leave its query alone" in {
    val state = after(InsertChar('x'), ToggleCommandRunner, ImeComposing("か", clauses, Some(1)))
    state.focusedFieldPreedit.map(shown => (shown.text, shown.clauses, shown.caret)) shouldBe
      Some(("か", clauses, Some(1)))
    CommandPaletteProbe.queryText(state) shouldBe Some("")
    state.runtime.composition shouldBe None
  }

  it should "change nothing but the pre-edit, so the rows stay, and paint only the palette again" in {
    val opened    = after(InsertChar('x'), ToggleCommandRunner)
    val composing = FocusScopes.withFieldComposing(ImeComposing("か", Nil, None), opened)
    composing.copy(runtime = composing.runtime.copy(fieldPreedit = None)) shouldBe opened
    DamageProducer.forTransition(opened, composing) shouldBe
      Damage.Surface(opened.commandPickerSurface.map(_.id).getOrElse(fail("no palette")))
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
