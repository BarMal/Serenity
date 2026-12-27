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

/** Text that arrives whole -- an input method's commit, or a terminal's decoded text -- goes where the same characters
  * typed would go: into the focused field, or the document when the document has focus (#2349).
  */
class CommittedTextInFieldsSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private def after(events: Event*): AppState =
    val manager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLoggerFromName("CommittedTextInFieldsSpec"),
          dictionaryCache = SharedDictionary.default,
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
    )
      .unsafeRunSync()
    events.foreach(event => manager.applyEvent(event).unsafeRunSync())
    manager.getCurrentState.unsafeRunSync()

  private def findQuery(state: AppState): Option[String] =
    state.runtime.uiSurfaces.map(_.content).collectFirst {
      case SurfaceContent.ModalWorkflow(find: Modal.Find) =>
        find.query.text
    }

  private def documents(state: AppState): List[String] =
    state.persisted.buffers.values.toList.map(_.document.content.collect())

  "An input method's commit" should "go into the command palette when it has focus" in {
    val state = after(InsertChar('x'), ToggleCommandRunner, ImeCommit("漢字"))
    CommandPaletteProbe.queryText(state) shouldBe Some("漢字")
    documents(state) shouldBe List("x")
  }

  it should "go into the find box, keeping a character outside the basic plane whole" in
    (findQuery(after(InsertChar('x'), OpenFind, ImeCommit("𠮷野"))) shouldBe Some("𠮷野"))

  it should "still be one insertion in the document when the document has focus" in {
    val state = after(InsertChar('x'), ImeCommit("漢字"))
    documents(state) shouldBe List("x漢字")
  }

  it should "leave no pre-edit behind in the document it was composed over" in {
    val state = after(InsertChar('x'), ImeComposing("か", Nil, None), ToggleCommandRunner, ImeCommit("か"))
    state.runtime.composition shouldBe None
    CommandPaletteProbe.queryText(state) shouldBe Some("か")
  }

  "A cancelled composition" should "leave no pre-edit behind either" in
    (after(InsertChar('x'), ImeComposing("か", Nil, None), ToggleCommandRunner, ImeCancelled).runtime.composition
      shouldBe None)

  "Text a terminal sends whole" should "go into the focused field too" in {
    val state = after(InsertChar('x'), ToggleCommandRunner, InsertText("𠮷"))
    CommandPaletteProbe.queryText(state) shouldBe Some("𠮷")
    documents(state) shouldBe List("x")
  }
