package com.serenity.lsp

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.{Enter, Escape, InsertChar, MoveRight, RunCommand}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.{AwaitCondition, ReleasesStateManagers, TestMeasure}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** What a language server's question does on its way through a composed `StateManager` (#1847): the notice it is shown
  * as takes the keyboard once the focus-notice command is run, and the key that answers it comes back out of the LSP
  * effect stream.
  */
class LspNoticeRoutingSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance           = Balance.default
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val promptId = NoticePromptId(5)

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New build detected.",
    prompt = Some(NoticePrompt(promptId, List("Import build", "Not now")))
  )

  private def asked: StateManager =
    val manager =
      acquire(
        StateManager
          .apply(
            LoggerFactory[IO].getLogger(using LoggerName("LspNoticeRoutingSpec")),
            layoutMeasurerFor = TestMeasure.layoutMeasurerFor
          )
      )
        .unsafeRunSync()
    manager.lspEffectSource.notices.show(question).unsafeRunSync()
    awaitQuestion(manager)(_.nonEmpty)
    manager

  private def focused: StateManager =
    val manager = asked
    manager.applyEvent(RunCommand("focus-notice")).unsafeRunSync()
    manager

  private def typedText(manager: StateManager): Option[String] =
    manager.getCurrentState.unsafeRunSync().activeBuffer.map(_.document.content.collect())

  private def awaitQuestion(manager: StateManager)(ready: List[Notice] => Boolean): List[Notice] =
    AwaitCondition
      .awaitValue(manager.getCurrentState.map(NoticeReducer.visible))(ready)
      .timeout(10.seconds)
      .unsafeRunSync()

  private def answered(manager: StateManager): List[LspEffect] =
    manager.lspEffectSource.lspEffectStream.take(1).timeout(5.seconds).compile.toList.unsafeRunSync()

  "A language server's question" should "leave the keyboard with the editor when it is shown" in {
    val manager = asked

    manager.getCurrentState.unsafeRunSync().activeSurface shouldBe None
  }

  it should "take the keyboard when the focus-notice command is run" in {
    val manager = focused

    manager.getCurrentState.unsafeRunSync().activeSurface.map(_.content) match
      case Some(SurfaceContent.Notice(shown, _)) => shown.message shouldBe question.message
      case other                                 => fail(s"the question does not hold focus: $other")
  }

  it should "send the highlighted action back to the language server on Enter" in {
    val manager = focused

    manager.applyEvent(MoveRight).unsafeRunSync()
    manager.applyEvent(Enter).unsafeRunSync()

    answered(manager) shouldBe List(LspEffect.MessageRequestAnswered(promptId, Some(1)))
    awaitQuestion(manager)(_.isEmpty) shouldBe empty
    manager.getCurrentState.unsafeRunSync().persisted.focus shouldBe a[Focus.EditorPane]
  }

  it should "send a dismissal back on Escape" in {
    val manager = focused

    manager.applyEvent(Escape).unsafeRunSync()

    answered(manager) shouldBe List(LspEffect.MessageRequestAnswered(promptId, None))
    awaitQuestion(manager)(_.isEmpty) shouldBe empty
  }

  it should "stay open, and answer nothing, while the user types or presses Enter for the editor" in {
    val manager = asked

    manager.applyEvent(InsertChar('x')).unsafeRunSync()
    manager.applyEvent(Enter).unsafeRunSync()

    NoticeReducer.visible(manager.getCurrentState.unsafeRunSync()) shouldBe List(question)
    manager.lspEffectSource.lspEffectStream.interruptAfter(300.millis).compile.toList.unsafeRunSync() shouldBe empty
  }

  it should "leave the screen without an answer when its server stops waiting" in {
    val manager = asked

    manager.lspEffectSource.notices.withdraw(promptId).unsafeRunSync()

    awaitQuestion(manager)(_.isEmpty) shouldBe empty
    manager.lspEffectSource.lspEffectStream.interruptAfter(300.millis).compile.toList.unsafeRunSync() shouldBe empty
  }

  it should "let typing reach the editor while it is not focused" in {
    val manager = asked
    val before  = typedText(manager)

    manager.applyEvent(InsertChar('x')).unsafeRunSync()

    typedText(manager) should not be before
  }

  it should "keep typing out of the editor while it is focused" in {
    val manager = focused
    val before  = typedText(manager)

    manager.applyEvent(InsertChar('x')).unsafeRunSync()

    typedText(manager) shouldBe before
    NoticeReducer.visible(manager.getCurrentState.unsafeRunSync()) shouldBe List(
      question.copy(prompt = question.prompt.map(_.copy(highlighted = Some(0))))
    )
  }

  it should "leave focus without answering when the focus-notice command is run again" in {
    val manager = focused

    manager.applyEvent(RunCommand("focus-notice")).unsafeRunSync()

    manager.getCurrentState.unsafeRunSync().persisted.focus shouldBe a[Focus.EditorPane]
    NoticeReducer.visible(manager.getCurrentState.unsafeRunSync()).map(_.message) shouldBe List(question.message)
    manager.lspEffectSource.lspEffectStream.interruptAfter(300.millis).compile.toList.unsafeRunSync() shouldBe empty
  }

  it should "ignore the focus-notice command when there is no question" in {
    val manager = acquire(
      StateManager
        .apply(
          LoggerFactory[IO].getLogger(using LoggerName("LspNoticeRoutingSpec")),
          layoutMeasurerFor = TestMeasure.layoutMeasurerFor
        )
    )
      .unsafeRunSync()

    manager.applyEvent(RunCommand("focus-notice")).unsafeRunSync()

    manager.getCurrentState.unsafeRunSync().persisted.focus shouldBe a[Focus.EditorPane]
  }
