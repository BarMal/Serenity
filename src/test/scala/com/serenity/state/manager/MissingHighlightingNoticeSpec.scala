package com.serenity.state.manager

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.config.AppConfigOps.withUnhighlightedCode
import com.serenity.config.{AppConfig, StatusLinePlacement, StatusSegment, UnhighlightedCode}
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Code drawn plain for want of a server says so where the reader can see it: in a notice when no status line names the
  * language.
  */
class MissingHighlightingNoticeSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)

  private val scalaNotice = "Scala: no highlighting, plain text shown"

  private val noStatusLine =
    AppConfig.default.withSyntaxHighlighting(true).withStatusLinePlacement(StatusLinePlacement.Off)

  private val pinnedStatusLine = noStatusLine.withStatusLinePlacement(StatusLinePlacement.Pinned)

  /** The open document in `language`, whose server was found missing, seen through `config`. */
  private def uncoloured(config: AppConfig, language: LanguageId = LanguageId.Scala)(state: AppState): AppState =
    val held   = state.persisted.buffers(bufferId)
    val buffer = held.copy(document = held.document.copy(language = Some(language)))
    val opened = state.copy(persisted =
      state.persisted.copy(config = config, buffers = state.persisted.buffers.updated(bufferId, buffer))
    )
    val missing = SemanticTokensState(unavailableUris = Set(opened.runtime.bufferIndexMemos.uriFor(buffer)))
    opened.copy(runtime = opened.runtime.copy(languageService = LanguageServiceState(semanticTokensState = missing)))

  /** Every notice on screen once each of `changes` has been committed in turn. */
  private def shownAfter(changes: (AppState => AppState)*): List[String] =
    val program =
      for
        modelRef   <- ModelViews.modelOf(AppState.initial)
        operations <- acquire(StateManagerOperationBoundary.create(modelRef, NoOpLogger.impl[IO]))
        _ <- changes.toList.traverse_ { change =>
          operations.dispatch(
            operations.modelCommit.updateValidated(model => Some(model.copy(app = change(model.app))))
          )
        }
        // A notice is posted to the dispatcher, so one more turn there comes after every notice the changes raised.
        _     <- operations.dispatch(IO.unit)
        shown <- ModelViews.appRef(modelRef).get.map(NoticeReducer.visible(_).map(_.message))
      yield shown
    program.unsafeRunSync()

  "Plain code with no status line naming its language" should "be explained by a notice" in {
    shownAfter(uncoloured(noStatusLine)) shouldBe List(scalaNotice)
  }

  it should "be explained when the status line is shown without the language" in {
    shownAfter(uncoloured(pinnedStatusLine.withStatusLineSegments(List(StatusSegment.Position)))) shouldBe List(
      scalaNotice
    )
  }

  it should "be explained once for each language in a session" in {
    val scala  = uncoloured(noStatusLine)
    val python = uncoloured(noStatusLine, LanguageId.Python)
    shownAfter(scala, python, scala, python) should contain theSameElementsAs
      List(scalaNotice, "Python: no highlighting, plain text shown")
  }

  it should "be explained when highlighting is turned on after the server was found missing" in {
    shownAfter(uncoloured(noStatusLine.withSyntaxHighlighting(false)), uncoloured(noStatusLine)) shouldBe
      List(scalaNotice)
  }

  "No notice" should "be shown while the status line names the language" in {
    shownAfter(uncoloured(pinnedStatusLine)) shouldBe empty
  }

  it should "be shown while highlighting is off" in {
    shownAfter(uncoloured(noStatusLine.withSyntaxHighlighting(false))) shouldBe empty
  }

  it should "be shown while the code is muted, which says it already" in {
    shownAfter(uncoloured(noStatusLine.withUnhighlightedCode(UnhighlightedCode.Muted))) shouldBe empty
  }

  it should "be shown for Markdown, which the editor colours itself" in {
    shownAfter(uncoloured(noStatusLine, LanguageId.Markdown)) shouldBe empty
  }
