package com.serenity.state.manager

import cats.effect.unsafe.implicits.global
import com.serenity.command.{Command, CommandIntent, RichTextIntent, ViewIntent}
import com.serenity.keystroke.events.{Enter, Escape}
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.ReleasesStateManagers
import com.serenity.ui.layout.{Layout, WorkspaceNode, WorkspaceNodeId, WorkspaceTree}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A question the app asks on the notice strip is answered the way any question is: focused with the focus-notice
  * command, chosen with Enter, dismissed with Escape. The chosen action's command then runs, here reformatting an
  * imported document's headings while another document has the editor (#2628).
  */
class AppQuestionAnswerSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val importedId = BufferId(1)
  private val codeId     = BufferId(2)
  private val paneId     = PaneId(0)

  private val imported: Buffer =
    val document = RichTextDocument(
      List(
        RichTextParagraph(
          List(RichTextRun("Title", RichTextStyle(marks = Set(InlineMark.Bold)))),
          role = ParagraphRole.Heading(1)
        )
      )
    )
    val plain = Buffer.fromString(importedId, document.plainText)
    plain.copy(richText = plain.richText.withSyncedDocument(Some(document), plain.document.contentVersion))

  private val code: Buffer =
    val plain = Buffer.fromString(codeId, "val answer = 42")
    plain.copy(document = plain.document.copy(language = Some(LanguageId.Scala)))

  private val reformat = Command.typed(
    "reformat-imported-headings",
    "Reformat the imported document's headings",
    CommandIntent.RichText(RichTextIntent.ReformatHeadingsIn(importedId))
  )

  private val focusNotice =
    Command.typed("focus-notice", "Focus the notice", CommandIntent.View(ViewIntent.FocusNotice))

  private def askedWhileInCode(state: AppState): AppState =
    val withDocuments = state.copy(
      persisted = state.persisted.copy(
        buffers = Map(importedId -> imported, codeId -> code),
        bufferOrder = List(importedId, codeId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, codeId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(WorkspaceTree(WorkspaceNode.Leaf(WorkspaceNodeId(s"editor-${paneId.value}"), paneId)))
        ),
        focus = Focus.EditorPane(paneId)
      ),
      runtime = state.runtime.copy(nextBufferId = BufferId(3))
    )
    NoticeReducer.asked(
      withDocuments,
      NoticeLevel.Info,
      "1 heading in imported.rtf keeps the formatting it was imported with.",
      List("Reformat Headings" -> Some(reformat), "Keep Formatting" -> None),
      0L
    )

  private def headingRuns(state: AppState): Option[List[RichTextRun]] =
    state.persisted.buffers(importedId).richText.richTextDocument.flatMap(_.paragraphAt(0)).map(_.runs)

  "Answering a question the app asked" should "run the chosen action's command on the document it names" in {
    val stateManager = acquire(StateManagerTestFacade.seededStateManager(askedWhileInCode)).unsafeRunSync()

    stateManager.executeCommand(focusNotice).unsafeRunSync()
    stateManager.applyEvent(Enter).unsafeRunSync()

    val after = stateManager.getCurrentState.unsafeRunSync()
    headingRuns(after) shouldBe Some(List(RichTextRun("Title")))
    after.focusedBufferId shouldBe Some(importedId)
    NoticeReducer.visible(after).flatMap(_.prompt) shouldBe empty
    after.runtime.appQuestions.open shouldBe empty
  }

  it should "change nothing when the question is dismissed" in {
    val stateManager = acquire(StateManagerTestFacade.seededStateManager(askedWhileInCode)).unsafeRunSync()

    stateManager.executeCommand(focusNotice).unsafeRunSync()
    stateManager.applyEvent(Escape).unsafeRunSync()

    val after = stateManager.getCurrentState.unsafeRunSync()
    headingRuns(after) shouldBe Some(
      imported.richText.richTextDocument.flatMap(_.paragraphAt(0)).map(_.runs).toList.flatten
    )
    after.focusedBufferId shouldBe Some(codeId)
    NoticeReducer.visible(after).flatMap(_.prompt) shouldBe empty
    after.runtime.appQuestions.open shouldBe empty
  }
