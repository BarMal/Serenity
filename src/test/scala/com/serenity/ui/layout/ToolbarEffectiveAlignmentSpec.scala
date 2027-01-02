package com.serenity.ui.layout

import com.serenity.TestWorkspaceTrees
import com.serenity.config.{AppMode, HeadingsConfig}
import com.serenity.richtext.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.EditingStateFixtures
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The toolbar's alignment buttons show where the caret's paragraph is aligned: its own alignment, else its heading
  * style's, else left.
  */
class ToolbarEffectiveAlignmentSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val centredHeadings =
    HeadingsConfig().withLevel(1)(_.copy(align = Some(ParagraphAlignment.Center)))

  private def stateWith(paragraph: RichTextParagraph, headings: HeadingsConfig): AppState =
    val bufferId = BufferId(0)
    val paneId   = PaneId(0)
    val document = RichTextDocument(List(paragraph)).normalized
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> synced(Buffer.fromString(bufferId, document.plainText), document)),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        focus = Focus.EditorPane(paneId),
        config = AppState.initial.persisted.config.withAppMode(AppMode.Prose).withHeadingsConfig(headings)
      )
    )

  private def synced(plain: Buffer, document: RichTextDocument): Buffer =
    plain.copy(
      editing = EditingStateFixtures(cursors = List(CursorPosition(0, 0))),
      richText = plain.richText.withSyncedDocument(Some(document), plain.document.contentVersion)
    )

  private def selectedAlignments(state: AppState): List[String] =
    ContextualToolbar.itemsFor(state).collect {
      case button: ContextualToolbarItem.Button if button.id.startsWith("align-") && button.selected => button.id
    }

  private def heading(alignment: Option[ParagraphAlignment]): RichTextParagraph =
    RichTextParagraph(List(RichTextRun("Title")), alignment, ParagraphRole.Heading(1))

  "The alignment buttons" should "show the heading style's alignment on a heading without one of its own" in {
    selectedAlignments(stateWith(heading(None), centredHeadings)) shouldBe List("align-center")
  }

  it should "show an explicit left on a heading against a centred style" in {
    selectedAlignments(stateWith(heading(Some(ParagraphAlignment.Left)), centredHeadings)) shouldBe List("align-left")
  }

  it should "show left on a body paragraph without an alignment of its own" in {
    val body = RichTextParagraph(List(RichTextRun("Prose")))

    selectedAlignments(stateWith(body, centredHeadings)) shouldBe List("align-left")
  }
