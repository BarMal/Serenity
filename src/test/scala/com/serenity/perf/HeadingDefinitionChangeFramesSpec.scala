package com.serenity.perf

import com.serenity.config.{AppConfig, AppMode, HeadingLevelConfig, MarkdownViewMode}
import com.serenity.frontend.FrontendCapabilities
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.TestMeasure
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A heading level's definition, changed while a document is open, restyles the headings already in it at once (#2628):
  * the frame drawn for the change, told only what the change damaged and over the previous frame's pixels, is the frame
  * a cold repaint draws, and it differs from the frame before. A heading whose text carries its own size keeps it, as
  * designed, until Reformat Headings to Current Styles removes it.
  */
class HeadingDefinitionChangeFramesSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val italic: HeadingLevelConfig => HeadingLevelConfig = _.copy(italic = Some(true))
  private val larger: HeadingLevelConfig => HeadingLevelConfig = _.copy(size = Some(3.0f))

  private def onLaptop(state: AppState, config: AppConfig): AppState =
    state.copy(
      persisted = state.persisted.copy(config = config),
      runtime = state.runtime.copy(
        capabilities = FrontendCapabilities.gui,
        viewportSize = Some(LaptopFrameBenchmarks.viewport)
      )
    )

  private def markdown(view: MarkdownViewMode): AppState =
    onLaptop(
      BenchmarkFixtures.editorState("# Alpha\n\nbody text", Some(LanguageId.Markdown)),
      AppConfig.default.withAppMode(AppMode.Prose).withMarkdownViewMode(view).withSyntaxHighlighting(true)
    )

  private def richText(heading: RichTextRun): AppState =
    onLaptop(
      BenchmarkFixtures.editorStateForRichDocument(
        RichTextDocument(
          List(
            RichTextParagraph(List(heading), role = ParagraphRole.Heading(1)),
            RichTextParagraph(List(RichTextRun("body text")))
          )
        )
      ),
      AppConfig.default
    )

  private def changed(state: AppState, edit: HeadingLevelConfig => HeadingLevelConfig): AppState =
    val config = state.persisted.config
    state.copy(persisted =
      state.persisted.copy(config = config.withHeadingsConfig(config.headingsConfig.withLevel(1)(edit)))
    )

  private def cold(state: AppState): Array[Int] =
    LaptopFrameBenchmarks
      .renderedFrame(state, TestMeasure.renderCaches(), LaptopFrameBenchmarks.frameImage(), cursorVisible = false)
      .rgbPixels
      .clone()

  private def differing(a: Array[Int], b: Array[Int]): Int = a.indices.count(index => a(index) != b(index))

  /** Pixels the incremental frame for the change gets wrong, and pixels the change moves in a cold repaint. */
  private def frames(before: AppState, edit: HeadingLevelConfig => HeadingLevelConfig): (Int, Int) =
    val after   = changed(before, edit)
    val window  = LaptopFrameBenchmarks.PersistingFrames()
    val _       = window.render(before, Damage.Everything)
    val drawn   = window.render(after, DamageProducer.forTransition(before, after)).rgbPixels.clone()
    val repaint = cold(after)
    (differing(drawn, repaint), differing(cold(before), repaint))

  "Changing a heading level" should "restyle the heading of a Markdown document in each view that styles it" in {
    val views = List(
      (MarkdownViewMode.Source, italic),
      (MarkdownViewMode.SplitPreview, italic),
      (MarkdownViewMode.LivePreview, italic),
      (MarkdownViewMode.LivePreview, larger),
      (MarkdownViewMode.Read, italic),
      (MarkdownViewMode.Read, larger)
    )
    views.zipWithIndex.foreach {
      case ((view, edit), index) =>
        val (stale, moved) = frames(markdown(view), edit)
        withClue(s"$view, change ${index + 1}: ") {
          stale shouldBe 0
          moved should be > 0
        }
    }
  }

  it should "restyle a rich-text heading" in
    List(italic, larger).zipWithIndex.foreach { (edit, index) =>
      val (stale, moved) = frames(richText(RichTextRun("Alpha")), edit)
      withClue(s"change ${index + 1}: ") {
        stale shouldBe 0
        moved should be > 0
      }
    }

  it should "leave a heading's own size until Reformat Headings removes it" in {
    val imported      = richText(RichTextRun("Alpha", RichTextStyle(fontSize = Some(20.0f))))
    val (stale, kept) = frames(imported, larger)
    stale shouldBe 0
    kept shouldBe 0

    val reformatted =
      imported.copy(persisted = imported.persisted.copy(buffers = imported.persisted.buffers.view.mapValues { buffer =>
        buffer.copy(richText =
          buffer.richText.copy(richTextDocument = buffer.richText.richTextDocument.map(_.reformatHeadings().document))
        )
      }.toMap))
    val (staleAfter, moved) = frames(reformatted, larger)
    staleAfter shouldBe 0
    moved should be > 0
  }
