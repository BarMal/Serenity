package com.serenity

import cats.effect.IO
import com.serenity.config.{AppConfig, HeadingsConfig, MarkdownViewMode}
import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.{Layout, ViewportSize}
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.{HeadingColour, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Text Body Focus dims a heading outside the active body toward the muted colour by half rather than replacing its
  * colour, so a coloured heading stays recognisable; a heading in the text colour has no colour of its own to keep and
  * dims as body text does. Colours are the default theme's (Harbour): accent 0xfff2c94c, muted 0xff8fa1b3.
  */
class FocusDimmedHeadingColourSpec extends AnyFlatSpec with Matchers:

  given Balance    = Balance.default
  given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val accent: RenderColor       = RenderColor.fromArgb(0xfff2c94c)
  private val dimmedAccent: RenderColor = RenderColor.fromArgb(0xffc1b580)
  private val muted: RenderColor        = RenderColor.fromArgb(0xff8fa1b3)

  private val names = List("Alpha", "Bravo", "Charlie")
  private val font  = TestFontSpecs.logical("SansSerif", 12f)

  private val accentHeadings =
    HeadingsConfig().withLevel(1)(_.copy(colour = Some(HeadingColour.Accent)))

  private def focused(headings: HeadingsConfig): AppConfig =
    ChromeOn.config.withLineNumbers(false).withoutStatusLine.withFocusedTextBody(true).withHeadingsConfig(headings)

  private val richDocument = RichTextDocument(names.flatMap { name =>
    List(
      RichTextParagraph(List(RichTextRun(name)), role = ParagraphRole.Heading(1)),
      RichTextParagraph(List(RichTextRun(s"Body under $name.")), role = ParagraphRole.Body)
    )
  })

  private val markdown = names.map(name => s"# $name\nBody under $name.").mkString("\n\n")

  private def render(buffer: Buffer, config: AppConfig): MockRenderSurface =
    val paneId = PaneId(0)
    val state = ChromeOn.initial.copy(
      persisted = ChromeOn.initial.persisted.copy(
        buffers = Map(buffer.id -> buffer),
        bufferOrder = List(buffer.id),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, buffer.id)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.default,
        config = config
      )
    )
    val viewportSize = ViewportSize(120, 30)
    val surface      = new MockRenderSurface(viewportSize.width, viewportSize.height)
    RendererEntryPoints.render(
      state,
      cursorVisible = true,
      surface,
      viewportSize,
      font,
      font,
      TestMeasure.cellMetrics(font),
      None,
      TestMeasure.renderCaches()
    )
    surface

  private def richBuffer(caret: CursorPosition): Buffer =
    val base = Buffer.fromString(BufferId(1), richDocument.plainText)
    base.copy(
      editing = EditingState(List(caret)),
      viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = 100, visibleLines = 20),
      richText = RichTextState(richTextDocument = Some(richDocument))
    )

  private def markdownBuffer(caret: CursorPosition): Buffer =
    val base = Buffer.fromString(BufferId(1), markdown)
    base.copy(
      document = base.document.copy(language = Some(LanguageId.Markdown)),
      editing = EditingState(List(caret)),
      viewport = Viewport(topLine = 0, leftColumn = 0, visibleColumns = 100, visibleLines = 20)
    )

  /** The colours the runs drawing `text` were in. Markdown source draws a heading's text apart from its `#` marker. */
  private def coloursOf(surface: MockRenderSurface, text: String): Set[RenderColor] =
    surface.drawRunPxCalls.filter(call => call.s.trim == text).map(_.foreground).toSet

  "Text Body Focus in rich text" should "dim an accent heading outside the active body by half toward muted" in {
    val surface = render(richBuffer(CursorPosition(5, 0)), focused(accentHeadings))

    names.foreach(name => withClue(name)(coloursOf(surface, name) shouldBe Set(dimmedAccent)))
    coloursOf(surface, "Body under Alpha.") shouldBe Set(muted)
  }

  it should "keep the accent on the heading the caret is in" in {
    val surface = render(richBuffer(CursorPosition(4, 0)), focused(accentHeadings))

    coloursOf(surface, "Charlie") shouldBe Set(accent)
    coloursOf(surface, "Alpha") shouldBe Set(dimmedAccent)
  }

  it should "dim a heading in the text colour exactly as body text" in {
    val surface = render(richBuffer(CursorPosition(5, 0)), focused(HeadingsConfig()))

    names.foreach(name => withClue(name)(coloursOf(surface, name) shouldBe Set(muted)))
  }

  "Text Body Focus in Markdown" should "dim an accent heading outside the active body by half toward muted in source" in {
    val config  = focused(accentHeadings).withSyntaxHighlighting(true).withMarkdownViewMode(MarkdownViewMode.Source)
    val surface = render(markdownBuffer(CursorPosition(6, 2)), config)

    List("Alpha", "Bravo").foreach(name => withClue(name)(coloursOf(surface, name) shouldBe Set(dimmedAccent)))
    coloursOf(surface, "Charlie") shouldBe Set(accent)
  }

  it should "dim an accent heading outside the active body by half toward muted in a live preview" in {
    val config =
      focused(accentHeadings).withSyntaxHighlighting(true).withMarkdownViewMode(MarkdownViewMode.LivePreview)
    val surface = render(markdownBuffer(CursorPosition(6, 2)), config)

    List("Alpha", "Bravo").foreach(name => withClue(name)(coloursOf(surface, name) shouldBe Set(dimmedAccent)))
    coloursOf(surface, "Charlie") shouldBe Set(accent)
  }
