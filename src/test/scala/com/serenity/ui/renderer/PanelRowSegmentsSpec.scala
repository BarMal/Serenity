package com.serenity.ui.renderer

import java.nio.file.Path

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfig
import com.serenity.state.models.{SurfaceContent, SurfaceId, SurfacePresentation, UiSurface}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a docked panel's row says beside its name: a section's words, a folder's loading and its failure, each in its
  * own place and colour.
  */
class PanelRowSegmentsSpec extends AnyFlatSpec with Matchers:

  private val font        = TestFontSpecs.logical("SansSerif", 13f)
  private val cellMetrics = TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 12f))
  private val rect        = LayoutRect(2, 2, 40, 24)
  private val content     = SurfaceFrameLayout(rect).contentRect
  private val theme       = Theme.dark
  private val insetPx     = SurfaceTextInset.px(AppConfig.default)

  private val measure = PinnedPanelRenderer.PanelTextMeasure(
    font,
    MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())
  )

  private def drawn(shown: SurfaceContent, measured: Boolean = true): MockRenderSurface =
    val surface = new MockRenderSurface(60, 30, measuresText = measured)
    PinnedPanelRenderer.render(
      surface,
      PinnedPanelViewModel.resolve(UiSurface(SurfaceId("panel"), shown, SurfacePresentation.Docked), rect),
      theme,
      AppConfig.default,
      cellMetrics,
      measure = Option.when(measured)(measure)
    )
    surface

  private def heading(name: String, line: Int, words: Option[Int]): Symbol =
    Symbol(name, SymbolKind.Heading, Location(line, 0), level = Some(1), words = words)

  private val tide  = heading("The tide", 0, Some(1364))
  private val pilot = heading("The pilot", 9, Some(840))

  private def run(surface: MockRenderSurface, text: String): surface.DrawRunPxCall =
    surface.drawRunPxCalls.find(_.s == text).getOrElse(fail(s"'$text' is not among ${surface.drawRunPxCalls.map(_.s)}"))

  private def cells(surface: MockRenderSurface, row: Int): String =
    (content.x until content.right).map(surface.getChar(_, content.y + row)).mkString

  "An outline row" should "end in its section's words, as far from the right edge as its heading is from the left" in {
    val surface = drawn(SurfaceContent.Outline(List(tide, pilot)))
    val words   = run(surface, "1,364")

    run(surface, "The tide").yPx shouldBe words.yPx
    (words.xPx + words.bgWidthPx).toDouble shouldBe cellMetrics.toPixelX(content.right) - 2 * insetPx +- 1.0
  }

  it should "end in them on a cell grid too" in {
    val surface = drawn(SurfaceContent.Outline(List(tide, pilot)), measured = false)

    cells(surface, 0) shouldBe "The tide".padTo(content.width - 5, ' ') + "1,364"
  }

  it should "keep its heading whole, and leave its words out, when there is no room for both" in {
    val long = "A heading nearly as wide as the panel"
    val grid = drawn(SurfaceContent.Outline(List(tide.copy(name = long))), measured = false)
    val wide = drawn(SurfaceContent.Outline(List(tide.copy(name = long + " " + long))))

    cells(grid, 0) shouldBe long.padTo(content.width, ' ')
    wide.drawRunPxCalls.map(_.s) should not contain "1,364"
  }

  it should "show its words as it shows its heading while it is selected" in {
    val surface = drawn(SurfaceContent.Outline(List(tide, pilot), Some(pilot.location)), measured = false)
    val styled  = drawn(SurfaceContent.Outline(List(tide, pilot), Some(pilot.location)))

    surface.getFg(content.right - 1, content.y + 1) shouldBe theme.selection.foreground
    surface.getBg(content.right - 1, content.y + 1) shouldBe theme.selection.background
    run(styled, "840").activeStyle shouldBe TextStyle.bold
    run(styled, "1,364").activeStyle shouldBe TextStyle.normal
  }

  "A book outline's source" should "be muted, with its words" in {
    val source  = Symbol("one.md", SymbolKind.Source, Location(0, 0), words = Some(2204))
    val surface = drawn(SurfaceContent.Outline(List(source, tide)), measured = false)

    cells(surface, 0) shouldBe "one.md".padTo(content.width - 5, ' ') + "2,204"
    surface.getFg(content.x, content.y) shouldBe theme.muted
    surface.getFg(content.right - 1, content.y) shouldBe theme.muted
    surface.getFg(content.x, content.y + 1) shouldBe theme.panel.foreground
  }

  private val root = Path.of("/book")

  private val tree = DirectoryTreeData(
    root,
    entries = Map(root -> List("drafts", "old").map(name => DirEntry(root.resolve(name), name, isDirectory = true))),
    expandedPaths = Set(root.resolve("drafts"), root.resolve("old")),
    loading = Set(root.resolve("drafts")),
    failed = Map(root.resolve("old") -> "denied")
  )

  "An explorer row" should "say in muted text that its folder is loading, and in the error colour that it failed" in {
    val surface = drawn(SurfaceContent.DirectoryTree(tree, None), measured = false)
    def toneAt(row: Int, text: String) =
      surface.getFg(content.x + cells(surface, row).indexOf(text), content.y + row)

    cells(surface, 1).trim shouldBe "▾ drafts  loading…"
    toneAt(1, "drafts") shouldBe theme.panel.foreground
    toneAt(1, "loading") shouldBe theme.muted
    cells(surface, 2).trim shouldBe "▾ old  couldn't open: denied"
    toneAt(2, "old") shouldBe theme.panel.foreground
    toneAt(2, "couldn't") shouldBe theme.error.foreground
  }

  it should "say so right after its name where text is measured" in {
    val surface = drawn(SurfaceContent.DirectoryTree(tree, None))
    val name    = run(surface, "  ▾ drafts")
    val loading = run(surface, "  loading…")

    loading.xPx shouldBe name.xPx + measure.advances.advanceOf("  ▾ drafts", font) +- 0.01f
  }

  "A panel with nothing to list" should "say so in muted text" in
    List(SurfaceContent.Outline(Nil), SurfaceContent.Comments(Nil), SurfaceContent.Diagnostics(Nil)).foreach { empty =>
      val tall    = drawn(empty, measured = false)
      val message = cells(tall, 0).trim

      withClue(s"$message: ") {
        message should startWith("No ")
        tall.getFg(content.x, content.y) shouldBe theme.muted
      }
    }
