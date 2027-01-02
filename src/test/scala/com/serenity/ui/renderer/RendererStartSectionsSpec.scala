package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.StartPageStyle
import com.serenity.state.models.{StartupPage, StartupPageContent}
import com.serenity.testkit.{TestFontSpecs, TestMeasure, TestPaths}
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.theme.{TextStyle, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RendererStartSectionsSpec extends AnyFlatSpec with Matchers:

  private val theme  = Theme.dark
  private val font   = TestFontSpecs.logical("SansSerif", 13f)
  private val pixels = TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 13f))
  private val home   = TestPaths.absolute("home/reader")

  private val page: StartupPage = StartupPageContent.createStartPage(
    sessionExists = true,
    recentFiles = List(home.resolve("writing/chapter-12.md"), home.resolve("notes/a.md")),
    recentFolders = List(home.resolve("code/tidewatch")),
    home = Some(home)
  )

  private def drawn(style: StartPageStyle, page: StartupPage = page): MockRenderSurface =
    val surface = new MockRenderSurface(120, 44)
    val metrics = TestMeasure.cellMetrics(font)
    RendererStartPage.renderPage(
      page,
      style,
      surface,
      ViewportSize(120, 44),
      theme,
      font,
      pixels,
      metrics,
      Some(TestMeasure.measurer)
    )
    surface

  private def inTerminal(style: StartPageStyle, width: Int = 80): List[String] =
    val surface = new MockRenderSurface(width, 30, measuresText = false)
    val cell    = CellMetrics(charWidth = 1, lineHeight = 1, ascent = 0)
    RendererStartPage.renderPage(page, style, surface, ViewportSize(width, 30), theme, font, cell, cell, None)
    (0 until 30).map(surface.getRow).toList

  private def run(surface: MockRenderSurface, text: String): surface.DrawRunPxCall =
    surface.drawRunPxCalls.find(_.s == text).getOrElse(fail(s"'$text' was not drawn"))

  "The start page's sections" should "start every heading and name at one left edge" in {
    val surface = drawn(StartPageStyle.Left)

    List("Start", "New document", "Recent files", "chapter-12.md", "a.md", "Recent folders", "tidewatch")
      .map(run(surface, _).xPx)
      .distinct should have size 1
  }

  it should "put folders and keys at one right edge, and names at one left edge, when justified" in {
    val surface  = drawn(StartPageStyle.Justified)
    val keyEdges = surface.fillPixelRectCalls.filter(call => call.color == theme.border && call.heightPx == 1)
    val folderEdges =
      List(s"~${TestPaths.separator}writing", s"~${TestPaths.separator}notes", s"~${TestPaths.separator}code").map {
        text =>
          val folder = run(surface, text)
          folder.xPx + folder.bgWidthPx
      }

    List("Start", "New document", "chapter-12.md", "a.md", "tidewatch")
      .map(run(surface, _).xPx)
      .distinct should have size 1
    folderEdges.foreach(_ shouldBe folderEdges.headOption.getOrElse(0f) +- 0.5f)
    keyEdges
      .map(edge => (edge.xPx + edge.widthPx).toFloat)
      .foreach(_ shouldBe folderEdges.headOption.getOrElse(0f) +- 1f)
  }

  it should "centre the title over justified rows" in {
    val surface   = drawn(StartPageStyle.Justified)
    val title     = run(surface, page.title)
    val name      = run(surface, "chapter-12.md")
    val folder    = run(surface, s"~${TestPaths.separator}writing")
    val columnMid = (name.xPx + folder.xPx + folder.bgWidthPx) / 2

    title.xPx + title.bgWidthPx / 2 shouldBe columnMid +- 1f
    run(surface, "Start").xPx shouldBe name.xPx
  }

  it should "cut a justified folder before its name when the window is narrow" in {
    val rows = inTerminal(StartPageStyle.Justified, width = 26)

    rows.exists(row => row.contains("chapter-12.md ") && row.trim.endsWith("…")) shouldBe true
  }

  it should "centre every row about the same line when that is chosen" in {
    val surface = drawn(StartPageStyle.Centred)
    val middles = List("Start", "Recent files", "Recent folders").map { text =>
      val heading = run(surface, text)
      heading.xPx + heading.bgWidthPx / 2
    }

    middles.foreach(_ shouldBe middles.headOption.getOrElse(0f) +- 1f)
    run(surface, "a.md").xPx should be > run(surface, "chapter-12.md").xPx
  }

  it should "mute headings and folders, and not names" in {
    val surface = drawn(StartPageStyle.Left)

    List("Recent files", s"~${TestPaths.separator}writing", s"~${TestPaths.separator}code")
      .foreach(run(surface, _).foreground shouldBe theme.muted)
    List("chapter-12.md", "tidewatch").foreach(run(surface, _).foreground shouldBe theme.foreground)
  }

  it should "mark the selected row in the selection's colours, in bold" in {
    val selected = run(drawn(StartPageStyle.Left, page.withSelectedIndex(3)), "chapter-12.md")

    selected.foreground shouldBe theme.selection.foreground
    selected.background shouldBe theme.selection.background
    selected.activeStyle shouldBe TextStyle.bold
  }

  it should "give every key a cap of one width, in one column" in {
    val surface = drawn(StartPageStyle.Left, page.withSelectedIndex(4))
    val edges   = surface.fillPixelRectCalls.filter(call => call.color == theme.border && call.heightPx == 1)

    edges should have size 6
    edges.map(edge => (edge.xPx, edge.widthPx)).distinct should have size 1
    List("1", "2", "3").foreach(key => run(surface, key).foreground shouldBe theme.muted)
  }

  it should "show names, folders and keys on a cell grid" in {
    val rows = inTerminal(StartPageStyle.Left)

    rows.exists(row => row.contains("New document") && row.contains("[1]")) shouldBe true
    rows.exists(row => row.contains(s"chapter-12.md ~${TestPaths.separator}writing")) shouldBe true
    rows.exists(_.contains("[W] Writing")) shouldBe true
  }

  it should "cut the folder before the name when the window is narrow" in {
    val rows = inTerminal(StartPageStyle.Left, width = 26)

    rows.exists(row => row.contains("chapter-12.md ") && row.contains("…")) shouldBe true
  }

  "The list" should "be the page as it was, with whole paths" in {
    drawn(StartPageStyle.Plain).drawRunPxCalls
      .exists(_.s.contains(s"${home.resolve("writing/chapter-12.md")}  Recent")) shouldBe true
  }
