package com.serenity.ui.layout

import java.nio.file.Path

import com.serenity.config.{AppConfig, StartPageStyle}
import com.serenity.state.models.{RecentPlace, StartupPage, StartupPageContent}
import com.serenity.testkit.TestPaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StartPageLayoutSpec extends AnyFlatSpec with Matchers:

  private val home     = TestPaths.absolute("home/reader")
  private val pixels   = CellMetrics(charWidth = 8, lineHeight = 16, ascent = 13)
  private val terminal = CellMetrics(charWidth = 1, lineHeight = 1, ascent = 0)
  private val window   = ViewportSize(120, 44)

  private val files   = (1 to 5).map(n => home.resolve(s"writing/chapter-$n.md")).toList
  private val folders = List(home.resolve("writing"), home.resolve("code/tidewatch"), TestPaths.absolute("srv/notes"))

  private def pageOf(files: List[Path] = files, folders: List[Path] = folders): StartupPage =
    StartupPageContent.createStartPage(
      sessionExists = true,
      recentFiles = files,
      recentFolders = folders,
      resumeIdentifier = Some("chapter-1.md"),
      home = Some(home)
    )

  private def layoutOf(page: StartupPage, viewport: ViewportSize = window, metrics: CellMetrics = pixels) =
    StartPageLayout.of(page, viewport, metrics, metrics)

  private def headings(layout: StartPageLayout): List[String] =
    layout.bands.collect { case StartPageBand(StartPageLine.Heading(text), _, _) => text }

  private def shownActions(layout: StartPageLayout): List[Int] =
    layout.bands.collect { case StartPageBand(StartPageLine.Action(index, _), _, _) => index }

  "The start page" should "be laid out in justified sections by default" in {
    AppConfig.default.interfaceConfig.startPage shouldBe StartPageStyle.Justified
  }

  it should "put its actions, recent files and recent folders under headings of their own" in {
    val layout = layoutOf(pageOf())

    headings(layout) shouldBe List("Start", "Recent files", "Recent folders")
    shownActions(layout) shouldBe pageOf().launchActions.indices.toList
  }

  it should "show no heading for a group with nothing in it" in {
    headings(layoutOf(pageOf(files = Nil, folders = Nil))) shouldBe List("Start")
  }

  "A recent entry" should "be named apart from its folder, with the home folder written short" in {
    pageOf().launchActions.flatMap(_.recent).filter(_.isFolder) shouldBe List(
      RecentPlace("writing", "~", isFolder = true),
      RecentPlace("tidewatch", s"~${TestPaths.separator}code", isFolder = true),
      RecentPlace("notes", TestPaths.absolute("srv").toString, isFolder = true)
    )
    pageOf().launchActions.flatMap(_.recent).find(!_.isFolder) shouldBe
      Some(RecentPlace("chapter-1.md", s"~${TestPaths.separator}writing", isFolder = false))
  }

  "Bands" should "not overlap, and stay inside the window, in pixels and in a terminal" in
    List(pixels -> 704, terminal -> 44).foreach { (metrics, height) =>
      val bands = layoutOf(pageOf(), metrics = metrics).bands
      bands.zip(bands.drop(1)).foreach((above, below) => above.yPx + above.heightPx should be <= below.yPx)
      bands.foreach(band => band.yPx + band.heightPx should be <= height)
    }

  "A window too short for every recent entry" should "leave out the oldest and keep the actions" in {
    val layout = layoutOf(pageOf(), viewport = ViewportSize(120, 24))
    val shown  = shownActions(layout)

    shown should contain allOf (0, 1, 2)
    shown should contain(3)
    shown should not contain 7
    layout.bands.foreach(band => band.yPx + band.heightPx should be <= 24 * 16)
  }

  it should "still show the entry the keyboard has moved to" in {
    val page = pageOf()
    page.launchActions.indices.foreach { index =>
      shownActions(layoutOf(page.withSelectedIndex(index), viewport = ViewportSize(120, 24))) should contain(index)
    }
  }

  "A click" should "choose the row it lands on, anywhere along the column" in {
    val layout = layoutOf(pageOf())
    layout.bands.foreach {
      case StartPageBand(StartPageLine.Action(index, _), top, height) =>
        List(layout.columnXPx, layout.columnXPx + layout.columnWidthPx - 1).foreach { x =>
          layout.actionAt(x, top) shouldBe Some(index)
          layout.actionAt(x, top + height - 1) shouldBe Some(index)
        }
      case StartPageBand(_, top, _) => layout.actionAt(layout.columnXPx, top) shouldBe None
    }
    layout.actionAt(layout.columnXPx - 1, layout.bands(2).yPx) shouldBe None
  }

  it should "land on the old page's rows when that page is chosen" in {
    val page   = pageOf()
    val bounds = page.actionBounds(window, pixels, pixels)(1)
    StartPageLayout.actionAt(page, StartPageStyle.Plain, window, pixels, pixels)(
      bounds.xPx + 1,
      bounds.yPx + 1
    ) shouldBe
      Some(1)
  }
