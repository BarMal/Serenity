package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MenuBarSurfaceCompositionSpec extends AnyFlatSpec with Matchers:

  private val titles = List("File", "Edit", "View", "Window", "Help")
  private val row    = LayoutRect(0, 0, 100, 1)

  private def boxes(open: Option[Int] = None, rect: LayoutRect = row) =
    MenuBarSurfaceComposition.forTitles(titles, open, rect).paintBoxes

  "The menu bar" should "lay its titles out from the left, each with a cell of space either side" in {
    boxes().map(box => (box.text, box.rect.x, box.rect.width)) shouldBe List(
      (Some(" File "), 0.0, 6.0),
      (Some(" Edit "), 6.0, 6.0),
      (Some(" View "), 12.0, 6.0),
      (Some(" Window "), 18.0, 8.0),
      (Some(" Help "), 26.0, 6.0)
    )
  }

  it should "show the title whose menu is open as selected, and no other" in {
    boxes(open = Some(1)).map(_.selected) shouldBe List(false, true, false, false, false)
    boxes().map(_.selected).distinct shouldBe List(false)
  }

  it should "say which title is under the pointer, and nothing past the last title" in {
    val bar = MenuBarSurfaceComposition.forTitles(titles, None, row)
    bar.hitAt(0.5, 0.5).flatMap(hit => MenuBarSurfaceComposition.titleIndexOf(hit.focusId)) shouldBe Some(0)
    bar.hitAt(20.0, 0.5).flatMap(hit => MenuBarSurfaceComposition.titleIndexOf(hit.focusId)) shouldBe Some(3)
    bar.hitAt(40.0, 0.5) shouldBe None
  }

  it should "leave out the titles that do not fit, rather than cut one short" in {
    boxes(rect = LayoutRect(0, 0, 20, 1)).flatMap(_.text) shouldBe List(" File ", " Edit ", " View ")
  }

  it should "say where a title is, for its menu to open under it" in {
    MenuBarSurfaceComposition.titleRect(titles, 3, row) shouldBe Some(LayoutRect(18, 0, 8, 1))
    MenuBarSurfaceComposition.titleRect(titles, 3, LayoutRect(0, 0, 20, 1)) shouldBe None
  }

  it should "name each title for accessibility" in {
    MenuBarSurfaceComposition.forTitles(titles, None, row).hitRegions.map(_.semanticLabel).head shouldBe "File menu"
  }

  "A title with a letter for Alt" should "paint as one segment with that letter underlined past its leading space" in {
    val lettered = MenuBarSurfaceComposition
      .forTitles(titles, Some(1), row, letters = List(Some(0), Some(1), None))
      .paintBoxes
    lettered.take(3).map(_.segments) shouldBe List(
      List(OverlaySegment(" File ", mnemonic = Some(1))),
      List(OverlaySegment(" Edit ", selected = true, mnemonic = Some(2))),
      Nil
    )
    lettered.map(_.text) shouldBe boxes().map(_.text)
  }

  "Titles with no letters shown" should "paint as plain text, as before" in {
    boxes().map(_.segments).distinct shouldBe List(Nil)
  }
