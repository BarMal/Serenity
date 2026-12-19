package com.serenity.ui.renderer

import com.serenity.ui.layout.LayoutRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a docked Markdown preview sets its text: inside its frame on a cell grid, where the frame's border takes the
  * screen's edge cells; in a window, out to the panel's own edge where the panel meets the window's edge.
  */
class MarkdownPreviewTextRectSpec extends AnyFlatSpec with Matchers:

  private val viewportWidth = 70
  private val atRightEdge   = LayoutRect(x = 53, y = 0, width = 17, height = 19)
  private val atLeftEdge    = LayoutRect(x = 0, y = 0, width = 17, height = 19)

  private def inside(frame: LayoutRect) = LayoutRect(frame.x + 1, frame.y + 1, frame.width - 2, frame.height - 2)

  "A docked preview on a cell grid" should "keep its text inside the frame at the screen's right edge" in {
    RendererFloatingPanels.markdownPreviewTextRect(
      atRightEdge,
      inside(atRightEdge),
      viewportWidth,
      onCells = true
    ) shouldBe
      LayoutRect(54, 1, 15, 17)
  }

  it should "keep its text inside the frame at the screen's left edge" in {
    RendererFloatingPanels.markdownPreviewTextRect(
      atLeftEdge,
      inside(atLeftEdge),
      viewportWidth,
      onCells = true
    ) shouldBe
      LayoutRect(1, 1, 15, 17)
  }

  "A docked preview in a window" should "still set its text out to the panel's edge at the window's right edge" in {
    RendererFloatingPanels.markdownPreviewTextRect(
      atRightEdge,
      inside(atRightEdge),
      viewportWidth,
      onCells = false
    ) shouldBe
      LayoutRect(54, 1, 16, 17)
  }

  it should "still set its text out to the panel's edge at the window's left edge" in {
    RendererFloatingPanels.markdownPreviewTextRect(
      atLeftEdge,
      inside(atLeftEdge),
      viewportWidth,
      onCells = false
    ) shouldBe
      LayoutRect(0, 1, 16, 17)
  }

  it should "keep its text inside the frame away from the window's edges" in {
    val middle = LayoutRect(x = 20, y = 0, width = 17, height = 19)
    RendererFloatingPanels.markdownPreviewTextRect(middle, inside(middle), viewportWidth, onCells = false) shouldBe
      inside(middle)
  }
