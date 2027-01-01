package com.serenity.ui.layout

import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowControlsSpec extends AnyFlatSpec with Matchers:

  "A window's controls" should "sit on the left in macOS's order and on the right in everyone else's" in {
    WindowControlLayout.forOs("Mac OS X") shouldBe WindowControlLayout(
      WindowControlPlacement.Left,
      List(WindowControlKind.Close, WindowControlKind.Minimize, WindowControlKind.Maximize)
    )
    List("Linux", "Windows 11").foreach { os =>
      WindowControlLayout.forOs(os) shouldBe WindowControlLayout(
        WindowControlPlacement.Right,
        List(WindowControlKind.Minimize, WindowControlKind.Maximize, WindowControlKind.Close)
      )
    }
  }

  "A control's icon" should "be drawn inside a centred square a third of the control's smaller side" in
    WindowControlKind.values.foreach { kind =>
      val lines = WindowControlIcon.lines(kind, width = 46, height = 30)
      withClue(s"$kind: ")(lines should not be empty)
      lines.flatMap(line => List(line.x1, line.x2)).foreach(x => x should (be >= 18 and be <= 28))
      lines.flatMap(line => List(line.y1, line.y2)).foreach(y => y should (be >= 10 and be <= 20))
    }

  it should "be a bar for minimise, a square for maximise, two squares for restore and a cross for close" in {
    WindowControlIcon.lines(WindowControlKind.Minimize, 46, 30).size shouldBe 1
    WindowControlIcon.lines(WindowControlKind.Maximize, 46, 30).size shouldBe 4
    WindowControlIcon.lines(WindowControlKind.Restore, 46, 30).size shouldBe 6
    WindowControlIcon.lines(WindowControlKind.Close, 46, 30).size shouldBe 2
  }

  it should "keep its stroke at least one pixel and grow it with the control" in {
    WindowControlIcon.strokeWidth(8) shouldBe 1
    WindowControlIcon.strokeWidth(32) shouldBe 2
    WindowControlIcon.strokeWidth(64) shouldBe 4
  }

  "A control's colours" should "come from the theme, close turning to the error colour under the pointer" in {
    val theme   = Theme.light
    val palette = WindowControlPalette.fromTheme(theme)
    val idle    = WindowControlState()
    val hovered = WindowControlState(hovered = true)
    val pressed = WindowControlState(pressed = true)

    WindowControlPaint.background(WindowControlKind.Minimize, palette, idle) shouldBe theme.panel.background
    WindowControlPaint.foreground(WindowControlKind.Minimize, palette, idle) shouldBe theme.panel.foreground
    WindowControlPaint.background(WindowControlKind.Minimize, palette, hovered) shouldBe palette.buttonHoverBackground
    WindowControlPaint.background(WindowControlKind.Minimize, palette, pressed) shouldBe palette.buttonPressedBackground
    WindowControlPaint.background(WindowControlKind.Close, palette, hovered) shouldBe theme.error.foreground
    WindowControlPaint.foreground(WindowControlKind.Close, palette, hovered) shouldBe theme.background
    WindowControlPaint.background(WindowControlKind.Close, palette, pressed) shouldBe palette.closePressedBackground
    WindowControlPaint.focusBorder(palette, idle) shouldBe None
    WindowControlPaint.focusBorder(palette, WindowControlState(focused = true)) shouldBe Some(palette.focusBorder)
  }

  it should "carry over to another colour type whole" in {
    val palette = WindowControlPalette.fromTheme(Theme.dark)
    palette.map(_.toString).titleBackground shouldBe palette.titleBackground.toString
    palette.map(_.toString).focusBorder shouldBe palette.focusBorder.toString
  }

  /** The icon as a surface without strokes of its own fills it. */
  private def pixelRects(kind: WindowControlKind, width: Int, height: Int): IArray[Int] =
    PixelStrokes.steppedRects(WindowControlIcon.strokes(kind, width, height), WindowControlIcon.strokeWidth(height))

  "A control's icon in pixels" should "be one bar for minimise and four for maximise, each a stroke thick" in {
    val stroke = WindowControlIcon.strokeWidth(32)
    val bar    = pixelRects(WindowControlKind.Minimize, 46, 32)
    bar.length shouldBe 4
    bar(3) shouldBe stroke
    pixelRects(WindowControlKind.Maximize, 46, 32).length shouldBe 4 * 4
  }

  it should "draw the close cross as a stroke-sized square at every step of each diagonal" in {
    val size = math.max(8, 32 / 3)
    pixelRects(WindowControlKind.Close, 46, 32).length shouldBe 4 * 2 * (size + 1)
  }

  it should "stroke its lines" in
    WindowControlKind.values.foreach { kind =>
      WindowControlIcon.strokes(kind, 46, 32).toList shouldBe
        WindowControlIcon.lines(kind, 46, 32).flatMap(line => List(line.x1, line.y1, line.x2, line.y2))
    }

  it should "stay inside the control" in
    WindowControlKind.values.foreach { kind =>
      pixelRects(kind, 46, 32).grouped(4).foreach { rect =>
        withClue(s"$kind ${rect.toList}: ") {
          rect(0) should be >= 0
          rect(1) should be >= 0
          rect(0) + rect(2) should be <= 46
          rect(1) + rect(3) should be <= 32
        }
      }
    }
