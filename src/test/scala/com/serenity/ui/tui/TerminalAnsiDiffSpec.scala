package com.serenity.ui.tui

import com.serenity.testkit.NamedColours
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.TextStyle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TerminalAnsiDiffSpec extends AnyFlatSpec with Matchers:

  private val esc = 0x1b.toChar.toString

  private def cell(char: Char, fg: RenderColor = RenderColor.White, bg: RenderColor = RenderColor.Black): TerminalCell =
    TerminalCell(char.toInt, fg, bg, TextStyle.normal, CellSpan.Narrow)

  private def sgr(fg: RenderColor, bg: RenderColor): String =
    s"$esc[0;38;2;${fg.red};${fg.green};${fg.blue};48;2;${bg.red};${bg.green};${bg.blue}m"

  "TerminalAnsiDiff.emit" should "produce the empty string for two identical frames" in {
    val frame = TerminalFrame.blank(3, 2)
    TerminalAnsiDiff.emit(Some(frame), frame) shouldBe ""
  }

  it should "emit exactly one positioned SGR run for a single changed cell" in {
    val previous = TerminalFrame.blank(3, 2)
    val next     = previous.copy(cells = previous.cells.updated(1, previous.cells(1).updated(2, cell('x'))))

    val expected = s"$esc[2;3H${sgr(RenderColor.White, RenderColor.Black)}x$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }

  it should "emit a full clear-and-repaint when there is no previous frame" in {
    val next = TerminalFrame(1, 1, Vector(Vector(cell('x'))))

    val expected = s"$esc[2J$esc[H${sgr(RenderColor.White, RenderColor.Black)}x$esc[0m"
    TerminalAnsiDiff.emit(None, next) shouldBe expected
  }

  it should "emit a full clear-and-repaint on a resize even with a previous frame present" in {
    val previous = TerminalFrame.blank(1, 1)
    val next     = TerminalFrame(2, 1, Vector(Vector(cell('a'), cell('b'))))

    val expected =
      s"$esc[2J$esc[H${sgr(RenderColor.White, RenderColor.Black)}ab$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }

  it should "batch a contiguous run of same-styled changed cells behind one cursor move and one SGR" in {
    val previous = TerminalFrame.blank(4, 1)
    val next     = TerminalFrame(4, 1, Vector(Vector(cell('a'), cell('b'), cell('c'), previous.cells.head(3))))

    val expected = s"$esc[1;1H${sgr(RenderColor.White, RenderColor.Black)}abc$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }

  it should "re-emit SGR mid-run when the colour changes cell to cell" in {
    val previous = TerminalFrame.blank(2, 1)
    val next = TerminalFrame(2, 1, Vector(Vector(cell('a', fg = NamedColours.Red), cell('b', fg = NamedColours.Green))))

    val expected =
      s"$esc[1;1H${sgr(NamedColours.Red, RenderColor.Black)}a$esc[38;2;0;255;0mb$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }

  // A background Color with alpha 0 is the "use the terminal's own native background" sentinel: emit SGR 49 (reset to
  // default background) instead of an explicit 24-bit truecolor fill, so a compositor's own transparency (e.g.
  // kitty's background_opacity) can show through cells the app never paints an opaque color into.
  it should "emit SGR 49 instead of an explicit truecolor fill for a fully transparent background" in {
    val transparentBg = RenderColor.fromRgba(0, 0, 0, 0)
    val previous      = TerminalFrame.blank(1, 1)
    val next          = TerminalFrame(1, 1, Vector(Vector(cell('x', bg = transparentBg))))

    val expected = s"$esc[1;1H$esc[0;38;2;255;255;255;49mx$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }

  it should "not emit SGR 49 for an ordinary opaque background" in {
    val previous = TerminalFrame.blank(1, 1)
    val next     = TerminalFrame(1, 1, Vector(Vector(cell('x'))))

    val output = TerminalAnsiDiff.emit(Some(previous), next)
    output should include("48;2;0;0;0")
    output should not include ";49m"
  }

  // #1464: emitDiff used to rescan every row of every frame looking for changes. It now accepts an optional hint of
  // which rows could have changed (the terminal screen buffer's own dirty-row bookkeeping) and, when given one,
  // trusts it rather than re-deriving it -- so a caller passing a narrower (or wrong) hint gets exactly what the
  // hint said, even if the frames actually differ elsewhere. Omitting the hint (`None`, the default every existing
  // caller and property test above uses) preserves the original full-frame scan.
  "TerminalAnsiDiff.emit with a dirty-row hint" should "scan only the rows the hint names, ignoring changes outside it" in {
    val previous = TerminalFrame.blank(3, 3)
    val next = TerminalFrame(
      3,
      3,
      Vector(
        previous.cells(0),
        previous.cells(1).updated(0, cell('y')),
        previous.cells(2)
      )
    )

    val scoped = TerminalAnsiDiff.emit(Some(previous), next, dirtyRows = Some(Set(0, 2)))

    scoped shouldBe "" // the actual change is on row 1, outside the hinted set
  }

  it should "reproduce the same output as a full scan when the hint names every changed row" in {
    val previous = TerminalFrame.blank(3, 3)
    val next = TerminalFrame(
      3,
      3,
      Vector(
        previous.cells(0),
        previous.cells(1).updated(0, cell('y')),
        previous.cells(2).updated(2, cell('z'))
      )
    )

    val full   = TerminalAnsiDiff.emit(Some(previous), next)
    val scoped = TerminalAnsiDiff.emit(Some(previous), next, dirtyRows = Some(Set(1, 2)))

    scoped shouldBe full
  }

  it should "distinguish a transparent background from an opaque one with identical RGB when batching runs" in {
    val opaqueBlack      = RenderColor.Black
    val transparentBlack = RenderColor.fromRgba(0, 0, 0, 0)
    val previous         = TerminalFrame.blank(2, 1)
    val next = TerminalFrame(
      2,
      1,
      Vector(Vector(cell('a', bg = opaqueBlack), cell('b', bg = transparentBlack)))
    )

    val expected =
      s"$esc[1;1H${sgr(RenderColor.White, opaqueBlack)}a$esc[49mb$esc[0m"
    TerminalAnsiDiff.emit(Some(previous), next) shouldBe expected
  }
