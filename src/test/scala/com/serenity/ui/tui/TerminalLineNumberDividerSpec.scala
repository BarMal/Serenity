package com.serenity.ui.tui

import com.serenity.config.AppConfigOps.*
import com.serenity.config.LineNumberDivider

import TuiScenarios.*

/** `editor.line_number_divider` in a terminal, where a cell is the thinnest thing there is to draw a line with. */
class TerminalLineNumberDividerSpec extends TuiSpec:

  /** Three numbered lines make a 3-wide gutter, whose last column is the divider's. */
  private val DividerColumn = 2

  private def showing(divider: LineNumberDivider): TuiEnvironment =
    TuiEnvironment.default.withConfig(_.withLineNumberDivider(divider))

  private def bodyRows(screen: TuiScreen): Range = 1 until (screen.height - 1)

  "no divider in a terminal" should "leave the column blank, in the line numbers' own background" in
    runTui(showing(LineNumberDivider.Absent)) {
      for
        _ <- typeDocument("first line", "second line", "third line")
        _ <- verify("no divider") { screen =>
          bodyRows(screen).foreach { row =>
            screen.textAt(DividerColumn, row, 1) shouldBe " "
            screen.backgroundAt(DividerColumn, row) shouldBe screen.backgroundAt(DividerColumn - 1, row)
          }
        }
      yield ()
    }

  "a hairline in a terminal" should "be an unbroken box-drawing line on the line numbers' own background" in
    runTui(showing(LineNumberDivider.Hairline)) {
      for
        _ <- typeDocument("first line", "second line", "third line")
        _ <- verify("hairline") { screen =>
          bodyRows(screen).foreach { row =>
            screen.textAt(DividerColumn, row, 1) shouldBe "│"
            screen.backgroundAt(DividerColumn, row) shouldBe screen.backgroundAt(DividerColumn - 1, row)
          }
        }
      yield ()
    }
