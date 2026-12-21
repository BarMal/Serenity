package com.serenity.ui.tui

import com.serenity.config.{AppMode, MarkdownViewMode}

import TuiScenarios.*

/** A heading level's definition, changed in Settings, restyles every heading of that level already in the document at
  * once (#2628): in each Markdown view and in an imported rich-text document, through the settings surface's preview
  * and its commit, the way a user changes it.
  */
class HeadingDefinitionChangeTuiSpec extends TuiSpec:

  private val markdown = TuiEnvironment.withFile("# Alpha\n\nbody text")

  private def rtf(heading: String) =
    TuiEnvironment.withFile(s"{\\rtf1\\ansi\\pard\\outlinelevel0 $heading\\par\\pard body text\\par}", "scratch.rtf")

  /** Bold, italic and underline of every cell of every copy of `text` on screen. */
  private def looks(screen: TuiScreen, text: String): List[(Boolean, Boolean, Boolean)] =
    screen.rows.zipWithIndex.toList.flatMap { (line, row) =>
      Iterator
        .iterate(line.indexOf(text))(column => line.indexOf(text, column + 1))
        .takeWhile(_ >= 0)
        .flatMap(column => text.indices.map(offset => screen.styleAt(column + offset, row)))
        .map(style => (style.isBold, style.isItalic, style.isUnderlined))
    }

  /** Settings > Headings > H1, then Italic moved from auto to on: previewed, committed with Enter, surfaces closed. */
  private val h1ItalicOn: TuiScript[Unit] =
    for
      _ <- openSettings
      _ <- typeText("headings")
      _ <- enter
      _ <- enter
      _ <- arrowDown
      _ <- arrowRight
      _ <- enter
      _ <- dismissSurfaces()
    yield ()

  private def restyles(environment: TuiEnvironment, setUp: TuiScript[Unit] = TuiScript.unit): Unit =
    runTui(environment) {
      for
        _      <- setUp
        before <- settledScreen
        _      <- h1ItalicOn
        after  <- settledScreen
      yield
        looks(before, "Alpha") should not be empty
        looks(before, "Alpha").filter(_._1).foreach(_._2 shouldBe false)
        looks(after, "Alpha").filter(_._1).foreach(_._2 shouldBe true)
        looks(after, "Alpha").exists(_._1) shouldBe true
    }

  "Turning a heading level's italic on" should "restyle the existing heading in each Markdown view" in
    MarkdownViewMode.values.foreach(view =>
      withClue(s"$view: ")(
        restyles(
          markdown.withConfig(_.withAppMode(AppMode.Prose).withMarkdownViewMode(view).withSyntaxHighlighting(true))
        )
      )
    )

  it should "restyle the heading in the docked Markdown preview" in
    restyles(markdown.withConfig(_.withAppMode(AppMode.Prose)), runCommand("open markdown preview"))

  it should "restyle an imported rich-text heading" in restyles(rtf("Alpha"))

  it should "restyle an imported heading that is bold of its own, keeping it bold" in
    restyles(rtf("\\b Alpha\\b0"))
