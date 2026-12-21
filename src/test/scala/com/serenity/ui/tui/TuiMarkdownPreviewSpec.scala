package com.serenity.ui.tui

import com.serenity.state.models.SurfaceContent

import TuiScenarios.*

/** The terminal UI previews Markdown the way the GUI does: in a panel docked beside the document, drawn in the
  * terminal's own cells, with no window of its own.
  */
class TuiMarkdownPreviewSpec extends TuiSpec:

  "Opening the Markdown preview" should "dock the rendered preview beside the document" in
    runTui(TuiEnvironment.withFile("# Preview heading\n\nA plain paragraph.")) {
      for
        _ <- runCommand("open markdown preview")
        _ <- verifyState("the docked preview panel")(current =>
          current.runtime.uiSurfaces.map(_.content).collect {
            case preview: SurfaceContent.MarkdownPreview =>
              preview
          } should have size 1
        )
        // The panel follows the document beside the editor, in read mode: the heading's `#` shows only in the editor.
        _ <- verify("the preview beside the document") { docked =>
          def occurrences(text: String) = docked.rows.map(_.sliding(text.length).count(_ == text)).sum
          docked.containsText("Preview: scratch.md") shouldBe true
          occurrences("# Preview heading") shouldBe 1
          occurrences("Preview heading") shouldBe 2
          occurrences("A plain paragraph.") shouldBe 2
        }
      yield ()
    }
