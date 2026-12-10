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
        // The panel follows the document beside the editor. A terminal shows Markdown's markers in read mode too, so
        // the panel's rows are the document's own text.
        _ <- verify("the preview beside the document") { docked =>
          docked.containsText("Preview: scratch.md") shouldBe true
          docked.rows.map(_.sliding("# Preview heading".length).count(_ == "# Preview heading")).sum shouldBe 2
          docked.rows.map(_.sliding("A plain paragraph.".length).count(_ == "A plain paragraph.")).sum shouldBe 2
        }
      yield ()
    }
