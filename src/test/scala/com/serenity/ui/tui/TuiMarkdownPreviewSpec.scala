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
        _      <- runCommand("open markdown preview")
        docked <- settledScreen
        _ <- verifyState("the docked preview panel")(current =>
          current.runtime.uiSurfaces.map(_.content).collect {
            case preview: SurfaceContent.MarkdownPreview =>
              preview
          } should have size 1
        )
      yield
        // The document row keeps its marker; the preview renders the heading as text.
        docked.rows.exists(row => row.contains("# Preview heading")) shouldBe true
        docked.rows.exists(row => row.contains("Preview heading") && !row.contains("# Preview heading")) shouldBe true
    }
