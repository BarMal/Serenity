package com.serenity

import java.nio.file.{Files, Paths}

import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigManagerTestSupport, ConfigRegistry, FileNamePlaces}
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{CompositionPreview, CompositionRevisions}
import com.serenity.testkit.{BundledFontSpecs, TestMeasure}
import com.serenity.ui.host.WindowTitle
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.RendererEntryPoints
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The places a file's name shows -- its pane header, its tab, the window title -- are switched one by one. */
class FileNamePlacesSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport = ViewportSize(80, 12)
  private val paneId   = PaneId(0)
  private val codeFont = BundledFontSpecs.monaspaceNeon(14.0f)
  private val metrics  = TestMeasure.cellMetrics(codeFont)

  private def stateWith(places: FileNamePlaces, firstName: String = "one.md", dirty: Boolean = false): AppState =
    val base = AppState.initial(
      AppConfig.default
        .withPaneHeaders(true)
        .withTabStrip(com.serenity.config.TabStripMode.Auto)
        .withFileNamePlaces(_ => places)
    )
    val buffers = List(1 -> firstName, 2 -> "two.md").map { (id, name) =>
      val buffer = Buffer.fromString(BufferId(id), "text")
      buffer.copy(document = buffer.document.copy(filePath = Some(Paths.get(name)), isDirty = dirty && id == 1))
    }
    base.copy(
      persisted = base.persisted.copy(
        buffers = buffers.map(buffer => buffer.id -> buffer).toMap,
        bufferOrder = buffers.map(_.id),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, BufferId(1))),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.dark,
        focus = Focus.EditorPane(paneId)
      ),
      runtime = base.runtime.copy(viewportSize = Some(viewport))
    )

  private def headerPixels(state: AppState): Vector[Int] =
    val widthPx  = viewport.width * metrics.charWidth
    val heightPx = viewport.height * metrics.lineHeight
    val frame    = SkiaFrames.newFrame(widthPx, heightPx)
    val caches   = TestMeasure.renderCaches()
    val surface  = SkiaFrames.surfaceOver(frame, metrics, codeFont, widthPx, heightPx, 1.0, persists = false, caches)
    RendererEntryPoints.render(
      CompositionPreview.displayed(state, new CompositionRevisions),
      cursorVisible = false,
      surface,
      viewport,
      codeFont,
      codeFont,
      metrics,
      None,
      caches
    )
    surface.flush()
    val layout = LayoutEngine.calculateLayout(state, viewport)
    val header = LayoutEngine.calculateEditorWorkspaceLayout(state, layout).paneLayouts(paneId).headerRect
    (for
      y <- header.y * metrics.lineHeight until header.bottom * metrics.lineHeight
      x <- header.x * metrics.charWidth until header.right * metrics.charWidth
    yield frame.rgbAt(x, y)).toVector

  private def stripEntries(state: AppState): List[TabListEntry] =
    state.tabBarSurface.map(_.content) match
      case Some(SurfaceContent.TabBar(entries, _)) => entries
      case other                                   => fail(s"expected a tab strip, got $other")

  "By default a file's name" should "show in its header, on its tab and in the window title" in {
    AppConfig.default.interfaceConfig.fileNamePlaces shouldBe FileNamePlaces(true, true, true)
    val state = stateWith(FileNamePlaces())

    stripEntries(state).map(_.shown) shouldBe List("one.md", "two.md")
    WindowTitle.from(state) should include("one.md")
    headerPixels(state) should not be headerPixels(stateWith(FileNamePlaces(), firstName = "other.md"))
  }

  "A header without the name" should "be the same whatever the file is called, and still say it is unsaved" in {
    val unnamed = FileNamePlaces(paneHeader = false)

    headerPixels(stateWith(unnamed)) shouldBe headerPixels(stateWith(unnamed, firstName = "other.md"))
    headerPixels(stateWith(unnamed)) should not be headerPixels(stateWith(unnamed, dirty = true))
  }

  it should "still mark the active pane" in {
    val line = Theme.dark.activePane.argb & 0xffffff
    headerPixels(stateWith(FileNamePlaces(paneHeader = false))).map(_ & 0xffffff) should contain(line)
  }

  "Tabs without names" should "be numbered, and keep the name for menus and assistive technology" in {
    val state = stateWith(FileNamePlaces(tab = false))

    stripEntries(state).map(_.shown) shouldBe List("1", "2")
    stripEntries(state).map(_.title) shouldBe List("one.md", "two.md")
    TabListContent.build(state).entries.map(_.shown) shouldBe List("one.md", "two.md")
  }

  "A window title without the name" should "keep the unsaved mark" in {
    WindowTitle.from(stateWith(FileNamePlaces(windowTitle = false))) shouldBe "Serenity"
    WindowTitle.from(stateWith(FileNamePlaces(windowTitle = false), dirty = true)) shouldBe "Serenity*"
  }

  "The three settings" should "be read from the config file, each on its own" in {
    def placesIn(content: String): FileNamePlaces =
      val file = TestTemp.file("serenity-file-name-places", ".conf")
      Files.writeString(file, content)
      ConfigManagerTestSupport.loadConfigResult(Some(file.toString)).config.interfaceConfig.fileNamePlaces

    placesIn("ui.file_name.pane_header = false\n") shouldBe FileNamePlaces(paneHeader = false)
    placesIn("ui.file_name.tab = false\n") shouldBe FileNamePlaces(tab = false)
    placesIn("ui.file_name.window_title = false\n") shouldBe FileNamePlaces(windowTitle = false)
    ConfigRegistry.writtenKeys should contain allOf (
      "ui.file_name.pane_header",
      "ui.file_name.tab",
      "ui.file_name.window_title"
    )
  }
