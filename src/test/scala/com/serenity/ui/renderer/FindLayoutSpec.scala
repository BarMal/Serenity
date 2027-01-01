package com.serenity.ui.renderer

import com.serenity.MockRenderSurface
import com.serenity.config.AppConfigOps.withFindWidth
import com.serenity.config.{AppConfig, FindWidth}
import com.serenity.keystroke.events.ModalActionClick
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{ModalEventReducer, ModalStateReducer}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.*
import com.serenity.ui.theme.{DefaultThemes, Theme}
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** How Find, Replace and the other dialogs with fields are set out: what is typed in one column, the count beside it,
  * and a field in use told apart from a choice that is picked.
  */
class FindLayoutSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val fonts   = AppConfig.default.editorConfig.fontConfig
  private val ui      = FontLoader.previewUiSpec(fonts)
  private val metrics = TestMeasure.cellMetrics(FontLoader.previewCodeSpec(fonts))
  private val caches  = TestMeasure.renderCaches()
  private val hits    = Vector(FindResult(1, 2), FindResult(4, 5), FindResult(7, 8))

  private def stateIn(cellGrid: Boolean): AppState =
    val initial = AppState.initial(AppConfig.default)
    if cellGrid then initial
    else initial.copy(runtime = initial.runtime.copy(anchorWraps = TestMeasure.anchorWraps()))

  private def frameOf(modal: Modal, cellGrid: Boolean): LayoutRect =
    LayoutRect(0, 0, 72, ModalSurfaceComposition.frameHeightFor(modal, 72, stateIn(cellGrid)))

  private def planned(modal: Modal, cellGrid: Boolean): ResolvedSurfaceComposition =
    ModalSurfaceComposition
      .forState(modal, frameOf(modal, cellGrid), stateIn(cellGrid))
      .getOrElse(fail("no plan"))

  private def painted(modal: Modal, measures: Boolean, theme: Theme = Theme.dark): MockRenderSurface =
    val frame   = frameOf(modal, cellGrid = !measures)
    val surface = new MockRenderSurface(frame.width, frame.height, measuresText = measures)
    TextOverlayRenderer.render(
      surface,
      TextOverlayView(frame, composition = Some(planned(modal, cellGrid = !measures))),
      theme,
      AppConfig.default,
      cursorVisible = false,
      ui,
      metrics,
      caches.measuredAdvances
    )
    surface

  private def rowsOf(modal: Modal): List[String] =
    val surface = painted(modal, measures = false)
    val frame   = frameOf(modal, cellGrid = true)
    (1 until frame.height - 1).toList.map(y => (1 until frame.width - 1).map(surface.getChar(_, y)).mkString)

  private def find(options: FindOptions = FindOptions.default): Modal.Find =
    Modal.Find(TextField.of("kept"), hits, 1, options)

  private val replace: Modal = Modal.ReplaceWorkflow(ReplaceWorkflowState("kept", "left"))

  "Find" should "be its field with the count at its right, and its options under it" in {
    rowsOf(find(FindOptions(wholeWord = true))).map(_.trim.replaceAll(" {2,}", " | ")) shouldBe List(
      "Find | kept | 2 of 3 · 5:6",
      "Case Alt+C | ✓ Word Alt+W | Regex Alt+R"
    )
  }

  it should "say no matches where the count goes" in {
    rowsOf(Modal.Find(TextField.of("missing"), Vector.empty, 0)).head.trim should endWith("No matches")
  }

  it should "end the count at the right edge, to the pixel" in {
    val run = painted(find(), measures = true).drawRunPxCalls
      .find(_.s == "2 of 3 · 5:6")
      .getOrElse(fail("no count"))
    val right = metrics.toPixelX(71) - SurfaceTextInset.px(AppConfig.default)

    (run.xPx + run.translationXPx + caches.measuredAdvances.advanceOf(run.s, ui)).toDouble shouldBe right +- 1.0
  }

  it should "turn an option on with a click on it" in {
    val option = planned(find(), cellGrid = false).hitRegions
      .find(_.semanticLabel == "Word")
      .flatMap(_.action)
      .getOrElse(fail("Word is no button"))
    val surface = UiSurface(
      SurfaceId("find"),
      SurfaceContent.ModalWorkflow(find()),
      SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
    )
    val initial = AppState.initial(AppConfig.default)
    val open = initial.copy(
      persisted = initial.persisted.copy(focus = Focus.Surface(surface.id)),
      runtime = initial.runtime.copy(uiSurfaces = List(surface))
    )

    ModalEventReducer
      .reduce(ModalType.Find, ModalActionClick(option), open)
      .state
      .runtime
      .uiSurfaces
      .map(_.content)
      .collect {
        case SurfaceContent.ModalWorkflow(Modal.Find(_, _, _, options, _, _, _)) => options.wholeWord
      } shouldBe List(true)
  }

  it should "be as wide as the other dialogs, or as the text when the setting says so" in {
    def widthIn(config: AppConfig, modal: Modal) =
      val state = AppState.initial(config)
      ModalStateReducer.show(modal, state).state.runtime.uiSurfaces.lastOption.map { surface =>
        LayoutEngine
          .calculateLayout(ModalStateReducer.show(modal, state).state, ViewportSize(140, 40))
          .belowCursorOverlayRect
          .fold(fail(s"${surface.id} was not laid out"))(_.width)
      }
    val asText = AppConfig.default.withFindWidth(FindWidth.Text)

    List(find(), replace).foreach { modal =>
      widthIn(AppConfig.default, modal) shouldBe Some(72)
      widthIn(asText, modal).getOrElse(0) should be > 100
    }
  }

  "Replace" should "have both values start in one column, and its choices under them" in {
    val rows  = rowsOf(replace)
    val value = rows(0).indexOf("kept")

    List("left", "Replace Next", "Current Buffer").foreach { text =>
      withClue(s"$text: ")(rows.find(_.contains(text)).map(_.indexOf(text)) shouldBe Some(value))
    }
  }

  it should "have both values start at one pixel where text is measured" in {
    val starts = painted(replace, measures = true).styledPutStringCalls
      .filter(call => Set("kept", "left").contains(call.s))
      .map(call => call.x * metrics.charWidth + call.translationXPx)

    starts should have size 2
    starts.distinct should have size 1
  }

  "A field in use" should "be filled more quietly than a choice that is picked" in {
    val fills = painted(replace, measures = true).fillPixelRectCalls.map(_.color).toSet

    fills should contain(Theme.dark.fieldFill)
    fills should contain(Theme.dark.selection.background)
    Theme.dark.fieldFill should not be Theme.dark.selection.background
  }

  it should "stay readable in every theme" in
    DefaultThemes.allInternal.values.foreach { theme =>
      withClue(s"${theme.name}: ") {
        Theme.contrastRatio(theme.panel.foreground, theme.fieldFill) should be >=
          math.min(4.5, Theme.contrastRatio(theme.panel.foreground, theme.panel.background))
      }
    }

  "A label" should "be muted beside what is typed" in {
    val surface = painted(find(), measures = false)
    val typed   = (1 until 71).map(surface.getChar(_, 1)).mkString.indexOf("kept") + 1

    surface.getFg(1, 1) shouldBe Theme.dark.muted
    surface.getFg(typed, 1) shouldBe Theme.dark.panel.foreground
  }

  "A file dialog" should "have its values in one column and its keys in the palette's words" in {
    val rows = rowsOf(
      Modal.FileWorkflow(
        FileWorkflowState(FileWorkflowMode.SaveAs, "draft.md", "/home/", activeField = FileWorkflowField.Filename)
      )
    )
    val value = rows.find(_.contains("Filename")).getOrElse(fail("no name")).indexOf("draft.md")

    rows.find(_.contains("Path")).map(_.indexOf("/home/")) shouldBe Some(value)
    rows.find(_.contains("Format")).map(_.indexOf("Markdown")) shouldBe Some(value)
    rows.map(_.trim) should contain("Enter submit • Esc cancel • Tab switch field • ↓ suggestions")
  }

  "A message that wraps" should "have its lines closer together than the rows round it" in {
    val message = "Safe mode uses default settings, without your session, language servers or project tasks. " * 4
    val confirm = Modal.Confirm(ConfirmPrompt.startedInSafeMode(2).copy(message = List(message.trim)))
    val boxes   = planned(confirm, cellGrid = false).paintBoxes
    def topPx(box: SurfacePaintBox) = math.round(box.rect.y * metrics.lineHeight).toInt
    val lines                       = boxes.filter(_.text.exists(text => message.contains(text))).map(topPx)
    val answers                     = boxes.filter(_.actionId.isDefined).map(topPx)

    lines.size should be > 2
    lines.sliding(2).map(pair => pair(1) - pair(0)).toSet should have size 1
    (lines(1) - lines(0)) should be < (answers(1) - answers(0))
  }
