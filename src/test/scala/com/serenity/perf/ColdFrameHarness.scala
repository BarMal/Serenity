package com.serenity.perf

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import cats.effect.unsafe.implicits.global
import com.serenity.command.CommandRegistry
import com.serenity.config.{AppConfig, DockedCornerStyle, StatusLinePlacement, TabStripMode}
import com.serenity.diagnostics.{FrameCounter, FrameCounts}
import com.serenity.keystroke.events.{Event, InsertChar}
import com.serenity.richtext.RichTextDocument
import com.serenity.state.manager.StateManagerTestFacade.{createBuffer, executeCommand, switchToPane, updateState}
import com.serenity.state.manager.{DamageProducer, RenderCaches}
import com.serenity.state.models.*
import com.serenity.testkit.{
  ArgbPixels,
  FrameDiff,
  FrameMismatchDump,
  FramePlanReport,
  PresentAreas,
  ReleasesStateManagers,
  TestMeasure
}
import com.serenity.ui.layout.{BundledInterFont, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{FontSpec, FrameOutput, FramePlan, RendererFramePlanner, ScreenIdentity, ThumbPaint}
import com.serenity.{FrameBackend, FramePixels, SkiaFrames, setCursorPosition, splitPaneHorizontal, splitPaneVertical}

/** Draws a document through the window's incremental path, one image of a pool at a time, and compares each frame with
  * a cold frame of the same state. The window shows only the rects each frame names, as in
  * [[PageDownRichDocumentFramesSpec]]; every font is one the repository ships, so the wraps, and the rows a frame
  * draws, do not depend on what the platform maps a logical family to.
  */
trait ColdFrameHarness extends ReleasesStateManagers:
  this: org.scalatest.TestSuite =>

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  protected val codeFont = FontSpec(
    "Monaspace Neon",
    "Monaspace Neon Regular",
    12f,
    bold = false,
    italic = false,
    ligatures = false,
    strikethrough = false
  )

  protected val textFont    = BundledInterFont.spec(15f)
  protected val uiFont      = BundledInterFont.spec(codeFont.sizePt)
  protected val cellMetrics = TestMeasure.cellMetrics(codeFont)
  protected val uiMetrics   = TestMeasure.cellMetrics(uiFont)

  protected val windowWidth  = 640
  protected val windowHeight = 600
  protected val viewport     = ViewportSize(windowWidth / cellMetrics.charWidth, windowHeight / cellMetrics.lineHeight)

  protected val baseConfig: AppConfig =
    AppConfig.default
      .withDockedCornerStyle(DockedCornerStyle.Flush)
      .withStatusLinePlacement(StatusLinePlacement.Pinned)
      .withLineNumbers(false)
      .withPaneHeaders(false)
      .withScrollbar(false)
      .withTabStrip(TabStripMode.Off)

  /** The renderer the frames are drawn with. A spec pins another only for a gap the suite records. */
  protected def referenceFrames: FrameBackend = SkiaFrames

  /** The caches of one window, or of one cold frame. A spec that draws in a font of its own installs it here. */
  protected def newCaches(): RenderCaches = TestMeasure.renderCaches()

  private def imagePoolSize(persists: Boolean): Int = if persists then 2 else 1

  private def deviceWidthPx(scale: Double): Int  = math.ceil(windowWidth * scale).toInt
  private def deviceHeightPx(scale: Double): Int = math.ceil(windowHeight * scale).toInt

  final protected class Pooled(scale: Double, persists: Boolean, frames: FrameImages, caches: RenderCaches):

    def this(scale: Double, persists: Boolean = true, caches: RenderCaches = newCaches()) =
      this(
        scale,
        persists,
        FrameImages(deviceWidthPx(scale), deviceHeightPx(scale), imagePoolSize(persists), referenceFrames),
        caches
      )

    private val images      = frames.drawn
    private val screenImage = frames.screen
    caches.frameCounters.setEnabled(true)
    private val screen     = ScreenIdentity(this)
    private val drawn      = AtomicInteger(0)
    private val lastOutput = AtomicReference(FrameOutput(screen, new AtomicReference(None)))

    /** What the planner drew and kept for the latest frame. */
    def lastPlan: Option[FramePlan] = lastOutput.get.lastPlan.get

    def render(state: AppState, damage: Damage): ArgbPixels = renderFrame(state, damage).pixels

    /** Draws the frame and returns the pixels the window shows: the screen, which later frames draw over, with the
      * frame's scrollbar thumbs filled over it as a window fills them when it presents a frame.
      */
    def renderFrame(state: AppState, damage: Damage): FramePixels =
      val image = images(drawn.getAndIncrement() % images.length)
      val surface = referenceFrames.surfaceOver(
        image,
        cellMetrics,
        codeFont,
        windowWidth,
        windowHeight,
        scale,
        persists,
        caches,
        Some(screen)
      )
      val repaintRegion = new AtomicReference[Option[List[PixelRect]]](None)
      val output        = FrameOutput(screen, repaintRegion)
      lastOutput.set(output)
      val plan = RendererFramePlanner.renderFrame(
        state,
        cursorVisible = false,
        surface,
        viewport,
        caches.authoritativeScene.forState(state, viewport, codeFont, textFont),
        codeFont,
        textFont,
        uiFont,
        cellMetrics,
        uiMetrics,
        None,
        Some(output),
        damage,
        caches = caches
      )
      present(image, repaintRegion.get())
      referenceFrames.presented(screenImage, plan.fold(List.empty[ThumbPaint])(_.thumbs), scale)

    def rowsDrawn: Long = caches.frameCounters.lastFrame(FrameCounter.RowsDrawn)

    def counts: FrameCounts = caches.frameCounters.lastFrame

    private def present(image: FramePixels, region: Option[List[PixelRect]]): Unit =
      PresentAreas.of(region, image.recordedPaint, scale, image.widthPx, image.heightPx) match
        case None => screenImage.blit(image, 0, 0, image.widthPx, image.heightPx)
        case Some(areas) =>
          areas.foreach(area => screenImage.blit(image, area.x, area.y, area.width, area.height))

  protected val oracleImages: OracleImages = OracleImages(referenceFrames)

  /** How many failing steps of one session get the full report and its PNGs; the rest get the short line. */
  private val FullReports = 3

  /** Draws the cold frame of `state` into lent images, with caches made for this frame alone, and runs `use` on it
    * before the images go back; the frame is valid only inside `use`.
    */
  protected def coldFrameWith[A](state: AppState, scale: Double)(use: ArgbPixels => A): A =
    coldFramePixelsWith(state, scale)(pixels =>
      use(ArgbPixels.adopting(deviceWidthPx(scale), deviceHeightPx(scale), pixels))
    )

  /** The same, read as pixels, which builds no image. */
  protected def coldFramePixelsWith[A](state: AppState, scale: Double)(use: Array[Int] => A): A =
    oracleImages.lend(deviceWidthPx(scale), deviceHeightPx(scale), imagePoolSize(persists = false)) { frames =>
      use(
        Pooled(scale, persists = false, frames, newCaches())
          .renderFrame(state, Damage.Everything)
          .rgbPixels
      )
    }

  protected def differing(drawn: ArgbPixels, state: AppState, scale: Double): Seq[(Int, Int)] =
    coldFrameWith(state, scale)(cold => FrameDiff.differing(drawn, cold))

  protected def differingPixels(drawn: Array[Int], state: AppState, scale: Double): Seq[(Int, Int)] =
    coldFramePixelsWith(state, scale)(cold =>
      FrameDiff.differing(drawn, cold, deviceWidthPx(scale), deviceHeightPx(scale))
    )

  protected def summary(d: Seq[(Int, Int)]): String =
    val ys = d.map(_._2)
    val xs = d.map(_._1)
    s"${d.size} px differ, x ${xs.minOption.getOrElse(0)}-${xs.maxOption.getOrElse(0)}, y ${ys.minOption.getOrElse(0)}-${ys.maxOption.getOrElse(0)}"

  protected def failureLine(step: Int, label: String, diff: Seq[(Int, Int)], plan: Option[FramePlan]): String =
    s"step $step ($label): ${summary(diff)}; ${FramePlanReport.describe(plan)}"

  /** [[failureLine]] plus what a log needs to say why: the colours of the first differing pixels in each frame, which
    * of them lie outside every rect the window presented, and the frames as PNGs beside the JUnit reports.
    */
  protected def failureReport(
    step: Int,
    label: String,
    drawn: ArgbPixels,
    cold: ArgbPixels,
    diff: Seq[(Int, Int)],
    plan: Option[FramePlan],
    scale: Double
  ): String =
    val coverage = FramePlanReport.coverage(plan, diff, scale, drawn.widthPx, drawn.heightPx)
    s"${failureLine(step, label, diff, plan)}\n${FrameMismatchDump.write(s"step $step $label", drawn, cold, diff, Some(coverage))}"

  final protected class Session(document: RichTextDocument, scale: Double, config: AppConfig = baseConfig):
    private val (stateManager, id) =
      LaptopFrameBenchmarks.stateManagerHolding(document.plainText, config, grid = viewport)
    stateManager
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.updatedWith(id)(
              _.map(b => b.copy(richText = b.richText.withSyncedDocument(Some(document), b.document.contentVersion)))
            )
          )
        )
      )
      .unsafeRunSync()
    private val frames       = Pooled(scale)
    private val paneId       = stateManager.getCurrentState.unsafeRunSync().persisted.layout.editorPanes.keys.head
    private val shown        = AtomicReference(stateManager.getCurrentState.unsafeRunSync())
    private val failures     = AtomicReference(Vector.empty[String])
    private val stepCount    = AtomicInteger(0)
    private val reported     = AtomicInteger(0)
    private val onScreen     = AtomicReference(frames.renderFrame(shown.get, Damage.Everything).rgbPixels)
    private val priorPlan    = AtomicReference(Option.empty[FramePlan])
    private val built        = AtomicInteger(0)
    private val layoutCaches = TestMeasure.renderCaches()

    def placeCursor(line: Int, column: Int): Unit =
      val before = shown.get
      stateManager.setCursorPosition(paneId, line, column).unsafeRunSync()
      val after = stateManager.getCurrentState.unsafeRunSync()
      shown.set(after)
      val _ = frames.renderFrame(after, DamageProducer.forTransition(before, after))

    /** The first edit changes the buffer's chrome as well as its rows; later keystrokes change rows alone. */
    def markModified(): Unit =
      placeCursor(2, 0)
      apply(InsertChar('w'), "first edit")

    def apply(event: Event, label: String): Unit =
      step(label)(stateManager.applyEvent(event).unsafeRunSync())

    /** Runs the command called `name`, as the command palette would. */
    def command(name: String, label: String): Unit =
      CommandRegistry.withToggleUI.findCommand(name) match
        case Some(found) => step(label)(stateManager.executeCommand(found).unsafeRunSync())
        case None        => failures.updateAndGet(_ :+ s"$label: no command named $name")

    /** Opens `text` in a new pane beside (or, for `stacked`, below) the first, and makes it the active one. */
    def split(text: String, stacked: Boolean, label: String): Unit =
      step(label) {
        given com.serenity.rope.Balance = com.serenity.rope.Balance.default
        val buffer                      = stateManager.createBuffer(text, None).unsafeRunSync()
        val opened =
          if stacked then stateManager.splitPaneVertical(paneId, Some(buffer))
          else stateManager.splitPaneHorizontal(paneId, Some(buffer))
        val pane = opened.unsafeRunSync()
        stateManager.switchToPane(pane).unsafeRunSync()
      }

    /** Makes the `index`th pane, in the order they were opened, the active one. */
    def focusPane(index: Int, label: String): Unit =
      step(label) {
        stateManager.getCurrentState
          .unsafeRunSync()
          .persisted
          .layout
          .orderedPaneIds
          .lift(index)
          .foreach(pane => stateManager.switchToPane(pane).unsafeRunSync())
      }

    /** Replaces the whole state the way a setting change would, then compares the frame it draws with a cold one. */
    /** `update` committed as a background result lands, then `event`, drawn in one frame: a result that arrives just
      * before a key, as a busy JVM's spell lane can deliver one.
      */
    def landingBefore(event: Event, label: String)(update: AppState => AppState): Unit =
      step(label) {
        stateManager.updateState(update).unsafeRunSync()
        stateManager.applyEvent(event).unsafeRunSync()
      }

    def change(label: String)(update: AppState => AppState): Unit =
      step(label)(stateManager.updateState(update).unsafeRunSync())

    private def step(label: String)(act: => Unit): Unit =
      val before = shown.get
      priorPlan.set(frames.lastPlan)
      act
      val after = stateManager.getCurrentState.unsafeRunSync()
      shown.set(after)
      val drawn = frames.renderFrame(after, DamageProducer.forTransition(before, after)).rgbPixels
      onScreen.set(drawn)
      val n = stepCount.incrementAndGet()
      coldFramePixelsWith(after, scale) { cold =>
        val diff = FrameDiff.differing(drawn, cold, deviceWidthPx(scale), deviceHeightPx(scale))
        if diff.nonEmpty then
          val full = reported.incrementAndGet() <= FullReports
          val report =
            if full then
              val (width, height) = (deviceWidthPx(scale), deviceHeightPx(scale))
              val drawnPixels     = ArgbPixels.adopting(width, height, drawn)
              val coldPixels      = ArgbPixels.adopting(width, height, cold)
              failureReport(n, label, drawnPixels, coldPixels, diff, frames.lastPlan, scale)
            else failureLine(n, label, diff, frames.lastPlan)
          failures.updateAndGet(_ :+ s"$report\n${transitionClue(before, after)}")
      }

    /** What a failing step's transition carried that the frame's damage reads (#3182): each buffer's diagnostic lines
      * that differ between `before` and `after`, whether the edit's recorded move was the one taken, the frame before's
      * plan (what the back buffer last had drawn), and the diagnostic lines that effects still pending would change.
      * Waiting for those effects happens on the failing path only.
      */
    private def transitionClue(before: AppState, after: AppState): String =
      def diagnosticsOf(state: AppState, buffer: Buffer) =
        state.runtime.languageService.diagnosticsState.diagnostics
          .getOrElse(com.serenity.spellcheck.SpellChecker.diagnosticsUri(buffer), LineDiagnostics.empty)
      val perBuffer = after.persisted.buffers.values.toList.map { buffer =>
        val was     = before.persisted.buffers.get(buffer.id).fold(LineDiagnostics.empty)(diagnosticsOf(before, _))
        val now     = diagnosticsOf(after, buffer)
        val uri     = com.serenity.spellcheck.SpellChecker.diagnosticsUri(buffer)
        val move    = after.runtime.languageService.diagnosticsState.lastMoves.get(uri)
        val trusted = move.exists(known => (known.before eq was) && (known.after eq now))
        val changed = AnnotationLineIndex.changedLines(was, now, move).toList.sorted
        s"buffer ${buffer.id}: ${now.all.size} diagnostics, lines changed ${changed.mkString(",")}; move taken $trusted" +
          s" (move lines ${move.fold("none")(_.lines.toList.sorted.mkString(","))})"
      }
      stateManager.runtimeLifecycle.awaitEffects.unsafeRunSync()
      val settled = stateManager.getCurrentState.unsafeRunSync()
      val pending = after.persisted.buffers.values.toList.map { buffer =>
        val lines = AnnotationLineIndex.changedLines(diagnosticsOf(after, buffer), diagnosticsOf(settled, buffer))
        s"buffer ${buffer.id}: ${lines.toList.sorted.mkString(",")}"
      }
      s"transition: ${perBuffer.mkString("; ")}; frame before: ${FramePlanReport.describe(priorPlan.get)};" +
        s" lines pending effects change: ${pending.mkString("; ")}"

    /** What a cold frame draws for the state as it now stands. */
    def coldFrame(): ArgbPixels =
      built.incrementAndGet()
      Pooled(scale, persists = false).render(shown.get, Damage.Everything)

    def currentState: AppState = shown.get

    /** What the latest frame counted. */
    def lastFrameCounts: FrameCounts = frames.counts

    /** What the planner drew and kept for the latest frame. */
    def planOfLastFrame: Option[FramePlan] = frames.lastPlan

    /** What the window shows after the latest step. */
    def screen: ArgbPixels =
      built.incrementAndGet()
      ArgbPixels(deviceWidthPx(scale), deviceHeightPx(scale), onScreen.get)

    /** How many images this session has built; a step builds none. */
    def imagesBuilt: Int = built.get

    def mismatches: List[String] = failures.get.take(4).toList

    def rowsDrawnByLastFrame: Long = frames.rowsDrawn

    /** The buffer line and text of each row the pane shows now, as its layout wraps them, read through caches of its
      * own so the frames stay as they would be drawn without it.
      */
    def rowTexts: Vector[(Int, String)] =
      layoutCaches.authoritativeScene
        .forState(shown.get, viewport, codeFont, textFont)
        .textSnapshots
        .get(paneId)
        .fold(Vector.empty)(_.visualLines.map(line => line.bufferLine -> line.text))
