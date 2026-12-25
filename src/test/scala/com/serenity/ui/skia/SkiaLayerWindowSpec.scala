package com.serenity.ui.skia

import java.awt.image.BufferedImage
import java.awt.{Dimension, GraphicsEnvironment, Rectangle, Robot}
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO
import javax.swing.SwingUtilities

import scala.annotation.tailrec

import com.serenity.config.WindowChromeMode
import com.serenity.state.manager.{DamageProducer, RenderCaches}
import com.serenity.state.models.*
import com.serenity.testkit.{AwtFonts, DisplayExclusive, TestMeasure}
import com.serenity.ui.color.RenderColor
import com.serenity.ui.renderer.{FrameSurfaceFactory, RendererCursorOverlay, RendererEntryPoints}
import com.serenity.ui.terminal.{ImeRequestsHost, SwingWindow}
import com.serenity.ui.theme.DefaultThemes
import com.serenity.{FrameBackend, PersistedFrameFixture, SkiaFrames}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The GPU layer behind a real `SwingWindow` on a display (Xvfb on Linux, a desktop session on Windows and macOS):
  * frames and carets go through the renderer's entry points. Where Skiko has no GL context it falls back to its
  * software redrawer; the Windows and macOS runners use Direct3D and Metal. Cancelled without a display.
  */
class SkiaLayerWindowSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  override protected def frames: FrameBackend = SkiaFrames

  private val evidence  = Path.of("target", "test-reports", "skia-layer-window")
  private val uiMetrics = TestMeasure.cellMetrics(uiFont)

  private def settle(): Unit =
    SwingUtilities.invokeAndWait(() => ())
    SwingUtilities.invokeAndWait(() => ())

  private def withWindow[A](body: SwingWindow => A): A =
    assume(!GraphicsEnvironment.isHeadless, "Presenting frames needs a real window, which needs a display")
    DisplayExclusive:
      val window = new SwingWindow(
        new Dimension(logicalW, logicalH),
        cellMetrics,
        WindowChromeMode.Custom,
        cellMetrics,
        env = Map("XDG_SESSION_TYPE" -> "x11")
      )
      try
        window.start()
        settle()
        body(window)
      finally
        window.stop()
        settle()

  private def render(window: SwingWindow, state: AppState, caches: RenderCaches, surfaces: FrameSurfaceFactory): Unit =
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      window,
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      uiMetrics,
      None,
      repaintOnFlush = true,
      Damage.Everything,
      caches,
      surfaces
    )
    settle()

  /** What is on the screen over the canvas: the layer's pixels, which a Swing paint of the canvas does not hold. */
  private def onScreen(window: SwingWindow): BufferedImage =
    val origin = new java.util.concurrent.atomic.AtomicReference[java.awt.Point]()
    SwingUtilities.invokeAndWait(() => origin.set(window.canvas.getLocationOnScreen))
    new Robot().createScreenCapture(new Rectangle(origin.get(), window.canvas.getSize))

  private def keep(name: String, image: BufferedImage): Unit =
    Files.createDirectories(evidence)
    val _ = ImageIO.write(image, "png", evidence.resolve(s"$name.png").toFile)

  private def canvasImage(window: SwingWindow): BufferedImage =
    val canvas = window.canvas
    val image  = new BufferedImage(canvas.getWidth.max(1), canvas.getHeight.max(1), BufferedImage.TYPE_INT_RGB)
    SwingUtilities.invokeAndWait { () =>
      val g = image.createGraphics()
      try canvas.paint(g)
      finally g.dispose()
    }
    image

  private def inkMap(image: BufferedImage): Vector[Boolean] =
    val all        = image.getRGB(0, 0, image.getWidth, image.getHeight, null, 0, image.getWidth).map(_ & 0xffffff)
    val background = all.groupBy(identity).maxBy(_._2.length)._1
    val (w, h)     = (cellMetrics.charWidth, cellMetrics.lineHeight)
    val columns    = image.getWidth / w
    val rows       = image.getHeight / h
    Vector.tabulate(rows * columns) { index =>
      val (left, top) = (index % columns * w, index / columns * h)
      (for
        y <- top until top + h
        x <- left until left + w
      yield all(y * image.getWidth + x)).exists(_ != background)
    }

  @tailrec
  private def awaited(condition: => Boolean, deadlineNanos: Long): Boolean =
    if condition then true
    else if System.nanoTime() >= deadlineNanos then false
    else
      Thread.sleep(25)
      awaited(condition, deadlineNanos)

  private def eventually(what: String)(condition: => Boolean): Unit =
    withClue(s"timed out waiting for $what: ")(awaited(condition, System.nanoTime() + 15_000_000_000L) shouldBe true)

  "A window presenting through the Skia layer" should "show the same cells as the Skia raster for prose and for code" in
    withWindow { window =>
      List("prose" -> proseLines, "code" -> codeLines).foreach {
        case (name, lines) =>
          val state = stateOf(lines.mkString("\n"), CursorPosition(2, 3))
          render(window, state, TestMeasure.renderCaches(), SkiaRasterSurfaceFactory)
          val raster = canvasImage(window)
          // The layer is added over the canvas by the first layer frame, so the raster frame is taken first.
          render(window, state, TestMeasure.renderCaches(), SkiaLayerSurfaceFactory)
          val layerHost = window.canvas.getComponents.length
          layerHost should be >= 1
          val left = inkMap(raster)
          def agreement(shown: BufferedImage): Double =
            val right = inkMap(shown)
            left.zip(right).count(_ == _).toDouble / left.length
          eventually("the layer's frame on screen")(inkMap(onScreen(window)).count(identity) > 20)
          eventually("the layer's whole frame on screen")(agreement(onScreen(window)) >= 0.95)
          val skia = onScreen(window)
          keep(s"$name-skia-raster", raster)
          keep(s"$name-skia-layer", skia)
          left.length shouldBe inkMap(skia).length
          withClue(s"$name: share of cells where the Skia raster and the layer agree on ink: ")(
            agreement(skia) should be >= 0.95
          )
      }
    }

  /** The layer with image frames, as `auto` now makes it, whatever the property says. */
  private val imageLayer =
    new LayerSurfaceFactory(
      canvas => SkiaLayerHost.create(canvas),
      SkiaRasterSurfaceFactory,
      LayerFrames.Image
    )

  private def present(window: SwingWindow, state: AppState, damage: Damage, caches: RenderCaches): Unit =
    RendererEntryPoints.render(
      state,
      cursorVisible = false,
      window,
      AwtFonts.spec(codeFont),
      AwtFonts.spec(textFont),
      AwtFonts.spec(uiFont),
      uiMetrics,
      None,
      repaintOnFlush = true,
      damage,
      caches,
      imageLayer
    )
    settle()

  private def pixelsOf(image: BufferedImage): Array[Int] =
    image.getRGB(0, 0, image.getWidth, image.getHeight, null, 0, image.getWidth).map(_ & 0xffffff)

  /** A stale glyph differs by hundreds of pixels; a few may differ where a repainted row meets a kept one and the two
    * frames blend the one pixel they share differently (the artefact `SkiaRasterWindowSpec` forgives).
    */
  private val MostPixelsDiffering = 8

  private def differing(a: BufferedImage, b: BufferedImage): Int =
    pixelsOf(a).zip(pixelsOf(b)).count(_ != _)

  /** The screen once it shows something, differs from `before` and has stopped changing: two captures in a row agree. A
    * layer that has not painted yet is a stable blank, so a picture without ink is never taken as settled.
    */
  @tailrec
  private def settledScreen(
    window: SwingWindow,
    before: Option[BufferedImage],
    previous: Option[BufferedImage],
    deadlineNanos: Long
  ): BufferedImage =
    val shot  = onScreen(window)
    val inked = inkMap(shot).count(identity) > 20
    if inked && before.forall(differing(_, shot) > 0) && previous.exists(differing(_, shot) == 0) then shot
    else if System.nanoTime() >= deadlineNanos then fail("the layer's frame never settled on a new picture")
    else settledScreen(window, before, Some(shot), deadlineNanos)

  /** Captures the screen until one capture is within [[MostPixelsDiffering]] of `expected`, or time runs out, and
    * returns the closest capture with its distance: the one asserted on is the one that was measured.
    */
  @tailrec
  private def closestScreen(
    window: SwingWindow,
    expected: BufferedImage,
    best: Option[(Int, BufferedImage)],
    deadlineNanos: Long
  ): (Int, BufferedImage) =
    val shot     = onScreen(window)
    val distance = differing(shot, expected)
    val closest  = best.filter(_._1 <= distance).getOrElse((distance, shot))
    if closest._1 <= MostPixelsDiffering || System.nanoTime() >= deadlineNanos then closest
    else closestScreen(window, expected, Some(closest), deadlineNanos)

  it should "show, frame for frame, what a window drawing every frame from scratch shows, through typing, undo and scroll" in {
    val first  = stateOf(proseLines.mkString("\n"), CursorPosition(4, 5))
    val second = typedAt(first, proseLines, line = 4, text = "x")
    val third  = typedAt(second, proseLines, line = 6, text = "yz")
    val moved  = scrolledTo(third, 12)
    val steps = List(
      ("open", first, Damage.Everything),
      ("type", second, DamageProducer.forTransition(first, second)),
      ("type-2", third, DamageProducer.forTransition(second, third)),
      ("undo", second, DamageProducer.forTransition(third, second)),
      ("scroll", moved, DamageProducer.forTransition(second, moved)),
      ("back", second, DamageProducer.forTransition(moved, second))
    )
    val scratch = withWindow { window =>
      steps
        .foldLeft(Vector.empty[(String, BufferedImage)]) {
          case (done, (name, state, _)) =>
            present(window, state, Damage.Everything, TestMeasure.renderCaches())
            val shot = withClue(s"scratch frame after $name: ")(
              settledScreen(window, done.lastOption.map(_._2), None, System.nanoTime() + 15_000_000_000L)
            )
            keep(s"sequence-$name-scratch", shot)
            done :+ (name -> shot)
        }
    }
    withWindow { window =>
      val caches = TestMeasure.renderCaches()
      steps.zip(scratch).foreach {
        case ((name, state, damage), (_, expected)) =>
          present(window, state, damage, caches)
          val (distance, shown) = closestScreen(window, expected, None, System.nanoTime() + 15_000_000_000L)
          keep(s"sequence-$name-incremental", shown)
          keep(s"sequence-$name-scratch", expected)
          withClue(s"after $name, pixels differing from a frame drawn from scratch: ")(
            distance should be <= MostPixelsDiffering
          )
      }
    }
  }

  it should "draw the caret over the retained frame, and decline the caret-only path only until a frame exists" in
    withWindow { window =>
      val state  = stateOf(proseLines.mkString("\n"), CursorPosition(2, 3))
      val caches = TestMeasure.renderCaches()
      RendererCursorOverlay.renderCursorOnly(
        state,
        cursorVisible = true,
        window,
        AwtFonts.spec(codeFont),
        AwtFonts.spec(textFont),
        AwtFonts.spec(uiFont),
        uiMetrics,
        Some(RenderColor.fromRgba(255, 255, 255)),
        caches
      ) shouldBe false

      RendererCursorOverlay.renderWithCursorOverlay(
        state,
        window,
        AwtFonts.spec(codeFont),
        AwtFonts.spec(textFont),
        AwtFonts.spec(uiFont),
        uiMetrics,
        Some(RenderColor.fromRgba(255, 255, 255)),
        Damage.Everything,
        caches,
        SkiaLayerSurfaceFactory
      )
      settle()
      val bounds = window.canvas.asInstanceOf[ImeRequestsHost].caretBounds
      withClue("the caret bounds the input method uses: ")(bounds should not be empty)
      val caret = bounds.getOrElse(new Rectangle(0, 0, 1, 1))
      eventually("the caret on screen") {
        val shown = onScreen(window)
        val x     = caret.x + caret.width / 2
        val y     = caret.y + caret.height / 2
        (shown.getRGB(x, y) & 0xffffff) == 0xffffff
      }
      keep("caret", onScreen(window))
    }

  /** The screen after a window is resized and its theme changed before its first frame, with the layer made either when
    * the window was shown or by that first frame.
    */
  private def firstFrameAfterChanges(prepared: Boolean): (BufferedImage, (Int, Int)) =
    withWindow { window =>
      if prepared then imageLayer.prepare(window.presentationSite)
      val shown    = (window.canvas.getWidth, window.canvas.getHeight)
      val viewport = window.viewportSize
      SwingUtilities.invokeAndWait(() =>
        SwingUtilities.getWindowAncestor(window.canvas).setSize(logicalW + 120, logicalH + 80)
      )
      // A slow runner can lay the frame out before the canvas has its new size, which would compare a frame drawn for
      // the old size with one drawn for the new.
      eventually("the canvas to take the window's new size")((window.canvas.getWidth, window.canvas.getHeight) != shown)
      // The frame is laid out for the size the canvas's resize event publishes, not the canvas's own: that event can
      // still be on its way when the canvas has its new size, and the frame was then laid out for the old one (#3079).
      eventually("the window to lay frames out for its new size")(window.viewportSize != viewport)
      settle()
      val themed = stateOf(codeLines.mkString("\n"), CursorPosition(2, 3))
      val light  = themed.copy(persisted = themed.persisted.copy(theme = DefaultThemes.bundled("light").get))
      present(window, light, Damage.Everything, TestMeasure.renderCaches())
      (
        settledScreen(window, None, None, System.nanoTime() + 15_000_000_000L),
        (window.canvas.getWidth, window.canvas.getHeight)
      )
    }

  "A layer made when the window is shown" should
    "show the first frame a layer made by that frame shows, after a resize and a theme change in between" in {
      val (early, earlySize) = firstFrameAfterChanges(prepared = true)
      val (late, lateSize)   = firstFrameAfterChanges(prepared = false)
      keep("prepared-first-frame", early)
      keep("unprepared-first-frame", late)
      (earlySize, (early.getWidth, early.getHeight)) shouldBe ((lateSize, (late.getWidth, late.getHeight)))
      differing(early, late) should be <= MostPixelsDiffering
    }
