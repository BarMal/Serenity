package com.serenity.perf

import cats.effect.IO
import com.serenity.ui.sdl.{Sdl, SdlGlWindow}
import com.serenity.ui.skia.{SkiaGlContext, SkiaGlTargets}
import org.jetbrains.skia.{BlendMode, Canvas, Color, Image, Paint, Rect, SamplingMode, Surface}

/** Animation spike, render half (unmerged): what one frame of a panel sliding and fading costs when the panel is an
  * image drawn over the finished page, rather than painted again. The panel is the palette's size on a laptop window.
  * Each frame moves the image by a pixel and changes its opacity, as a frame of motion does.
  */
object AnimSpikeMotion:

  private val (pageW, pageH)   = (1496, 965)
  private val (panelW, panelH) = (576, 450)
  private val (panelX, panelY) = (48, 400)
  private val Travel           = 24
  private val Warmups          = 200
  private val Samples          = 400

  private def times(work: Int => Unit): String =
    (0 until Warmups).foreach(work)
    val ms = (0 until Samples).map { i =>
      val t0 = System.nanoTime()
      work(i)
      (System.nanoTime() - t0) / 1e6
    }.sorted
    f"p50=${ms(Samples / 2)}%.3f ms  p95=${ms(Samples * 95 / 100)}%.3f ms"

  private def fillWithText(canvas: Canvas, w: Int, h: Int, scale: Int, ground: Int): Unit =
    canvas.clear(ground)
    val ink = new Paint()
    ink.setColor(Color.INSTANCE.makeARGB(255, 40, 40, 40))
    (0 until h * scale by 17 * scale).foreach(y =>
      (0 until w * scale by 9 * scale).foreach(x =>
        canvas.drawRect(Rect.Companion.makeXYWH(x.toFloat, y.toFloat, 5f * scale, 9f * scale), ink)
      )
    )
    ink.close()

  private def panelImage(scale: Int): Image =
    val surface = Surface.Companion.makeRasterN32Premul(panelW * scale, panelH * scale)
    fillWithText(surface.getCanvas, panelW, panelH, scale, Color.INSTANCE.makeARGB(255, 240, 240, 245))
    val image = surface.makeImageSnapshot()
    surface.close()
    image

  private def dyOf(frame: Int): Int    = frame       % Travel
  private def alphaOf(frame: Int): Int = 40 + (frame % Travel) * 9

  private def drawPanel(canvas: Canvas, image: Image, scale: Int, frame: Int): Unit =
    val paint = new Paint()
    paint.setAlpha(alphaOf(frame))
    canvas.drawImage(image, (panelX * scale).toFloat, ((panelY + dyOf(frame)) * scale).toFloat, paint)
    paint.close()

  /** The window's image gets the page back where the panel was and will be, then the panel. */
  private def raster(scale: Int): Unit =
    val page = Surface.Companion.makeRasterN32Premul(pageW * scale, pageH * scale)
    fillWithText(page.getCanvas, pageW, pageH, scale, Color.WHITE)
    val shown  = Surface.Companion.makeRasterN32Premul(pageW * scale, pageH * scale)
    val image  = panelImage(scale)
    val pixels = page.makeImageSnapshot()
    val moved = Rect.Companion.makeXYWH(
      (panelX * scale).toFloat,
      (panelY * scale).toFloat,
      (panelW * scale).toFloat,
      ((panelH + Travel) * scale).toFloat
    )
    val copy = new Paint()
    copy.setBlendMode(BlendMode.SRC)
    println(s"motion.raster.image_over_page.${scale}x  " + times { i =>
      shown.getCanvas.drawImageRect(pixels, moved, moved, SamplingMode.Companion.getDEFAULT, copy, true)
      drawPanel(shown.getCanvas, image, scale, i)
    })
    println(s"motion.raster.capture_panel.${scale}x  " + times { _ =>
      val made = panelImage(scale)
      made.close()
    })

  private def gl(context: SkiaGlContext, scale: Int): Unit =
    val targets = SkiaGlTargets(context)
    targets.ensure(pageW * scale, pageH * scale, scale.toDouble) match
      case Left(reason) => println(s"no target: $reason")
      case Right(made) =>
        fillWithText(made.offscreen.getCanvas, pageW, pageH, scale, Color.WHITE)
        val onCpu = panelImage(scale)
        val own   = made.offscreen.makeSurface(panelW * scale, panelH * scale)
        own.getCanvas.drawImage(onCpu, 0f, 0f)
        val image = own.makeImageSnapshot()
        val copy  = new Paint()
        copy.setBlendMode(BlendMode.SRC)
        def present(i: Int, panel: Boolean, finish: Boolean): Unit =
          made.offscreen.draw(made.window.getCanvas, 0, 0, copy)
          if panel then drawPanel(made.window.getCanvas, image, scale, i)
          context.direct.flushAndSubmit(made.window, finish)
        for finish <- List(false, true) do
          val suffix = if finish then ".gpu_finished" else ""
          println(s"motion.gl.page_alone$suffix.${scale}x  " + times(present(_, panel = false, finish)))
          println(s"motion.gl.image_over_page$suffix.${scale}x  " + times(present(_, panel = true, finish)))

  def main(args: Array[String]): Unit =
    List(1, 2).foreach(raster)
    import cats.effect.unsafe.implicits.global
    Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
      case Left(error) => println(s"no SDL: ${error.describe}")
      case Right(sdl) =>
        SdlGlWindow
          .open(
            sdl,
            SdlGlWindow.Settings(
              "anim spike",
              2 * pageW,
              2 * pageH,
              Some(sys.props.getOrElse("serenity.sdl3.driver", "offscreen"))
            )
          )
          .use {
            case Right(window) =>
              window.renderer.flatMap(name => IO.println(s"gl_renderer $name")) >> window.onSdlThread { owner =>
                SkiaGlContext.open(owner) match
                  case Right(context) =>
                    try List(1, 2).foreach(gl(context, _))
                    finally context.close()
                  case Left(error) => println(s"no context: ${error.describe}")
              }.void
            case Left(error) => IO.println(s"no window: ${error.describe}")
          }
          .unsafeRunSync()
