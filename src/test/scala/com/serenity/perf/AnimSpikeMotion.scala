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

  /** A way in or out: how long, over what curve, from how far and from what size. */
  final private[perf] case class Motion(
      name: String,
      ms: Double,
      curve: (Double, Double, Double, Double),
      travelPx: Double,
      from: Double,
      in: Boolean
  ):
    def still: Motion = copy(name = s"$name.no_scale", from = 1.0)

  private val Gentle = (0.16, 1.0, 0.3, 1.0)
  private val Quick  = (0.2, 0.8, 0.2, 1.0)
  private val Appear = Motion("appear_290", 290, Gentle, 14, 0.985, in = true)
  private val Leave  = Motion("disappear_190", 190, Gentle, 7, 0.985, in = false)

  private[perf] val motions = List(
    Appear,
    Appear.still,
    Leave,
    Leave.still,
    Motion("snappy_in_180", 180, Quick, 8, 1.0, in = true),
    Motion("snappy_out_120", 120, Quick, 8, 1.0, in = false)
  )

  /** CSS `cubic-bezier`: the y of the curve where its x is `t`. */
  private def eased(curve: (Double, Double, Double, Double), t: Double): Double =
    val (x1, y1, x2, y2) = curve
    def at(a: Double, b: Double, u: Double): Double =
      3 * a * u * (1 - u) * (1 - u) + 3 * b * u * u * (1 - u) + u * u * u
    val (low, high) = (0 until 40).foldLeft((0.0, 1.0)) {
      case ((lo, hi), _) =>
        val mid = (lo + hi) / 2
        if at(x1, x2, mid) < t then (mid, hi) else (lo, mid)
    }
    at(y1, y2, (low + high) / 2)

  final private[perf] case class Pose(alpha: Int, dy: Double, scale: Double)

  private[perf] def poses(motion: Motion, hz: Int): Vector[Pose] =
    val count = math.ceil(motion.ms * hz / 1000).toInt
    (1 to count).toVector.map { n =>
      val along = eased(motion.curve, n.toDouble / count)
      val shown = if motion.in then along else 1 - along
      Pose((shown * 255).round.toInt, (1 - shown) * motion.travelPx, motion.from + (1 - motion.from) * shown)
    }

  /** Every frame of each motion at 60 and 144 Hz, as played `Plays` times over: how long a frame takes, and how many
    * miss the display's next refresh.
    */
  private[perf] def play(label: String)(frame: Pose => Unit): Unit =
    for
      motion <- motions
      hz     <- List(60, 144)
    do
      val steps = poses(motion, hz)
      (0 until 15).foreach(_ => steps.foreach(frame))
      val ms = (0 until 25)
        .flatMap(_ =>
          steps.map { pose =>
            val t0 = System.nanoTime()
            frame(pose)
            (System.nanoTime() - t0) / 1e6
          }
        )
        .sorted
      val late = ms.count(_ > 1000.0 / hz)
      println(
        f"play.$label.${motion.name}.${hz}hz  frames=${steps.size}%d p50=${ms(ms.size / 2)}%.2f ms p95=${ms(ms.size * 95 / 100)}%.2f ms max=${ms.last}%.2f ms late=${late * 100.0 / ms.size}%.1f%%"
      )

  private def drawPosed(canvas: Canvas, image: Image, scale: Int, pose: Pose): Unit =
    val paint = new Paint()
    paint.setAlpha(pose.alpha)
    val (w, h) = (panelW * scale * pose.scale, panelH * scale * pose.scale)
    val left   = panelX * scale + (panelW * scale - w) / 2
    val top    = (panelY + pose.dy) * scale + (panelH * scale - h) / 2
    if pose.scale == 1.0 then canvas.drawImage(image, left.round.toFloat, top.round.toFloat, paint)
    else
      val _ = canvas.drawImageRect(
        image,
        Rect.Companion.makeWH(image.getWidth.toFloat, image.getHeight.toFloat),
        Rect.Companion.makeXYWH(left.toFloat, top.toFloat, w.toFloat, h.toFloat),
        SamplingMode.Companion.getLINEAR,
        paint,
        true
      )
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
    play(s"raster_skia.${scale}x") { pose =>
      shown.getCanvas.drawImageRect(pixels, moved, moved, SamplingMode.Companion.getDEFAULT, copy, true)
      drawPosed(shown.getCanvas, image, scale, pose)
    }

  /** The Swing window's own way: the base image and then the panel's, through Java2D, in one immediate paint. */
  private def swing(scale: Int): Unit =
    import java.awt.image.BufferedImage
    import java.awt.{AlphaComposite, Graphics, Graphics2D, RenderingHints, Toolkit}
    def blocks(w: Int, h: Int, ground: java.awt.Color): BufferedImage =
      val made = new BufferedImage(w * scale, h * scale, BufferedImage.TYPE_INT_RGB)
      val g    = made.createGraphics()
      g.setColor(ground)
      g.fillRect(0, 0, made.getWidth, made.getHeight)
      g.setColor(java.awt.Color.DARK_GRAY)
      for y <- 0 until h by 17; x <- 0 until w by 9 do g.fillRect(x * scale, y * scale, 5 * scale, 9 * scale)
      g.dispose()
      made
    val base  = blocks(pageW, pageH, java.awt.Color.WHITE)
    val panel = blocks(panelW, panelH, new java.awt.Color(240, 240, 245))
    val pose  = new java.util.concurrent.atomic.AtomicReference(Pose(255, 0, 1))
    val canvas = new javax.swing.JPanel:
      override def paintComponent(g: Graphics): Unit =
        val g2  = g.create().asInstanceOf[Graphics2D]
        val now = pose.get
        g2.drawImage(base, 0, 0, pageW, pageH, this)
        g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, now.alpha / 255f))
        g2.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BILINEAR)
        val at = g2.getTransform
        g2.translate(panelX + panelW * (1 - now.scale) / 2, panelY + now.dy + panelH * (1 - now.scale) / 2)
        g2.scale(now.scale, now.scale)
        g2.drawImage(panel, 0, 0, panelW, panelH, this)
        g2.setTransform(at)
        g2.dispose()
    canvas.setPreferredSize(new java.awt.Dimension(pageW, pageH))
    val frame = new javax.swing.JFrame()
    frame.setUndecorated(true)
    frame.add(canvas)
    javax.swing.SwingUtilities.invokeAndWait { () =>
      frame.pack()
      frame.setVisible(true)
    }
    Thread.sleep(500)
    println(s"swing transform ${canvas.getGraphicsConfiguration.getDefaultTransform.getScaleX}")
    javax.swing.SwingUtilities.invokeAndWait { () =>
      play(s"swing_java2d.${scale}x") { next =>
        pose.set(next)
        canvas.paintImmediately(panelX - 1, panelY - 1, panelW + 2, panelH + Travel)
        Toolkit.getDefaultToolkit.sync()
      }
    }
    frame.dispose()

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
        def present(pose: Pose, finish: Boolean): Unit =
          made.offscreen.draw(made.window.getCanvas, 0, 0, copy)
          drawPosed(made.window.getCanvas, image, scale, pose)
          context.direct.flushAndSubmit(made.window, finish)
        play(s"gl_thread.${scale}x")(present(_, finish = false))
        play(s"gl_finished.${scale}x")(present(_, finish = true))

  def main(args: Array[String]): Unit =
    sys.props.get("spike.swing").foreach { scale =>
      swing(scale.toInt)
      sys.exit(0)
    }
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
