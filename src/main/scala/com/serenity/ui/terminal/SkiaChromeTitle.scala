package com.serenity.ui.terminal

import java.awt.event.{ComponentAdapter, ComponentEvent}
import java.awt.image.BufferedImage
import java.awt.{Graphics, GraphicsEnvironment}
import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.AtomicReference
import javax.swing.{JPanel, SwingUtilities}

import com.serenity.ui.skia.SkiaTextRaster

/** The custom chrome's title, drawn by Skia off the event thread and only blitted when Swing paints, so the window's
  * first paint asks AWT to draw no text. AWT's first text costs tens of milliseconds of font setup on the event thread,
  * just when the window's first frame is waiting on it.
  */
final private[terminal] class SkiaChromeTitle(
    initialText: String,
    palette: () => SwingWindow.ChromePalette,
    font: () => SkiaChromeTitle.TitleFont,
    renderAhead: Runnable => Unit = SkiaChromeTitle.OffEventThread,
    onEventThread: Runnable => Unit = SwingUtilities.invokeLater(_)
) extends JPanel:
  import SkiaChromeTitle.{Shown, Wanted}

  private val textRef    = new AtomicReference(initialText)
  private val shownRef   = new AtomicReference(Option.empty[Shown])
  private val pendingRef = new AtomicReference(Option.empty[Wanted])

  setOpaque(true)
  SwingWindow.setAccessibleNameIfAvailable(this, initialText)
  addComponentListener(
    new ComponentAdapter:
      override def componentResized(e: ComponentEvent): Unit = refresh()
  )
  refresh()

  def showText(text: String): Unit =
    textRef.set(text)
    SwingWindow.setAccessibleNameIfAvailable(this, text)
    refresh()

  /** The palette or the font changed. */
  def restyle(): Unit =
    refresh()
    repaint()

  override def addNotify(): Unit =
    super.addNotify()
    refresh()

  override def paintComponent(g: Graphics): Unit =
    g.setColor(palette().titleBackground)
    g.fillRect(0, 0, getWidth, getHeight)
    shownRef.get().flatMap(shown => shown.image.map(shown.wanted.scale -> _)).foreach {
      case (scale, image) =>
        val width  = (image.getWidth / scale).round.toInt
        val height = (image.getHeight / scale).round.toInt
        val _      = g.drawImage(image, (getWidth - width) / 2, (getHeight - height) / 2, width, height, null)
    }

  /** What the title shows now and the face it resolves to, for a spec's failure message (#3170). */
  private[terminal] def shownForDiagnosis: String =
    val shown = shownRef.get().fold("nothing shown") { shown =>
      val image = shown.image.fold("no image")(drawn => s"${drawn.getWidth}x${drawn.getHeight}")
      s"text='${shown.wanted.text}' sizePx=${shown.wanted.style.sizePx} scale=${shown.wanted.scale} " +
        s"roomPx=${shown.wanted.roomPx} image=$image truncated=${shown.truncated}"
    }
    s"$shown ${SkiaTextRaster.faceInUse(wanted.style)}"

  private def wanted: Wanted =
    val scale   = deviceScale
    val current = font()
    Wanted(
      textRef.get(),
      SkiaTextRaster.Style(current.family, (current.sizePt * scale).toFloat, palette().titleForeground.getRGB),
      Option.when(getWidth > 0)((getWidth * scale).toInt),
      scale
    )

  /** A render already running for what is wanted now is not started again; one that finishes after the title moved on
    * is dropped, and the render for the title as it now stands is started if none is running.
    */
  private def refresh(): Unit =
    val want = wanted
    if !shownRef.get().exists(_.satisfies(want)) && !pendingRef.get().contains(want) then
      pendingRef.set(Some(want))
      renderAhead { () =>
        val rendered = SkiaTextRaster.render(want.text, want.style, want.roomPx)
        val shown =
          Shown(want, rendered.map(line => SwingWindow.awtImage(line.image)), rendered.exists(_.truncated))
        onEventThread { () =>
          pendingRef.updateAndGet(pending => if pending.contains(want) then None else pending): Unit
          if shown.satisfies(wanted) then
            shownRef.set(Some(shown))
            repaint()
          else refresh()
        }
      }

  private def deviceScale: Double =
    Option(getGraphicsConfiguration)
      .orElse(
        Option.unless(GraphicsEnvironment.isHeadless)(
          GraphicsEnvironment.getLocalGraphicsEnvironment.getDefaultScreenDevice.getDefaultConfiguration
        )
      )
      .map(_.getDefaultTransform.getScaleX)
      .getOrElse(1.0)

private[terminal] object SkiaChromeTitle:

  val OffEventThread: Runnable => Unit = run =>
    val _ = CompletableFuture.runAsync(run)

  /** The family as AWT names it, logical names included, and the size in logical pixels. */
  final case class TitleFont(family: String, sizePt: Float)

  /** `roomPx` is the title's width in device pixels, when it has been laid out. */
  final case class Wanted(text: String, style: SkiaTextRaster.Style, roomPx: Option[Int], scale: Double)

  final case class Shown(wanted: Wanted, image: Option[BufferedImage], truncated: Boolean):

    /** A whole line that still fits needs no new render when only the room changed. */
    def satisfies(other: Wanted): Boolean =
      wanted.text == other.text && wanted.style == other.style && wanted.scale == other.scale &&
        (wanted.roomPx == other.roomPx ||
          (!truncated && image.forall(drawn => other.roomPx.forall(drawn.getWidth <= _))))
