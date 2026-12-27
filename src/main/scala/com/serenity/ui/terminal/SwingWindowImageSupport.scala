package com.serenity.ui.terminal

import java.awt.*
import java.awt.event.{ContainerAdapter, ContainerEvent}
import java.awt.image.{BufferedImage, DataBufferInt, Raster, SinglePixelPackedSampleModel}
import java.util.concurrent.atomic.AtomicReference
import javax.swing.JComponent

import com.serenity.ui.layout.PixelRect
import com.serenity.ui.renderer.{FrameImage, ThumbPaint}
import com.serenity.ui.skia.SkiaCaretTiles

/** Frame-buffer pooling and cursor-overlay repaint math for [[SwingWindow]]. Mixed into that class's companion object
  * so callers keep seeing `SwingWindow.ReusableImagePool` etc.; split into its own file to keep `SwingWindow.scala`
  * within the architecture ratchet's line target.
  */
private[terminal] trait SwingWindowImageSupport:

  type CaretPaint = com.serenity.ui.renderer.CaretPaint
  val CaretPaint = com.serenity.ui.renderer.CaretPaint

  /** A two-image frame pool: the render thread draws into the spare while the EDT presents the published image.
    *
    * The EDT leases the published image for the length of a paint. A paint that started before the next publish can
    * still be reading that image once it has become the spare, so the spare is never handed back while leased. Rather
    * than allocate a third full-window image (about 50MB at 2x) for that rare overlap, `acquire` waits a short while
    * for the paint to finish; only a paint stuck past [[MaxLeaseWaitNanos]] makes it allocate, so a hung event thread
    * can never stall rendering.
    */
  final private[serenity] class ReusableImagePool(maxLeaseWaitNanos: Long = MaxLeaseWaitNanos):

    final private case class Slots(
        published: Option[FrameImage],
        spare: Option[FrameImage],
        leased: Option[FrameImage]
    ):
      def spareIsLeased: Boolean = spare.exists(image => leased.exists(_ eq image))

    private val slots     = new AtomicReference(Slots(None, None, None))
    private val leaseLock = new Object

    @annotation.tailrec
    private def awaitSpareRelease(deadlineNanos: Long): Unit =
      val remainingNanos = deadlineNanos - System.nanoTime()
      if slots.get().spareIsLeased && remainingNanos > 0 then
        val interrupted =
          leaseLock.synchronized {
            if slots.get().spareIsLeased then
              try
                leaseLock.wait(remainingNanos / 1_000_000L, (remainingNanos % 1_000_000L).toInt)
                false
              catch
                case _: InterruptedException =>
                  Thread.currentThread().interrupt()
                  true
            else false
          }
        if !interrupted then awaitSpareRelease(deadlineNanos)

    def acquire(width: Int, height: Int, opaque: Boolean): FrameImage =
      awaitSpareRelease(System.nanoTime() + maxLeaseWaitNanos)
      val before = slots.getAndUpdate(current => if current.spareIsLeased then current else current.copy(spare = None))
      before.spare
        .filterNot(_ => before.spareIsLeased)
        .filter(image => image.widthPx == width && image.heightPx == height && image.opaque == opaque)
        .getOrElse(FrameImage(width, height, opaque))

    def publish(image: FrameImage): Unit =
      val _ = slots.getAndUpdate { current =>
        current.published match
          case Some(previous) if !(previous eq image) => current.copy(published = Some(image), spare = Some(previous))
          case _                                      => current.copy(published = Some(image))
      }

    def leasePublished(): Option[FrameImage] =
      slots.updateAndGet(current => current.copy(leased = current.published)).leased

    def releaseLease(): Unit =
      val _ = slots.updateAndGet(_.copy(leased = None))
      leaseLock.synchronized(leaseLock.notifyAll())

  /** A paint takes a few milliseconds; this is generous for one and short enough that a stuck one costs a single frame.
    * A pool takes its own wait so a test can make it long enough to be immune to scheduling pauses.
    */
  private val MaxLeaseWaitNanos = 50_000_000L

  /** What the canvas still has to repaint for the frames published since it last painted. */
  private[serenity] enum CanvasRepaint:
    case Whole
    case Rects(rects: scala.List[PixelRect])

  /** The renderer's logical pixels map one-to-one onto canvas component pixels: the canvas scales the frame image back
    * to its own logical size when it paints, so a region measured against the frame is already in component
    * coordinates.
    */
  private[terminal] def awtRect(rect: PixelRect): Rectangle =
    new Rectangle(rect.xPx, rect.yPx, rect.widthPx, rect.heightPx)

  /** The repaint for a base frame plus the carets drawn over it.
    *
    * An unbounded base frame (`None`) is always [[CanvasRepaint.Whole]], since a structural change may have moved
    * pixels the caret rects alone wouldn't cover. Otherwise it is the base frame's own rects plus every caret rect from
    * both the previous and current frame -- a caret that stopped being drawn still needs its last position repainted --
    * each kept apart unless it touches another, so a caret far from the rest of the change is not joined to it by one
    * rect spanning the space between. Zero-sized rects (the `(0, 0, 0, 0)` "no cursor" sentinel among them) are
    * dropped.
    */
  private[serenity] def cursorRepaint(
    baseDirtyRects: Option[scala.List[PixelRect]],
    previousCursorRects: scala.List[PixelRect],
    currentCursorRects: scala.List[PixelRect]
  ): CanvasRepaint =
    baseDirtyRects.fold(CanvasRepaint.Whole) { base =>
      CanvasRepaint.Rects(coalesced(base ::: previousCursorRects ::: currentCursorRects))
    }

  /** A repaint still pending when another frame is published covers both frames' changes. */
  private[serenity] def mergedRepaint(pending: CanvasRepaint, next: CanvasRepaint): CanvasRepaint =
    (pending, next) match
      case (CanvasRepaint.Rects(earlier), CanvasRepaint.Rects(later)) =>
        CanvasRepaint.Rects(coalesced(earlier ::: later))
      case _ => CanvasRepaint.Whole

  private def coalesced(rects: scala.List[PixelRect]): scala.List[PixelRect] =
    PixelRect.coalesced(rects, PixelRect.RepaintRectLimit)

  /** `frame` as AWT blits it. It shares the frame's pixels, so making one for each paint costs no copy. */
  private[serenity] def awtImage(frame: FrameImage): BufferedImage =
    val format = if frame.opaque then OpaqueFormat else TranslucentFormat
    val layout = format.getSampleModel match
      case packed: SinglePixelPackedSampleModel => packed.getBitMasks
      case other => sys.error(s"${other.getClass.getName} does not pack a pixel in an int")
    val raster = Raster.createPackedRaster(
      new DataBufferInt(frame.argb, frame.argb.length),
      frame.widthPx,
      frame.heightPx,
      frame.widthPx,
      layout,
      null
    )
    new BufferedImage(format.getColorModel, raster, format.isAlphaPremultiplied, null)

  private def awtCopy(frame: FrameImage): BufferedImage =
    val copy =
      new BufferedImage(
        frame.widthPx,
        frame.heightPx,
        if frame.opaque then OpaqueFormat.getType else TranslucentFormat.getType
      )
    copy.getRaster.setDataElements(0, 0, frame.widthPx, frame.heightPx, frame.argb)
    copy

  // The colour models AWT gives these types, so an image made with one is recognised as that type and blitted as one.
  private val OpaqueFormat      = new BufferedImage(1, 1, BufferedImage.TYPE_INT_RGB)
  private val TranslucentFormat = new BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB_PRE)

  /** The image pixels `clip` covers when `image` is stretched over a `panelWidth` x `panelHeight` panel, rounded
    * outwards and clamped to the image -- a HiDPI image is larger than the logical panel it fills.
    */
  private[serenity] def imageSourceRegion(
    clip: Rectangle,
    panelWidth: Int,
    panelHeight: Int,
    imageWidth: Int,
    imageHeight: Int
  ): Option[Rectangle] =
    Option
      .when(panelWidth > 0 && panelHeight > 0 && imageWidth > 0 && imageHeight > 0) {
        val scaleX = imageWidth.toDouble / panelWidth
        val scaleY = imageHeight.toDouble / panelHeight
        val x0     = math.floor(clip.x * scaleX).toInt.max(0).min(imageWidth)
        val y0     = math.floor(clip.y * scaleY).toInt.max(0).min(imageHeight)
        val x1     = math.ceil((clip.x.toDouble + clip.width) * scaleX).toInt.max(0).min(imageWidth)
        val y1     = math.ceil((clip.y.toDouble + clip.height) * scaleY).toInt.max(0).min(imageHeight)
        Option.when(x1 > x0 && y1 > y0)(new Rectangle(x0, y0, x1 - x0, y1 - y0))
      }
      .flatten

  /** Stops `RepaintManager` copying each already-buffered frame through a back buffer of its own.
    *
    * `JComponent.paintImmediately` walks from the painted component up to its window and paints through the buffer of
    * any double-buffered ancestor it passes, so unbuffering only `canvas` is not enough: the root pane, layered pane
    * and content pane are buffered by default and would still be the buffer. Components that are not ancestors keep
    * their own buffering.
    *
    * The canvas's own children are unbuffered too, now and as they are added. A child is only spared a buffer of its
    * own when an ancestor is the one being buffered (`JComponent.paintToOffscreen` sets `ANCESTOR_USING_BUFFER`); with
    * the canvas unbuffered, a double-buffered child painted during a `RepaintManager` pass is drawn into the shared
    * opaque back buffer and that buffer, which nothing initialised for it, is copied over the frame. A non-opaque child
    * that paints nothing, as every accessibility proxy does, thereby blanks its whole rectangle.
    */
  private[serenity] def presentDirectly(canvas: JComponent): Unit =
    canvas.setOpaque(true)
    LazyList
      .unfold[Component, Option[Component]](Some(canvas))(_.map(component => (component, Option(component.getParent))))
      .collect { case swingComponent: JComponent => swingComponent }
      .foreach(_.setDoubleBuffered(false))
    canvas.getComponents.foreach(unbufferTree)
    canvas.addContainerListener(
      new ContainerAdapter:
        override def componentAdded(event: ContainerEvent): Unit = unbufferTree(event.getChild)
    )

  private def unbufferTree(component: Component): Unit =
    component match
      case swingComponent: JComponent => swingComponent.setDoubleBuffered(false)
      case _                          => ()
    component match
      case container: Container => container.getComponents.foreach(unbufferTree)
      case _                    => ()

  /** An opaque frame is stretched over the whole panel and overwrites every pixel of the clip, so filling black first
    * is a second full-clip write; only a missing or alpha-carrying frame leaves pixels to define.
    */
  private[serenity] def needsBackgroundFill(base: Option[FrameImage]): Boolean =
    !base.exists(image => image.widthPx > 0 && image.heightPx > 0 && image.opaque)

  /** A caret's drawing depends only on how it looks, so every window shows its carets from the one set of drawings. */
  private val presentedCaretTiles  = SkiaCaretTiles()
  private val presentedCaretImages = new AtomicReference(Map.empty[FrameImage, BufferedImage])

  /** AWT's own copy of a caret's drawing. AWT can keep an image it owns on the display's side between paints, as it
    * never can one that shares its pixels: worth a copy for a caret, which is small and shown again at every blink.
    */
  private def caretImage(tile: FrameImage): BufferedImage =
    presentedCaretImages
      .get()
      .getOrElse(
        tile, {
          val image = awtCopy(tile)
          val _ = presentedCaretImages
            .updateAndGet(kept => (if kept.size >= SkiaCaretTiles.Kept then Map.empty else kept).updated(tile, image))
          image
        }
      )

  /** Present a frame into `g`, touching only its clip: AWT bounds a software image upload by the destination rectangle,
    * not the clip, so drawing the whole image for a caret-sized repaint copies the whole window. Skia draws the carets,
    * as on the GPU layer; this only lays its drawings over the frame.
    */
  private[serenity] def paintPresentedFrame(
    g: Graphics2D,
    base: Option[FrameImage],
    thumbs: scala.List[ThumbPaint],
    carets: scala.List[CaretPaint],
    panelWidth: Int,
    panelHeight: Int,
    tiles: SkiaCaretTiles = presentedCaretTiles
  ): Unit =
    val clip = Option(g.getClipBounds).getOrElse(new Rectangle(0, 0, panelWidth, panelHeight))
    if needsBackgroundFill(base) then
      val background = g.create().asInstanceOf[Graphics2D]
      try SwingWindow.paintCanvasBackground(background, panelWidth, panelHeight)
      finally background.dispose()
    val shown       = carets.filter(caret => awtRect(caret.rect).intersects(clip))
    val shownThumbs = base.fold(Nil)(_ => thumbs.filter(thumb => awtRect(thumb.rect).intersects(clip)))
    if base.isDefined || shown.nonEmpty then
      val device = g.create().asInstanceOf[Graphics2D]
      try
        base.foreach(image =>
          device.scale(panelWidth.toDouble / image.widthPx, panelHeight.toDouble / image.heightPx)
          drawImageRegion(device, awtImage(image), clip, panelWidth, panelHeight)
        )
        val (scaleX, scaleY) =
          base.fold((1.0, 1.0))(image => (image.widthPx.toDouble / panelWidth, image.heightPx.toDouble / panelHeight))
        shownThumbs.foreach { thumb =>
          val area = thumb.deviceRect(scaleX, scaleY)
          device.setColor(new Color(thumb.color.argb, true))
          device.fillRect(area.left, area.top, area.width, area.height)
        }
        shown.foreach { caret =>
          val tile = tiles.tileFor(caret, scaleX, scaleY)
          val _    = device.drawImage(caretImage(tile.image), tile.leftPx, tile.topPx, null)
        }
      finally device.dispose()

  /** `device` is scaled to the image's pixels, which keeps the image-to-panel mapping exact even when the scale is
    * fractional; the carets are laid in the same space.
    */
  private def drawImageRegion(
    device: Graphics2D,
    image: BufferedImage,
    clip: Rectangle,
    panelWidth: Int,
    panelHeight: Int
  ): Unit =
    imageSourceRegion(clip, panelWidth, panelHeight, image.getWidth, image.getHeight).foreach { source =>
      val right  = source.x + source.width
      val bottom = source.y + source.height
      val _      = device.drawImage(image, source.x, source.y, right, bottom, source.x, source.y, right, bottom, null)
    }
