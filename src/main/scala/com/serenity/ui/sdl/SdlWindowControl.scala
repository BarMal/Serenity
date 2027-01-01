package com.serenity.ui.sdl

import java.nio.file.Path
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.input.FileDropHandler
import com.serenity.state.models.{FullScreenRequest, PointerShape}
import com.serenity.ui.accessibility.AccessibilitySnapshot
import com.serenity.ui.display.DisplayScale.DeviceScale
import com.serenity.ui.host.WindowControl
import com.serenity.ui.layout.{CellMetrics, PixelRect, ViewportSize}
import com.serenity.ui.renderer.{DevicePixels, ScreenIdentity, SurfaceGeometry, SurfaceSizing, SurfaceView}
import com.serenity.ui.theme.Theme
import org.typelevel.log4cats.Logger

/** The SDL window as the application controls it. What it asks of SDL is queued for the SDL thread by `commands`; what
  * SDL reports reaches it through [[follow]], in the order it happened.
  *
  * The window system draws the title bar, so there is no chrome to theme, and SDL has no accessibility tree to publish
  * a snapshot to.
  */
final class SdlWindowControl private[sdl] (
    commands: SdlWindowCommands,
    initialMetrics: CellMetrics,
    initialExtent: SdlWindowControl.Extent,
    drawnWith: String,
    unitsAt: Double => WindowUnits,
    publishRegions: ChromeRegions => Unit = _ => (),
    doubleClick: SdlDoubleClick = SdlDoubleClick.SdlDefault,
    clockNanos: () => Long = () => System.nanoTime()
) extends WindowControl:
  import SdlWindowControl.*

  private val closed           = Deferred.unsafe[IO, Unit]
  private val shown            = new AtomicReference(Shown(initialMetrics, initialExtent))
  private val identity         = ScreenIdentity(new Object)
  private val pendingResize    = new AtomicReference[Option[ViewportSize]](None)
  private val lastTitle        = new AtomicReference[Option[String]](None)
  private val lastCursor       = new AtomicReference[Option[SdlLayouts.SystemCursor]](None)
  private val lastTextInput    = new AtomicReference[Option[SdlRect]](None)
  private val paintedCaret     = new AtomicReference[Option[Int]](None)
  private val onCloseRequested = new AtomicReference[Option[() => Unit]](None)
  private val onResize         = new AtomicReference[Option[() => Unit]](None)
  private val onFocusChange    = new AtomicReference[Option[Boolean => Unit]](None)
  private val focusObservers   = new AtomicReference(Vector.empty[Boolean => Unit])
  private val boundsObservers  = new AtomicReference(Vector.empty[WindowBounds => Unit])
  private val maximizeWatchers = new AtomicReference(Vector.empty[() => Unit])
  private val chrome           = new AtomicReference(ChromeRegions.None)
  private val seats            = new AtomicReference(Option.empty[SdlWaylandSeats])
  // A left press on the title bar a window moves itself from, until it moves the window or is released.
  private val titlePress = new AtomicReference(Option.empty[(Float, Float)])
  // Where the pointer last was, and the last move SDL started from the title bar, for a double click on X11.
  private val pointerAt     = new AtomicReference((0f, 0f))
  private val lastSdlMove   = new AtomicReference(Option.empty[(Long, Float, Float)])
  private val onFileDrop    = new AtomicReference[Option[FileDropHandler]](None)
  private val onDesktopOpen = new AtomicReference[Option[List[Path] => Unit]](None)
  private val dropping      = new AtomicReference(Map.empty[Int, List[Path]])
  // What SDL last said: the compositor can leave full screen without being asked, and a request can be refused.
  private val fullScreen = new AtomicBoolean(false)
  // Likewise what SDL last said; a minimised window keeps the state it will be restored to.
  private val maximized = new AtomicBoolean(false)
  // What SDL answered to the icon, for the first-paint line: the panel shows the desktop file's icon where it refused.
  private val iconShown = new AtomicReference[Option[String]](None)

  /** The window's surface as it is now: a value, so what is read of it does not change with the window. */
  def surface: SurfaceView = shown.get.surface(identity)

  def windowUnits: WindowUnits = shown.get.extent.units

  override def reportFirstPaints(logger: Logger[IO]): IO[Unit] =
    IO(shown.get.extent).flatMap(now =>
      logger.info(
        s"[WINDOW] host=sdl3 window=${now.pixelWidth}x${now.pixelHeight}px scale=${now.deviceScale} $drawnWith" +
          iconShown.get.fold("")(shown => s" icon=$shown")
      )
    )

  def awaitClose: IO[Unit] = closed.get

  override def setOnCloseRequested(cb: () => Unit): Unit = onCloseRequested.set(Some(cb))
  def setOnResize(cb: () => Unit): Unit                  = onResize.set(Some(cb))
  def setOnFocusChange(cb: Boolean => Unit): Unit        = onFocusChange.set(Some(cb))

  /** Told of each focus change after the application is, beside it: an observer that throws does not stop the rest. */
  def observeFocus(observer: Boolean => Unit): Unit =
    val _ = focusObservers.updateAndGet(_ :+ observer)

  /** Told where the window is at once, then again each time it may have moved or changed size, on the SDL thread. */
  def observeBounds(observer: WindowBounds => Unit): Unit =
    val _ = boundsObservers.updateAndGet(_ :+ observer)
    commands.readBounds(observer)

  override def installFileDrop(handler: FileDropHandler): Unit = onFileDrop.set(Some(handler))

  /** Where the files go that the desktop asks the application to open, which SDL reports as a drop on no window. */
  def installDesktopOpens(handler: List[Path] => Unit): Unit = onDesktopOpen.set(Some(handler))

  override def setTitle(title: String): Unit =
    if !lastTitle.getAndSet(Some(title)).contains(title) then commands.setTitle(title)

  def doResizeIfNecessary(): Option[ViewportSize] = pendingResize.getAndSet(None)

  def hide(): Unit = commands.hide()

  def setIcon(icon: SdlIcon): Unit =
    commands.setIcon(
      icon,
      answer => iconShown.set(Some(answer.fold(error => s"refused (${error.describe})", _ => "shown")))
    )

  def bringToFront(): Unit              = commands.raise()
  def endInputMethodComposition(): Unit = commands.endComposition()

  /** Tells the input method where the caret is, in logical pixels, so that its candidates open beside it. */
  def textInputAt(caret: PixelRect): Unit =
    val area = windowUnits.toWindow(caret)
    if !lastTextInput.getAndSet(Some(area)).contains(area) then commands.setTextInputArea(area)

  /** The line of the caret the window last showed, for the renderer trial to tell a page-down that moved nothing from a
    * slow one (#3044); `None` before a frame or while the keyboard is outside the document.
    */
  def paintedCaretLine: Option[Int] = paintedCaret.get

  def caretPainted(line: Option[Int]): Unit = paintedCaret.set(line)

  def currentPreferredWindowSize: PreferredWindowSize =
    val now = shown.get.extent
    PreferredWindowSize(now.logicalWidth, now.logicalHeight).normalized

  def resizeToPreferred(size: PreferredWindowSize): Unit =
    val wanted = size.normalized
    commands.setSize(windowUnits.toWindow(wanted.width), windowUnits.toWindow(wanted.height))

  def updateMetrics(codeMetrics: CellMetrics, uiMetrics: CellMetrics): Unit =
    publishResize(shown.updateAndGet(_.copy(metrics = codeMetrics)))

  def updateChromeTheme(theme: Theme): Unit                      = ()
  def updateAccessibility(snapshot: AccessibilitySnapshot): Unit = ()

  override def isFullScreen: Boolean = fullScreen.get()

  def isMaximized: Boolean = maximized.get()

  /** Told each time the window is maximized or restored, on the SDL thread; an observer that throws does not stop the
    * rest.
    */
  def observeMaximized(observer: () => Unit): Unit =
    val _ = maximizeWatchers.updateAndGet(_ :+ observer)

  /** Where the window moves and resizes from, for SDL's hit-test; only a borderless window asks. */
  def publishChrome(regions: ChromeRegions): Unit =
    chrome.set(regions)
    publishRegions(regions)

  /** The seats a borderless window on Wayland moves itself with, after a press SDL has passed on. */
  private[sdl] def moveWith(moving: SdlWaylandSeats): Unit = seats.set(Some(moving))

  /** Whether the window can start a move itself, which SDL cannot once it has passed a press on. */
  def movesItself: Boolean = seats.get.exists(_.canMove)

  def beginMove(): Unit = seats.get.foreach(commands.beginMove)

  override def minimizeWindow(): Unit = commands.minimize()

  // As SDL last said: a request it has not answered yet is asked again rather than undone.
  override def toggleMaximizedWindow(): Unit = if isMaximized then commands.restore() else commands.maximize()

  override def requestFullScreen(request: FullScreenRequest): Unit =
    val now = fullScreen.get()
    if request.wantsFullScreen(now) != now then commands.setFullScreen(!now)

  def updatePointerShape(shape: PointerShape): Unit =
    val cursor = cursorFor(shape)
    if !lastCursor.getAndSet(Some(cursor)).contains(cursor) then commands.setCursor(cursor)

  /** Takes one event, in the order they happened; `scale` is the display's, when the event says it changed. */
  private[sdl] def follow(event: SdlEvent, scale: Double): IO[Unit] = event match
    case SdlEvent.Quit                                                                => closeRequested
    case SdlEvent.Window(SdlEvent.WindowKind.CloseRequested, _, _)                    => closeRequested
    case SdlEvent.Window(SdlEvent.WindowKind.Shown | SdlEvent.WindowKind.Moved, _, _) => IO(mayHaveMoved())
    case SdlEvent.Window(SdlEvent.WindowKind.Resized, width, height) =>
      IO(changed(_.copy(width = width, height = height))) *> IO(mayHaveMoved())
    case SdlEvent.Window(SdlEvent.WindowKind.PixelSizeChanged, width, height) =>
      IO(changed(_.copy(pixelWidth = width, pixelHeight = height)))
    case SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, _, _) =>
      IO(rescaled(unitsAt(scale))) *> IO(mayHaveMoved())
    case SdlEvent.Window(SdlEvent.WindowKind.FocusGained, _, _)      => focusChanged(true)
    case SdlEvent.Window(SdlEvent.WindowKind.FocusLost, _, _)        => focusChanged(false)
    case SdlEvent.Window(SdlEvent.WindowKind.EnterFullScreen, _, _)  => IO(fullScreen.set(true)) *> IO(mayHaveMoved())
    case SdlEvent.Window(SdlEvent.WindowKind.LeaveFullScreen, _, _)  => IO(fullScreen.set(false)) *> IO(mayHaveMoved())
    case SdlEvent.Window(SdlEvent.WindowKind.Maximized, _, _)        => maximizedNow(true)
    case SdlEvent.Window(SdlEvent.WindowKind.Restored, _, _)         => maximizedNow(false)
    case SdlEvent.MouseButton(true, SdlLayouts.ButtonRight, _, x, y) => IO(systemMenuAt(x, y))
    case SdlEvent.MouseButton(down, SdlLayouts.ButtonLeft, clicks, x, y) if hasChrome =>
      IO(if down then titlePressed(clicks, x, y) else titlePress.set(None))
    case SdlEvent.MouseMotion(x, y, _, _) if hasChrome      => IO(pointerMoved(x, y))
    case SdlEvent.Window(SdlEvent.WindowKind.HitTest, _, _) => IO(movedBySdl())
    case SdlEvent.DropBegin(window)                         => IO(dropBegan(window))
    case SdlEvent.DropFile(window, path)                    => IO(dropped(window, path))
    case SdlEvent.DropComplete(window)                      => IO(dropCompleted(window))
    case _                                                  => IO.unit

  // The press reaches the application as well, which opens nothing of its own on that row.
  private def systemMenuAt(x: Float, y: Float): Unit =
    val (atX, atY) = (math.floor(x).toInt, math.floor(y).toInt)
    if chrome.get.movesAt(atX, atY) then commands.showSystemMenu(atX, atY)

  private def hasChrome: Boolean = chrome.get ne ChromeRegions.None

  private def movesItselfAt(x: Float, y: Float): Boolean =
    val now = chrome.get
    now.moves == ChromeRegions.MoveBy.Application && now.movesAt(math.floor(x).toInt, math.floor(y).toInt)

  // SDL counts the clicks of a press it passes on, with its own double-click time and radius.
  private def titlePressed(clicks: Int, x: Float, y: Float): Unit =
    val onTitle = movesItselfAt(x, y)
    titlePress.set(Option.when(onTitle && clicks % 2 == 1)((x, y)))
    if onTitle && clicks % 2 == 0 then toggleMaximizedWindow()

  private def pointerMoved(x: Float, y: Float): Unit =
    pointerAt.set((x, y))
    titlePress.get.foreach { (fromX, fromY) =>
      val threshold = windowUnits.toWindow(DragThresholdLogicalPx)
      if math.abs(x - fromX) >= threshold || math.abs(y - fromY) >= threshold then
        titlePress.set(None)
        beginMove()
    }

  // X11 keeps the press it moves the window for, and says only that it did, where the pointer last was.
  private def movedBySdl(): Unit =
    val (x, y) = pointerAt.get
    if chrome.get.movesAt(math.floor(x).toInt, math.floor(y).toInt) then
      val now    = clockNanos()
      val paired = lastSdlMove.get.exists((at, lastX, lastY) => doubleClick.pairs(now - at, x - lastX, y - lastY))
      lastSdlMove.set(Option.unless(paired)((now, x, y)))
      if paired then toggleMaximizedWindow()

  private def dropBegan(window: Int): Unit =
    val _ = dropping.updateAndGet(_ - window)
    if window != SdlEvent.NoWindow then
      onFileDrop.get.foreach(_.began("A drag came over the window; SDL does not say what it offers"))

  private def dropped(window: Int, path: String): Unit =
    val _ = dropping.updateAndGet(gathered =>
      gathered.updated(window, gathered.getOrElse(window, Nil) ++ Either.catchNonFatal(Path.of(path)).toOption)
    )

  private def dropCompleted(window: Int): Unit =
    val paths = dropping.getAndUpdate(_ - window).getOrElse(window, Nil)
    if window == SdlEvent.NoWindow then onDesktopOpen.get.filter(_ => paths.nonEmpty).foreach(_.apply(paths))
    else onFileDrop.get.foreach(_.completed(paths))

  private def closeRequested: IO[Unit] =
    IO(onCloseRequested.get).flatMap(_.fold(closed.complete(()).void)(ask => IO(ask())))

  private def focusChanged(focused: Boolean): IO[Unit] =
    (onFocusChange.get.toVector ++ focusObservers.get).traverse_(told => IO(told(focused)).handleErrorWith(reported))

  private def maximizedNow(now: Boolean): IO[Unit] =
    IO(maximized.getAndSet(now) != now).flatMap(changed =>
      maximizeWatchers.get.traverse_(told => IO(told()).handleErrorWith(reported)).whenA(changed)
    )

  private def reported(failure: Throwable): IO[Unit] = IO.executionContext.map(_.reportFailure(failure))

  private def mayHaveMoved(): Unit =
    if boundsObservers.get.nonEmpty then commands.readBounds(bounds => boundsObservers.get.foreach(_.apply(bounds)))

  /** Every change is reported, even one that leaves as many cells: the frame has to cover the window's own pixels. */
  private def changed(change: Extent => Extent): Unit =
    val before = shown.getAndUpdate(now => now.copy(extent = change(now.extent)))
    val now    = shown.get
    if now.extent != before.extent then publishResize(now)

  private def rescaled(units: WindowUnits): Unit =
    val before = shown.getAndUpdate(now => now.copy(extent = now.extent.copy(units = units)))
    if before.extent.units != units then
      commands.setMinimumSize(units.toWindow(Smallest.width), units.toWindow(Smallest.height))
    publishResize(shown.get)

  private def publishResize(now: Shown): Unit =
    pendingResize.set(Some(now.viewportSize))
    onResize.get.foreach(_.apply())

object SdlWindowControl:

  /** How far, in logical pixels, a press on a title bar the window moves itself from goes before it moves the window.
    */
  val DragThresholdLogicalPx = 4

  /** Gives a borderless window on Wayland seats of its own to move itself with while it is open. One that cannot have
    * them still moves from SDL's hit-test; `report` says why.
    */
  def movingItself(window: SdlGlWindow, control: SdlWindowControl, report: String => Unit): Resource[IO, Unit] =
    if !window.borderless then Resource.unit
    else
      SdlWaylandSeats
        .of(window)
        .evalMap {
          case Right(seats) => IO(seats.foreach(control.moveWith))
          case Left(error)  => IO(report(s"The title bar cannot move the window itself: ${error.describe}"))
        }

  /** The window's size in SDL's units and in the pixels of its framebuffer. */
  final private[sdl] case class Extent(
      width: Int,
      height: Int,
      pixelWidth: Int,
      pixelHeight: Int,
      units: WindowUnits = WindowUnits.Logical
  ):
    def logicalWidth: Int  = units.toLogical(width)
    def logicalHeight: Int = units.toLogical(height)

    /** Where the window is sized in pixels, the scale its desktop states: kept as it is, since bending a whole scale to
      * fit an odd size would blur text and stop rows from being scrolled by copying them. Elsewhere the one its
      * framebuffer was given.
      */
    def deviceScale: Double = if units == WindowUnits.Logical then framebufferScale else units.perLogical

    /** The framebuffer's pixels for each logical one, chosen so a frame drawn at it is as large as the framebuffer. SDL
      * rounds a size to the nearest pixel and the renderer rounds it up, so the scale the display states does not
      * always do. The height comes first where no scale fits both: GL counts rows from the bottom, so a frame of
      * another height is shown shifted.
      */
    private def framebufferScale: Double =
      val across  = pixelWidth.toDouble / width.max(1)
      val down    = pixelHeight.toDouble / height.max(1)
      val stated  = Math.round(down * ScaleSteps) / ScaleSteps
      val choices = List(stated, Math.nextDown(across.min(down)), Math.nextDown(down))
      choices
        .find(scale => rows(scale) == pixelHeight && columns(scale) == pixelWidth)
        .orElse(choices.find(rows(_) == pixelHeight))
        .getOrElse(stated)

    def geometry(identity: ScreenIdentity): SurfaceGeometry =
      SurfaceGeometry(
        logicalWidth,
        logicalHeight,
        DeviceScale(deviceScale, deviceScale),
        identity,
        Option.when(units != WindowUnits.Logical)(DevicePixels(pixelWidth, pixelHeight))
      )

    private def columns(scale: Double): Int = SurfaceSizing.deviceImageDimension(width, scale)
    private def rows(scale: Double): Int    = SurfaceSizing.deviceImageDimension(height, scale)

  /** Wayland states a fractional scale in 120ths. */
  private val ScaleSteps = 120.0

  final private case class Shown(metrics: CellMetrics, extent: Extent):

    def viewportSize: ViewportSize = metrics.viewportSize(extent.logicalWidth, extent.logicalHeight)

    def surface(identity: ScreenIdentity): SurfaceView =
      Surface(metrics, viewportSize, extent.geometry(identity))

  final private case class Surface(metrics: CellMetrics, viewportSize: ViewportSize, geometry: SurfaceGeometry)
      extends SurfaceView

  private val Smallest = PreferredWindowSize(0, 0).normalized

  /** The control for an open window. `report` is told when SDL refuses something the application asked for. */
  def of(
    window: SdlGlWindow,
    metrics: CellMetrics,
    report: SdlError => Unit
  ): IO[Either[SdlError, SdlWindowControl]] =
    window.onSdlThread { sdl =>
      val driver  = sdl.currentVideoDriver
      val unitsAt = (scale: Double) => WindowUnits.of(driver, scale)
      val units   = unitsAt(sdl.displayScale(window.handle).toDouble)
      for
        _ <- sdl.setWindowMinimumSize(
          window.handle,
          units.toWindow(Smallest.width),
          units.toWindow(Smallest.height)
        )
        size   <- sdl.windowSize(window.handle)
        pixels <- sdl.windowSizeInPixels(window.handle)
      yield
        val interval  = if window.vsync then 1 else 0
        val threading = window.threading.toString.toLowerCase
        val drawnWith =
          s"swap_interval=$interval render_thread=$threading driver=${driver.getOrElse("unknown")} renderer=${window.rendererName}"
        val extent = Extent(size._1, size._2, pixels._1, pixels._2, units)
        // A driver without hit-testing still opens the window, which then cannot be moved from its drawn title bar.
        if window.borderless then sdl.setWindowHitTest(window.handle, sdl.hitTestCallback.stub).left.foreach(report)
        val commands = new SdlWindowCommands.Queued(window, report)
        val control = new SdlWindowControl(
          commands,
          metrics,
          extent,
          drawnWith,
          unitsAt,
          sdl.hitTestCallback.publish,
          SdlDoubleClick.from(sdl.hint)
        )
        window.hub.watch(control.follow)
        control
    }

  private def cursorFor(shape: PointerShape): SdlLayouts.SystemCursor = shape match
    case PointerShape.Default          => SdlLayouts.SystemCursor.Default
    case PointerShape.Text             => SdlLayouts.SystemCursor.Text
    case PointerShape.Hand             => SdlLayouts.SystemCursor.Pointer
    case PointerShape.ResizeHorizontal => SdlLayouts.SystemCursor.EwResize
    case PointerShape.ResizeVertical   => SdlLayouts.SystemCursor.NsResize
