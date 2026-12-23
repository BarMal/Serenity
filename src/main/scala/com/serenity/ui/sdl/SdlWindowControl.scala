package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.serenity.config.PreferredWindowSize
import com.serenity.state.models.PointerShape
import com.serenity.ui.accessibility.AccessibilitySnapshot
import com.serenity.ui.host.WindowControl
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.theme.Theme

/** The SDL window as the application controls it. What it asks of SDL is queued for the SDL thread by `commands`; what
  * SDL reports reaches it through [[follow]], in the order it happened.
  *
  * The window system draws the title bar, so there is no chrome to theme, and SDL has no accessibility tree to publish
  * a snapshot to.
  */
final class SdlWindowControl private[sdl] (
    commands: SdlWindowCommands,
    logicalWidth: Int,
    logicalHeight: Int,
    scale: Double
) extends WindowControl:
  import SdlWindowControl.*

  private val closed           = Deferred.unsafe[IO, Unit]
  private val view             = new AtomicReference(View(logicalWidth, logicalHeight, scale))
  private val metrics          = new AtomicReference(CellMetrics.cellUnit)
  private val pendingResize    = new AtomicReference[Option[ViewportSize]](None)
  private val lastTitle        = new AtomicReference[Option[String]](None)
  private val lastCursor       = new AtomicReference[Option[SdlLayouts.SystemCursor]](None)
  private val onCloseRequested = new AtomicReference[Option[() => Unit]](None)
  private val onResize         = new AtomicReference[Option[() => Unit]](None)
  private val onFocusChange    = new AtomicReference[Option[Boolean => Unit]](None)

  def awaitClose: IO[Unit] = closed.get

  override def setOnCloseRequested(cb: () => Unit): Unit = onCloseRequested.set(Some(cb))
  def setOnResize(cb: () => Unit): Unit                  = onResize.set(Some(cb))
  def setOnFocusChange(cb: Boolean => Unit): Unit        = onFocusChange.set(Some(cb))

  override def setTitle(title: String): Unit =
    if !lastTitle.getAndSet(Some(title)).contains(title) then commands.setTitle(title)

  def doResizeIfNecessary(): Option[ViewportSize] = pendingResize.getAndSet(None)

  def hide(): Unit                      = commands.hide()
  def bringToFront(): Unit              = commands.raise()
  def endInputMethodComposition(): Unit = commands.endComposition()

  def currentPreferredWindowSize: PreferredWindowSize =
    val now = view.get
    PreferredWindowSize(now.width, now.height).normalized

  def resizeToPreferred(size: PreferredWindowSize): Unit =
    val wanted = size.normalized
    commands.setSize(wanted.width, wanted.height)

  def updateMetrics(codeMetrics: CellMetrics, uiMetrics: CellMetrics): Unit = metrics.set(codeMetrics)
  def updateChromeTheme(theme: Theme): Unit                                 = ()
  def updateAccessibility(snapshot: AccessibilitySnapshot): Unit            = ()

  def updatePointerShape(shape: PointerShape): Unit =
    val cursor = cursorFor(shape)
    if !lastCursor.getAndSet(Some(cursor)).contains(cursor) then commands.setCursor(cursor)

  def detectedDeviceTextScale: Double = view.get.scale.max(1.0)

  /** Takes one event and the window's state after it. */
  private[sdl] def follow(event: SdlEvent, state: GlWindowState): IO[Unit] = event match
    case SdlEvent.Quit                                                  => closeRequested
    case SdlEvent.Window(SdlEvent.WindowKind.CloseRequested, _, _)      => closeRequested
    case SdlEvent.Window(SdlEvent.WindowKind.Resized, width, height)    => IO(resized(width, height))
    case SdlEvent.Window(SdlEvent.WindowKind.DisplayScaleChanged, _, _) => IO(rescaled(state.scale))
    case SdlEvent.Window(SdlEvent.WindowKind.FocusGained, _, _)         => focusChanged(true)
    case SdlEvent.Window(SdlEvent.WindowKind.FocusLost, _, _)           => focusChanged(false)
    case _                                                              => IO.unit

  private def closeRequested: IO[Unit] =
    IO(onCloseRequested.get).flatMap(_.fold(closed.complete(()).void)(ask => IO(ask())))

  private def focusChanged(focused: Boolean): IO[Unit] = IO(onFocusChange.get.foreach(_.apply(focused)))

  private def resized(width: Int, height: Int): Unit =
    val before = view.getAndUpdate(_.copy(width = width, height = height))
    val cells  = metrics.get
    val now    = cells.viewportSize(width, height)
    if now != cells.viewportSize(before.width, before.height) then publishResize(now)

  private def rescaled(scale: Double): Unit =
    val now = view.updateAndGet(_.copy(scale = scale))
    publishResize(metrics.get.viewportSize(now.width, now.height))

  private def publishResize(viewport: ViewportSize): Unit =
    pendingResize.set(Some(viewport))
    onResize.get.foreach(_.apply())

object SdlWindowControl:

  /** The window's size in logical pixels and the scale its display asks for. */
  final private case class View(width: Int, height: Int, scale: Double)

  private val Smallest = PreferredWindowSize(0, 0).normalized

  /** The control for an open window. `report` is told when SDL refuses something the application asked for. */
  def of(window: SdlGlWindow, report: SdlError => Unit): IO[Either[SdlError, SdlWindowControl]] =
    window.onSdlThread { sdl =>
      for
        _    <- sdl.setWindowMinimumSize(window.handle, Smallest.width, Smallest.height)
        size <- sdl.windowSize(window.handle)
      yield
        val scale   = sdl.displayScale(window.handle).toDouble
        val control = new SdlWindowControl(new SdlWindowCommands.Queued(window, report), size._1, size._2, scale)
        window.hub.watch(control.follow)
        control
    }

  private def cursorFor(shape: PointerShape): SdlLayouts.SystemCursor = shape match
    case PointerShape.Default          => SdlLayouts.SystemCursor.Default
    case PointerShape.Text             => SdlLayouts.SystemCursor.Text
    case PointerShape.Hand             => SdlLayouts.SystemCursor.Pointer
    case PointerShape.ResizeHorizontal => SdlLayouts.SystemCursor.EwResize
    case PointerShape.ResizeVertical   => SdlLayouts.SystemCursor.NsResize
