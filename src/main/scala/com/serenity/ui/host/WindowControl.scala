package com.serenity.ui.host

import scala.annotation.unused

import cats.effect.IO
import com.serenity.config.PreferredWindowSize
import com.serenity.input.FileDropHandler
import com.serenity.state.models.{FullScreenRequest, PointerShape}
import com.serenity.ui.accessibility.AccessibilitySnapshot
import com.serenity.ui.layout.{CellMetrics, ViewportSize}
import com.serenity.ui.theme.Theme
import org.typelevel.log4cats.Logger

/** What the application asks of a window as a window: its lifecycle, its size, the platform's view of the display and
  * the cursor. Nothing here is specific to one window system.
  */
trait WindowControl:

  /** Completes once the user has asked to close the window. */
  def awaitClose: IO[Unit]

  /** Hands each later request to close the window to `cb` instead of ending the run through [[awaitClose]]: the quit it
    * asks for may be cancelled, after which the window must be closable again. A window without this keeps
    * `awaitClose`.
    */
  def setOnCloseRequested(cb: () => Unit): Unit = ()

  /** Shows `title` as the window's title, in the title bar the window draws or the one the system draws. A window with
    * no title of its own keeps the one it was opened with.
    */
  def setTitle(title: String): Unit = ()

  def setOnResize(cb: () => Unit): Unit

  /** Registers a callback fired with `true` when the window gains keyboard focus and `false` when it loses it. */
  def setOnFocusChange(cb: Boolean => Unit): Unit

  /** The size the window was last resized to, once, until it changes again. */
  def doResizeIfNecessary(): Option[ViewportSize]

  /** Takes the window off the screen without waiting for it to be released; calling it again does nothing. */
  def hide(): Unit

  /** Raises the window for a later launch that handed its files over to this one. */
  def bringToFront(): Unit

  /** Puts the window into, or takes it out of, borderless full screen on the display it is on, returning to its
    * windowed place on the way out. Desktop full screen in SDL's terms: the display mode is never changed. A window
    * without full screen ignores it.
    */
  def requestFullScreen(@unused request: FullScreenRequest): Unit = ()

  /** Whether the window fills its display in full screen now, however it got there. */
  def isFullScreen: Boolean = false

  def currentPreferredWindowSize: PreferredWindowSize
  def resizeToPreferred(size: PreferredWindowSize): Unit

  /** Where the window is and how large when not maximized, and whether it is maximized, for it to reopen that way
    * (#3231). None from a window that cannot tell, or has not been shown yet.
    */
  def currentPlacement: Option[WindowPlacement] = None

  def updateMetrics(codeMetrics: CellMetrics, uiMetrics: CellMetrics): Unit
  def updateChromeTheme(theme: Theme): Unit
  def updatePointerShape(shape: PointerShape): Unit
  def updateAccessibility(snapshot: AccessibilitySnapshot): Unit

  /** Ends the input method's composition from the platform's side. */
  def endInputMethodComposition(): Unit

  /** Logs what the first frames did on screen; a window that keeps no such record logs nothing. */
  def reportFirstPaints(@unused logger: Logger[IO]): IO[Unit] = IO.unit

  /** Makes the window take file drops; a window that cannot be dropped on ignores the handler. */
  def installFileDrop(@unused handler: FileDropHandler): Unit = ()
