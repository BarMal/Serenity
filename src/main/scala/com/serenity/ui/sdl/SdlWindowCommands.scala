package com.serenity.ui.sdl

import java.util.concurrent.atomic.AtomicReference

import cats.syntax.all.*

/** What an SDL window can be asked to do from any thread, without waiting for it. */
private[sdl] trait SdlWindowCommands:
  def setTitle(title: String): Unit

  /** The size in the window's [[WindowUnits]]. A compositor that tiles its windows may not grant it. */
  def setSize(width: Int, height: Int): Unit
  def setMinimumSize(width: Int, height: Int): Unit
  def setCursor(cursor: SdlLayouts.SystemCursor): Unit
  def raise(): Unit
  def hide(): Unit
  def endComposition(): Unit

  /** Where text is being typed, in the window's [[WindowUnits]], for the input method's candidates. */
  def setTextInputArea(area: SdlRect): Unit

  /** Asks for full screen or out of it; the window system may refuse, and says what it did with an event. */
  def setFullScreen(on: Boolean): Unit

  def minimize(): Unit
  def maximize(): Unit
  def restore(): Unit

  /** The window system's own menu for the window, at a point in its units: a borderless window has no title bar of the
    * window system's to right-click.
    */
  def showSystemMenu(x: Int, y: Int): Unit

  /** Starts a move with the press `seats` keep, on the SDL thread, where their events arrive. */
  def beginMove(seats: SdlWaylandSeats): Unit

  /** Asks for `icon` and gives SDL's answer to `answered` on the SDL thread. A compositor without the icon protocol
    * refuses it, which is no failure of the window, so the answer is not reported as one.
    */
  def setIcon(icon: SdlIcon, answered: Either[SdlError, Unit] => Unit): Unit

  /** Reads where the window is and gives it to `deliver` on the SDL thread. */
  def readBounds(deliver: WindowBounds => Unit): Unit

private[sdl] object SdlWindowCommands:

  /** Queues each command for the window's SDL thread and gives `report` SDL's reason when it refuses one. */
  final class Queued(window: SdlGlWindow, report: SdlError => Unit) extends SdlWindowCommands:

    // Made on first use and kept: SDL frees them all when it quits.
    private val cursors = new AtomicReference(Map.empty[SdlLayouts.SystemCursor, SdlCursor])

    def setTitle(title: String): Unit                 = ask(_.setWindowTitle(window.handle, title))
    def setSize(width: Int, height: Int): Unit        = ask(_.setWindowSize(window.handle, width, height))
    def setMinimumSize(width: Int, height: Int): Unit = ask(_.setWindowMinimumSize(window.handle, width, height))
    def raise(): Unit                                 = ask(_.raiseWindow(window.handle))
    def hide(): Unit                                  = ask(_.hideWindow(window.handle))
    def endComposition(): Unit                        = ask(_.clearComposition(window.handle))
    def setTextInputArea(area: SdlRect): Unit         = ask(_.setTextInputArea(window.handle, area, cursorOffset = 0))
    def setFullScreen(on: Boolean): Unit              = ask(_.setWindowFullscreen(window.handle, on))
    def minimize(): Unit                              = ask(_.minimizeWindow(window.handle))
    def maximize(): Unit                              = ask(_.maximizeWindow(window.handle))
    def restore(): Unit                               = ask(_.restoreWindow(window.handle))
    def showSystemMenu(x: Int, y: Int): Unit          = ask(_.showWindowSystemMenu(window.handle, x, y))
    def beginMove(seats: SdlWaylandSeats): Unit       = ask(_ => Right(seats.beginMove()).map(_ => ()))
    def setIcon(icon: SdlIcon, answered: Either[SdlError, Unit] => Unit): Unit =
      window.post(sdl => answered(sdl.setWindowIcon(window.handle, icon)))

    // A driver that cannot say what frame it draws is taken to draw none; SDL itself reports zeros then.
    def readBounds(deliver: WindowBounds => Unit): Unit =
      ask(sdl =>
        (sdl.windowPosition(window.handle), sdl.windowSize(window.handle)).mapN { (position, size) =>
          deliver(WindowBounds.of(position, size, sdl.windowBorders(window.handle).getOrElse(WindowBorders.None)))
        }
      )

    def setCursor(cursor: SdlLayouts.SystemCursor): Unit =
      ask(sdl => cursorOn(sdl, cursor).flatMap(sdl.setCursor))

    private def cursorOn(sdl: Sdl, cursor: SdlLayouts.SystemCursor): Either[SdlError, SdlCursor] =
      cursors.get.get(cursor).map(_.asRight).getOrElse {
        sdl.createSystemCursor(cursor).map { made =>
          val _ = cursors.updateAndGet(_.updated(cursor, made))
          made
        }
      }

    private def ask(command: Sdl => Either[SdlError, Unit]): Unit =
      window.post(sdl => command(sdl).left.foreach(report))
