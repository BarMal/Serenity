package com.serenity.app

import java.nio.file.Files

import cats.effect.IO
import com.serenity.ui.sdl.{Sdl, SdlError}

/** SDL's library, loaded once for the process: the graphics drivers it pulls in do not all survive being unloaded, so a
  * restart in the same process opens its window on the library already loaded.
  *
  * Loading it binds every function the binding calls, the largest part of opening an SDL window, and needs nothing that
  * start-up reads first. A launch that will open an SDL window starts the load at once, and the window waits only on
  * whatever of it is still running when the window opens.
  */
object SdlLibraryAhead:

  lazy val loaded: Either[SdlError, Sdl] = Sdl.load(sys.props.toMap, Files.exists(_))

  /** Starts `load` on a blocking thread and returns at once. A load that fails is failed again, and reported, by the
    * window that reads [[loaded]].
    */
  def start(load: => Any = loaded): IO[Unit] = IO.blocking(load).attempt.start.void
