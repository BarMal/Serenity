package com.serenity.app

import java.nio.file.Files

import cats.effect.IO
import com.serenity.ui.sdl.SdlFailureDialog
import com.serenity.ui.terminal.SwingFailureDialog

/** How a launch that failed before its window opened tells the user: through the window host it was going to use. */
enum StartupFailureDialog:
  case ConsoleOnly, Swing, Sdl

object StartupFailureDialog:

  def forLaunch(windowed: Boolean, host: WindowHostChoice): StartupFailureDialog =
    if !windowed then ConsoleOnly
    else
      host match
        case WindowHostChoice.Swing => Swing
        case WindowHostChoice.Sdl3  => Sdl

  /** `named` is as in `WindowClass.takeFrom`, for the Swing dialog's window class. */
  def show(dialog: StartupFailureDialog, named: Runnable => Thread): StartupFailure.Notice => IO[Unit] = dialog match
    case ConsoleOnly => _ => IO.unit
    case Swing       => SwingFailureDialog.show(named, _)
    case Sdl         => SdlFailureDialog.show(() => com.serenity.ui.sdl.Sdl.load(sys.props.toMap, Files.exists(_)))
