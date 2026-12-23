package com.serenity.io

/** A [[FileDialog]] that cannot show a dialog at all, as against one the person cancelled or one that failed while
  * open: the caller then offers the in-app form, as it does where a window has no system dialog. Only the SDL window's
  * dialogs raise it, when neither the desktop portal nor zenity is there (#2380).
  */
final case class FileDialogUnavailable(reason: String) extends RuntimeException(reason)
