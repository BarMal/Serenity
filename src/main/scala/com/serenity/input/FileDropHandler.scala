package com.serenity.input

import java.nio.file.Path

/** What the window does with files dragged onto it, in the shape a window system delivers a drop (#2660): it begins,
  * then completes with its whole batch of paths. `log` is told what each drag offers as it begins and how each drop
  * ended, which is what shows why a drop did nothing.
  */
final class FileDropHandler private (onDropped: List[Path] => Unit, log: String => Unit):

  def began(offered: String): Unit = log(offered)

  /** Whether the drop gave the editor anything to open. */
  def completed(paths: List[Path]): Boolean =
    log(FileDropHandler.ending(paths))
    if paths.isEmpty then false
    else
      onDropped(paths)
      true

object FileDropHandler:

  def apply(onDropped: List[Path] => Unit, log: String => Unit): FileDropHandler =
    new FileDropHandler(onDropped, log)

  // A drag that leaves the window ends as an empty drop too, as does one whose file list came too late: SDL's Wayland
  // data device waits only a moment for it. Which of the two it was is not known here.
  private def ending(paths: List[Path]): String =
    if paths.isEmpty then "Drop ended with no files: the drag left the window, or the file manager sent no list in time"
    else s"Drop ended with ${paths.size} file${if paths.size == 1 then "" else "s"}: ${paths.mkString(", ")}"
