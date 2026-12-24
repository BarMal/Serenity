package com.serenity.input

import java.nio.file.Path

/** What the window does with files dragged onto it, in the shape a window system delivers a drop (#2660): it begins,
  * then completes with its whole batch of paths. `onOffered` is told what each drag offers as it begins, which is what
  * shows why a drop did nothing on a window system that offers something nobody expected.
  */
final class FileDropHandler private (onDropped: List[Path] => Unit, onOffered: String => Unit):

  def began(offered: String): Unit = onOffered(offered)

  /** Whether the drop gave the editor anything to open. */
  def completed(paths: List[Path]): Boolean =
    if paths.isEmpty then false
    else
      onDropped(paths)
      true

object FileDropHandler:

  def apply(onDropped: List[Path] => Unit, onOffered: String => Unit): FileDropHandler =
    new FileDropHandler(onDropped, onOffered)
