package com.serenity.testkit

import java.nio.file.Path

/** Source files as the guard specs name them: relative to a root and joined with "/" on every platform, so a list read
  * from the disk compares equal to the paths the specs write down whether the separator is "/" or Windows' "\".
  */
object SourcePaths:

  def relative(root: Path, file: Path): String =
    slashed(root.relativize(file).toString, root.getFileSystem.getSeparator)

  private[testkit] def slashed(relative: String, separator: String): String =
    if separator == "/" then relative else relative.replace(separator, "/")
