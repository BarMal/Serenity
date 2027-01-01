package com.serenity.testkit

import java.nio.file.Path

/** Absolute fixture paths on the platform a spec runs on: `/books/night` on Unix, `D:\books\night` on Windows. A path
  * built from `/` alone has no drive on Windows, so it is not absolute and never matches one the app made absolute.
  */
object TestPaths:

  val root: Path = Path.of("").toAbsolutePath.getRoot

  /** The separator the platform writes between a path's names, as the app does when it shows a folder. */
  val separator: String = root.getFileSystem.getSeparator

  /** `relative`, such as `books/night/01.md`, under the platform's root. */
  def absolute(relative: String): Path = root.resolve(relative)
