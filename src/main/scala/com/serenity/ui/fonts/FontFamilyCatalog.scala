package com.serenity.ui.fonts

import scala.util.control.NonFatal

/** The font families a frontend offers for each role. A frontend lists the families its own renderer can draw: the GUI
  * asks Skia, the TUI the platform's AWT, which is why this travels in `FrontendCapabilities` rather than being read
  * from a global.
  *
  * Lists are read on first use and kept, so building one costs nothing for a session that never opens a font setting.
  * Tests that do not want their assertions to depend on what happens to be installed on the machine running them build
  * one of their own with [[FontFamilyCatalog.apply]].
  */
final class FontFamilyCatalog private (
    monospaceFamilies: => List[String],
    textFamilies: => List[String],
    uiFamilies: => List[String]
):
  lazy val monospace: List[String] = monospaceFamilies
  lazy val text: List[String]      = textFamilies
  lazy val ui: List[String]        = uiFamilies

object FontFamilyCatalog:

  def apply(monospace: List[String], text: List[String], ui: List[String]): FontFamilyCatalog =
    new FontFamilyCatalog(monospace, text, ui)

  def lazily(monospace: => List[String], text: => List[String], ui: => List[String]): FontFamilyCatalog =
    new FontFamilyCatalog(monospace, text, ui)

  /** The platform's lists, or the families the app names itself where the platform cannot list any. A machine without
    * font libraries, such as a bare server running the terminal interface, makes AWT throw, and a link error is one
    * `NonFatal` lets through: either ended the app as the command palette opened (#2413).
    */
  private[serenity] def platform(
    monospace: => List[String],
    text: => List[String],
    ui: => List[String]
  ): FontFamilyCatalog =
    lazily(
      listedOr(List(FontLoader.BundledCodeFontFamily))(monospace),
      listedOr(List(LogicalFontFamilies.SansSerif))(text),
      listedOr(List(LogicalFontFamilies.SansSerif))(ui)
    )

  private def listedOr(named: List[String])(listed: => List[String]): List[String] =
    try listed
    catch case NonFatal(_) | _: LinkageError | _: InternalError => named

  /** The families AWT lists on the running machine. */
  val system: FontFamilyCatalog =
    platform(FontLoader.availableMonospaceFamilies, FontLoader.availableTextFamilies, FontLoader.availableUiFamilies)
