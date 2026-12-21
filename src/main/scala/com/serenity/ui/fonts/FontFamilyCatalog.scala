package com.serenity.ui.fonts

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

  /** The families AWT lists on the running machine. */
  val system: FontFamilyCatalog =
    lazily(FontLoader.availableMonospaceFamilies, FontLoader.availableTextFamilies, FontLoader.availableUiFamilies)
