package com.serenity.ui.fonts

/** The font families a frontend offers for each role. A frontend lists the families its own renderer can draw: the GUI
  * asks Skia, the TUI fontconfig, which is why this travels in `FrontendCapabilities` rather than being read from a
  * global.
  *
  * Lists are read on first use and kept, so building one costs nothing for a session that never opens a font setting.
  * Tests that do not want their assertions to depend on what happens to be installed on the machine running them build
  * one of their own with [[FontFamilyCatalog.apply]].
  */
final class FontFamilyCatalog private (
    monospaceFamilies: => List[String],
    textFamilies: => List[String],
    uiFamilies: => List[String],
    machineListed: => Boolean
):
  lazy val monospace: List[String] = monospaceFamilies
  lazy val text: List[String]      = textFamilies
  lazy val ui: List[String]        = uiFamilies

  /** Whether the lists hold what the machine has, so a family they lack is not installed. */
  lazy val listsMachine: Boolean = machineListed

object FontFamilyCatalog:

  def apply(monospace: List[String], text: List[String], ui: List[String]): FontFamilyCatalog =
    lazily(monospace, text, ui)

  def lazily(monospace: => List[String], text: => List[String], ui: => List[String]): FontFamilyCatalog =
    new FontFamilyCatalog(monospace, text, ui, machineListed = true)

  /** The families the application names itself, then the machine's own. `listed` is `None` where they cannot be listed:
    * macOS and Windows have no fontconfig, and a bare server may have none either.
    */
  private[serenity] def machine(listed: => Option[List[Fontconfig.Listed]]): FontFamilyCatalog =
    lazy val installed = listed.getOrElse(Nil)
    lazy val families  = installed.filterNot(family => BundledFamily.ships(family.family))
    lazy val text = offered(
      BundledFamily.prose ++ List(LogicalFontFamilies.SansSerif, LogicalFontFamilies.Serif),
      families.filterNot(_.fixedPitch)
    )
    new FontFamilyCatalog(
      offered(BundledFamily.code :+ LogicalFontFamilies.Monospaced, families.filter(_.fixedPitch)),
      text,
      text,
      machineListed = installed.nonEmpty
    )

  private def offered(named: List[String], listed: List[Fontconfig.Listed]): List[String] =
    (named ++ listed.map(_.family)).distinctBy(_.toLowerCase)

  /** The families of the running machine, for a frontend that draws no fonts itself and so must load neither AWT nor
    * Skia to offer them.
    */
  val system: FontFamilyCatalog = machine(LogicalFontFamilies.listedByFontconfig)
