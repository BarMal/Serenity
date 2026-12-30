package com.serenity.ui.skia

import com.serenity.ui.fonts.{BundledFamily, FontFamilyCatalog, LogicalFontFamilies}
import com.serenity.ui.skia.FontFamilyRecord.Offered

/** The font families the GUI offers: the ones Skia's font manager holds, which are the ones the GUI draws with. AWT
  * lists what it sees through its own font configuration; the two disagree about a face Skia reads and AWT does not (a
  * colour emoji font), about a family AWT lists under a localized name, and about which faces are fixed-pitch.
  *
  * A family is listed once, under the name its face reports. A family that cannot draw plain Latin text is left out, as
  * it is in AWT's list, so a symbol or emoji font is never offered as the body font.
  */
object SkiaFontCatalogue:

  val catalogue: FontFamilyCatalog =
    offering(SkiaInstalledFonts.recorded(FontFamilyRecord.empty).offered)

  private[skia] def offering(families: => List[Offered]): FontFamilyCatalog =
    lazy val installed = families.filterNot(family => BundledFamily.ships(family.name))
    lazy val text =
      (BundledFamily.prose ++ (LogicalFontFamilies.SansSerif :: installed.filterNot(_.fixedPitch).map(_.name)))
        .distinctBy(_.toLowerCase)
    FontFamilyCatalog.lazily(
      monospace = (BundledFamily.code ++ installed.filter(_.fixedPitch).map(_.name)).distinctBy(_.toLowerCase),
      text = text,
      ui = text
    )
