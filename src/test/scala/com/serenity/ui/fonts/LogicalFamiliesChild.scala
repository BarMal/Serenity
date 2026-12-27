package com.serenity.ui.fonts

/** Run by [[LogicalFamiliesWithoutAwtSpec]] in a separate JVM whose class loading the spec reads. Resolves every
  * logical family as layout and Skia do, then lists the terminal's font families, and reports both on stdout.
  */
object LogicalFamiliesChild:

  def main(args: Array[String]): Unit =
    LogicalFontFamilies.Logical.toList.sorted.foreach(logical =>
      System.out.println(s"resolved $logical as ${LogicalFontFamilies.system.resolve(logical)}")
    )
    System.out.println(s"listed ${FontFamilyCatalog.system.monospace.size + FontFamilyCatalog.system.text.size}")
    System.exit(0)
