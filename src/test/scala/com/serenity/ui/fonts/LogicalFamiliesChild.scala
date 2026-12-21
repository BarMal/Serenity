package com.serenity.ui.fonts

/** Run by [[LogicalFamiliesWithoutAwtSpec]] in a separate JVM whose class loading the spec reads. Resolves every
  * logical family as layout and Skia do, then reports the answers on stdout.
  */
object LogicalFamiliesChild:

  def main(args: Array[String]): Unit =
    LogicalFontFamilies.Logical.toList.sorted.foreach(logical =>
      System.out.println(s"resolved $logical as ${LogicalFontFamilies.system.resolve(logical)}")
    )
    System.exit(0)
