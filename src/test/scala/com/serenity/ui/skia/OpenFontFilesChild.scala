package com.serenity.ui.skia

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import com.serenity.testkit.TestFontSpecs
import com.serenity.text.AllocationInChildJvm

/** How many more font files the process has open after the fallback agreement check, and then after a thousand closed
  * lines of `TextLine`'s. In a JVM of its own, as every suite beside it opens fonts too.
  */
object OpenFontFilesChild:

  private val Lines = 1000
  private val maps  = Path.of("/proc/self/maps")

  def main(args: Array[String]): Unit =
    val font       = new SkiaFontCache().faceFor(TestFontSpecs.logical("Serif", 14f)).shaping
    val ideographs = FallbackFonts.system.typefaceFor(font.font.getTypeface, 0x4e00)
    val counted    = Option.when(Files.isReadable(maps) && ideographs.isDefined)(font)
    // The agreement check first, as the lines leave fonts in Skia's cache.
    val compared = counted.map(shaping =>
      opened(FallbackAgreement.check(Vector("serif" -> shaping.font), FallbackFonts.unavailable))
    )
    val closed = counted.map { shaping =>
      val lines = new SkiaShapedTextCache()
      opened((1 to Lines).foreach(number => lines.shapeLine(s"$number \u4e00", shaping).release()))
    }
    System.out.println(AllocationInChildJvm.report(compared, closed))

  /** The font files `work` leaves open. */
  def measured: Either[String, Option[(Long, Long)]] =
    AllocationInChildJvm.measured(getClass.getName.stripSuffix("$"))

  private def opened(work: => Any): Long =
    val before = mappings
    val _      = work
    mappings - before

  private def mappings: Long =
    Files.readAllLines(maps).asScala.count(line => Vector(".ttf", ".otf", ".ttc").exists(line.endsWith)).toLong
