package com.serenity.testkit

import java.awt.image.BufferedImage
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger

/** Writes the frames of a failed pixel comparison next to the JUnit reports, so the CI artifact of a Windows or macOS
  * run shows which pixels differ and how, instead of only how many.
  */
object FrameMismatchDump:

  private val directory = Path.of("target", "test-reports", "frame-mismatches")
  private val counter   = new AtomicInteger(0)

  /** Writes `actual`, `expected` and a mask of the differing pixels as PNGs, and returns a line naming them and the
    * colours at the first differing pixels, then `plan` (see [[FramePlanReport]]) when the caller has one.
    */
  def write(
    label: String,
    actual: ArgbPixels,
    expected: ArgbPixels,
    differing: Seq[(Int, Int)],
    plan: Option[String]
  ): String =
    val stem = f"${counter.incrementAndGet()}%03d-${label.replaceAll("[^A-Za-z0-9]+", "-").take(80)}"
    try
      Files.createDirectories(directory)
      PngEvidence.write(directory.resolve(s"$stem-actual.png"), actual)
      PngEvidence.write(directory.resolve(s"$stem-expected.png"), expected)
      PngEvidence.write(directory.resolve(s"$stem-diff.png"), mask(actual, differing))
    catch case _: java.io.IOException => ()
    val samples = differing
      .take(8)
      .map((x, y) => f"($x,$y) actual=${actual.rgbAt(x, y)}%06x expected=${expected.rgbAt(x, y)}%06x")
    val neighbourhoods = clusters(differing).take(3).map((x, y) => neighbourhood(actual, expected, x, y))
    val headline       = s"$stem: ${differing.size} px differ; ${samples.mkString("; ")}"
    val line           = (headline +: (plan.toList ++ neighbourhoods)).mkString("\n")
    try Files.writeString(directory.resolve(s"$stem.txt"), line + "\n")
    catch case _: java.io.IOException => ()
    line

  def write(label: String, actual: ArgbPixels, expected: ArgbPixels, differing: Seq[(Int, Int)]): String =
    write(label, actual, expected, differing, None)

  /** The same for frames held as AWT images, until their specs read pixels instead. */
  def write(
    label: String,
    actual: BufferedImage,
    expected: BufferedImage,
    differing: Seq[(Int, Int)],
    plan: Option[String] = None
  ): String =
    write(label, pixelsOf(actual), pixelsOf(expected), differing, plan)

  private def pixelsOf(image: BufferedImage): ArgbPixels =
    val (width, height) = (image.getWidth, image.getHeight)
    ArgbPixels.adopting(width, height, image.getRGB(0, 0, width, height, null, 0, width))

  private def clusters(differing: Seq[(Int, Int)]): Seq[(Int, Int)] =
    differing.foldLeft(Vector.empty[(Int, Int)]) { (found, pixel) =>
      if found.exists((x, y) => math.abs(x - pixel._1) <= 8 && math.abs(y - pixel._2) <= 5) then found
      else found :+ pixel
    }

  /** The green channel of a 17 by 11 window around (x, y), actual beside expected, '..' marking the same value in both.
    */
  private def neighbourhood(actual: ArgbPixels, expected: ArgbPixels, x: Int, y: Int): String =
    val rows = (y - 5 to y + 5).filter(row => row >= 0 && row < actual.heightPx).map { row =>
      val cols                                       = (x - 8 to x + 8).filter(col => col >= 0 && col < actual.widthPx)
      def cell(pixels: ArgbPixels, col: Int): String = f"${(pixels.argbAt(col, row) >> 8) & 0xff}%02x"
      val left                                       = cols.map(col => cell(actual, col)).mkString(" ")
      val right                                      = cols.map(col => cell(expected, col)).mkString(" ")
      f"y=$row%5d  $left  |  $right"
    }
    s"around ($x,$y), x from ${x - 8}, actual | expected:\n${rows.mkString("\n")}"

  private def mask(like: ArgbPixels, differing: Seq[(Int, Int)]): ArgbPixels =
    val marked = Array.fill(like.widthPx * like.heightPx)(0xff000000)
    differing.foreach((x, y) => marked(y * like.widthPx + x) = 0xffff0000)
    ArgbPixels.adopting(like.widthPx, like.heightPx, marked)
