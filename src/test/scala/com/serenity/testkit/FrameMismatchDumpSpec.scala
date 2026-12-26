package com.serenity.testkit

import java.awt.image.BufferedImage
import java.nio.file.{Files, Path}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FrameMismatchDumpSpec extends AnyFlatSpec with Matchers:

  private val directory = Path.of("target", "test-reports", "frame-mismatches")

  private val expected = ArgbPixels(5, 4, Array.fill(20)(0xff102030))
  private val actual =
    ArgbPixels(5, 4, Array.tabulate(20)(i => if i == 7 || i == 13 then 0xff10ff30 else 0xff102030))
  private val differing = FrameDiff.differing(actual, expected)

  /** The report without its leading file stem, which counts up with every dump. */
  private def body(line: String): String = line.dropWhile(_ != ':')

  private def stem(line: String): String = line.takeWhile(_ != ':')

  "A mismatch dump" should "name how many pixels differ and the colours at the first of them" in {
    val line = FrameMismatchDump.write("argb", actual, expected, differing)
    line.linesIterator.next() should endWith(
      ": 2 px differ; (2,1) actual=10ff30 expected=102030; (3,2) actual=10ff30 expected=102030"
    )
  }

  it should "show the green channel around a differing pixel, actual beside expected" in {
    val line = FrameMismatchDump.write("argb", actual, expected, differing)
    line should include("around (2,1), x from -6, actual | expected:")
    line should include("y=    1  20 20 ff 20 20  |  20 20 20 20 20")
  }

  it should "write the frames and a mask of the differing pixels as PNGs" in {
    val name = stem(FrameMismatchDump.write("files", actual, expected, differing))
    val mask = ArgbPixels(5, 4, Array.tabulate(20)(i => if i == 7 || i == 13 then 0xffff0000 else 0xff000000))
    (
      PngEvidence.read(directory.resolve(s"$name-actual.png")),
      PngEvidence.read(directory.resolve(s"$name-expected.png")),
      PngEvidence.read(directory.resolve(s"$name-diff.png"))
    ) shouldBe ((actual, expected, mask))
    Files.readString(directory.resolve(s"$name.txt")) should include("2 px differ")
  }

  "A mismatch dump of AWT images" should "report what a dump of the same pixels does" in {
    def image(of: ArgbPixels): BufferedImage =
      val made = BufferedImage(of.widthPx, of.heightPx, BufferedImage.TYPE_INT_RGB)
      made.setRGB(0, 0, of.widthPx, of.heightPx, of.argb, 0, of.widthPx)
      made
    val fromImages = FrameMismatchDump.write("same", image(actual), image(expected), differing, Some("plan"))
    val fromPixels = FrameMismatchDump.write("same", actual, expected, differing, Some("plan"))
    body(fromImages) shouldBe body(fromPixels)
  }
