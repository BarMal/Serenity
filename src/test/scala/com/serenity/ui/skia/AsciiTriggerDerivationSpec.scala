package com.serenity.ui.skia

import org.jetbrains.skia.{Data, FontMgr, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What each bundled font's layout tables make of printable ASCII across three or more characters, pinned. The counts
  * and sequences were checked against a fontTools reading of the same files (the rules each face's active lookups hold,
  * under HarfBuzz's default features), so a change here is a change in the reader or in the font.
  */
class AsciiTriggerDerivationSpec extends AnyFlatSpec with Matchers:

  private def typeface(file: String): Typeface =
    val stream = Option(getClass.getResourceAsStream(s"/fonts/$file")).getOrElse(fail(s"no bundled $file"))
    try
      val bytes = stream.readAllBytes()
      FontMgr.Companion.getDefault().makeFromData(Data.Companion.makeFromBytes(bytes, 0, bytes.length), 0)
    finally stream.close()

  /** A face's pinned reading: how many patterns, sequences some pattern matches, and sequences none does. */
  final private case class Pinned(patterns: Int, matching: Vector[String], notMatching: Vector[String])

  private val Plain = Vector("lorem ipsum", "the quick brown fox", "(1 + 2) * 3", "a...b", "x///y", "office")

  private val NoneMatch = Pinned(0, Vector.empty, Plain)

  private val Pins: Vector[(String, Boolean, Pinned)] =
    Vector(
      (
        "MaterialIconsRound-Regular.otf",
        false,
        Pinned(2184, Vector("home", "settings", "abc"), Vector("lorem", "zzz"))
      ),
      ("MaterialIconsRound-Regular.otf", true, Pinned(2184, Vector("home", "settings", "abc"), Vector("lorem", "zzz")))
    ) ++
      Vector("MonaspaceNeon-Regular.otf", "MonaspaceNeon-Bold.otf", "MonaspaceNeonVarVF[wght,wdth,slnt].ttf").flatMap(
        file =>
          Vector(
            (file, false, NoneMatch),
            (file, true, Pinned(2, Vector("...", "///", "a...b", "x///y"), Vector("..", "//", "./.", "lorem")))
          )
      ) ++
      Vector("NotoSans-Regular.ttf", "NotoSans-Bold.ttf", "NotoSans-Italic.ttf", "NotoSans-BoldItalic.ttf").flatMap(
        file =>
          Vector(
            (file, false, NoneMatch),
            (file, true, Pinned(2, Vector("ffi", "ffl", "office", "baffle"), Vector("ff", "fi", "fl", "lorem")))
          )
      ) ++
      Vector(
        "CourierPrime-Regular.ttf",
        "CourierPrime-Bold.ttf",
        "CourierPrime-Italic.ttf",
        "CourierPrime-BoldItalic.ttf",
        "NotoEmoji-Regular.ttf",
        "NotoEmoji-Bold.ttf"
      ).flatMap(file => Vector((file, false, NoneMatch), (file, true, NoneMatch)))

  for (file, ligatures, pinned) <- Pins do
    s"$file${if ligatures then " with ligatures" else ""}" should "keep its table, with its pinned triggers" in {
      val triggers = AsciiTriggerDerivation.ofTypeface(typeface(file), ligatures)
      triggers.map(found =>
        (
          found.patternCount,
          pinned.matching.filterNot(found.matchesIn),
          pinned.notMatching.filter(found.matchesIn)
        )
      ) shouldBe Right((pinned.patterns, Vector.empty, Vector.empty))
    }
