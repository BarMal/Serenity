package com.serenity.ui.skia

import java.util.concurrent.{Callable, Executors, Future}

import org.jetbrains.skia.Font
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Text with characters the base font lacks looks as `TextLine` would draw it, for every checked code point, on one
  * share of the base fonts. `FallbackRunsSpec` checks that the shares leave no font out.
  */
abstract class FallbackLinesSpec(share: Int) extends AnyFlatSpec with Matchers:

  private val fonts: Vector[(String, Font)] = FallbackLines.share(share)

  /** Four workers: each font's comparisons are independent, and the reference side, `TextLine`, is the slow part. */
  private val Workers = 4

  /** Every font's comparisons, started together by the first test to ask and shared by [[Workers]] workers. Each font
    * is a test of its own so that the time limit on a test bounds one font's work, whatever the number of fonts.
    */
  private lazy val differencesByFont: Map[String, Future[Vector[String]]] =
    val pool = Executors.newFixedThreadPool(Workers)
    try
      fonts.map { (name, font) =>
        name -> pool.submit(
          new Callable[Vector[String]]:
            def call(): Vector[String] = FallbackLines.differencesOn(name, font)
        )
      }.toMap
    finally pool.shutdown()

  for (name, _) <- fonts do
    s"Text shaped with our own runs on $name" should "equal TextLine for every checked code point, in four contexts" in {
      val failures = differencesByFont(name).get()

      withClue(
        s"${failures.size} differences:\n${FallbackLines.summary(failures)}\nfirst: ${failures.take(15).mkString("; ")}\n"
      ) {
        failures shouldBe empty
      }
    }

final class FallbackLinesFirstSpec extends FallbackLinesSpec(share = 0)

final class FallbackLinesSecondSpec extends FallbackLinesSpec(share = 1)

/** The ligature contexts of [[FallbackLines.LigatureContexts]] compare something only if some base font does ligate
  * them.
  */
final class FallbackLinesLigatureSpec extends AnyFlatSpec with Matchers:

  private def glyphCount(text: String, font: Font): Int =
    val shaper = org.jetbrains.skia.shaper.Shaper.Companion.make()
    try Option(shaper.shape(text, font)).map(_.getGlyphs.length).getOrElse(text.length)
    finally shaper.close()

  for ligature <- FallbackLines.Ligatures do
    s"The ligature context around '$ligature'" should "have a bundled face that draws it in fewer glyphs than characters" in {
      FallbackLines.namedFonts
        .filter((name, _) => name.startsWith("bundled "))
        .exists((_, font) => glyphCount(ligature, font) < ligature.length) shouldBe true
    }
