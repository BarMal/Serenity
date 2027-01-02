package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import scala.util.Random

import com.serenity.SkiaPixels
import org.jetbrains.skia.{Font, Paint, Surface, Typeface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Asking the system for a font costs 0.3 to 0.5 ms, and a page of Chinese or Korean has hundreds of characters nobody
  * has asked about yet. So the font of a script's commonest character answers for every character it has.
  */
class FallbackFontsSpec extends AnyFlatSpec with Matchers:

  private def bundled(family: String): Typeface =
    SkiaTypefaces.bundledTypefaces
      .find(face => face.getFamilyName == family && !face.isBold)
      .getOrElse(fail(s"the bundled $family is missing"))

  private val base = bundled("Monaspace Neon")

  /** A font manager that counts what it is asked. */
  final private class Asked(answer: Int => Option[Typeface]):
    private val characters = new AtomicReference(Vector.empty[Int])

    val fonts: FallbackFonts = FallbackFonts.matching { (_, character) =>
      val _ = characters.updateAndGet(_ :+ character)
      answer(character)
    }

    def questions: Vector[Int] = characters.get

    def count: Int = questions.size

  private def systemFont(character: Int): Option[Typeface] = FallbackFonts.system.typefaceFor(base, character)

  private def sample(from: Int, until: Int, count: Int): Vector[Int] =
    val random = new Random(3)
    Vector.fill(count)(from + random.nextInt(until - from)).distinct

  private val Ideographs = sample(0x4e00, 0x9fa5, 400)
  private val Syllables  = sample(0xac00, 0xd7a3, 400)

  private def has(face: Typeface, character: Int): Boolean = face.getUTF32Glyph(character) != 0

  "A script's font" should "be asked for once, whatever characters of the script it has" in
    List("一" -> Ideographs, "가" -> Syllables).foreach { (common, characters) =>
      val installed = systemFont(common.codePointAt(0))
      assume(installed.isDefined, s"no installed font has $common")
      val covered = characters.filter(character => installed.exists(has(_, character)))
      val asked   = new Asked(systemFont)
      covered.foreach(character =>
        asked.fonts.typefaceFor(base, character).map(_.getUniqueId) shouldBe installed.map(_.getUniqueId)
      )
      asked.count shouldBe 1
    }

  it should "not answer for a character it lacks, which gets a font that has it" in {
    val lacksIdeographs = bundled("Noto Sans")
    val real            = systemFont(0x4e8c)
    assume(real.exists(has(_, 0x4e8c)), "no installed font has the ideograph")
    has(lacksIdeographs, 0x4e8c) shouldBe false

    val asked = new Asked(character => if character == 0x4e00 then Some(lacksIdeographs) else systemFont(character))

    asked.fonts.typefaceFor(base, 0x4e8c).map(_.getUniqueId) shouldBe real.map(_.getUniqueId)
  }

  it should "be the same whichever character is met first" in {
    val first  = bundled("Noto Sans")
    val second = bundled("Courier Prime")
    // Stand-ins: each has the Latin letters, none the ideographs, so every ideograph is asked about by itself.
    def asked = new Asked(character => Some(if character % 2 == 0 then first else second))
    val order = Vector(0x4e8c, 0x4e8d, 0x4e00, 0x4e09)

    def answers(characters: Vector[Int]): Map[Int, Option[String]] =
      val fonts = asked.fonts
      characters.map(character => character -> fonts.typefaceFor(base, character).map(_.getFamilyName)).toMap

    answers(order) shouldBe answers(order.reverse)
  }

  it should "answer only inside the script's main block: outside it Windows prefers other fonts, even to one that has both" in {
    val stand = bundled("Courier Prime")
    val main  = List(0x4e8c -> 0x4e00, 0xac01 -> 0xac00, 0x3044 -> 0x3042, 0x30a4 -> 0x30a2)
    val outside =
      List(0xffa1, 0xffdc, 0xff71, 0x1100, 0x3131, 0x31f0, 0x3400, 0x20bb7)

    def askedFor(character: Int): Vector[Int] =
      val asked = new Asked(_ => Some(stand))
      val _     = asked.fonts.typefaceFor(base, character)
      asked.questions

    main.foreach((character, common) => askedFor(character).headOption shouldBe Some(common))
    outside.foreach(character => withClue(f"U+$character%04X: ")(askedFor(character) shouldBe Vector(character)))
  }

  it should "not answer for symbols and emoji, which no one script claims" in {
    val asked   = new Asked(systemFont)
    val symbols = Vector(0x2502, 0x2192, 0x2600, 0x1f642)
    symbols.foreach(asked.fonts.typefaceFor(base, _))
    asked.count shouldBe symbols.size
  }

  "Text drawn with a script's font" should "have the glyphs, places and pixels it has when the system is asked for every character" in {
    val random = new Random(9)
    val alphabet = Ideographs.take(150) ++ Syllables.take(150) ++ (0x3041 to 0x3096) ++ (0x30a1 to 0x30fa) ++
      Vector(0x1f642, 0x1f680, 0x2502, 0x2192) ++ ('a' to 'z').map(_.toInt) ++ Vector.fill(20)(' '.toInt)
    val shaping  = ShapingFont(new Font(base, 12f), ligatures = true)
    val byScript = new SkiaShapedTextCache(fallbacks = FallbackFonts.system)
    val oneByOne = new SkiaShapedTextCache(fallbacks = FallbackFonts.askingForEach)
    val different = Vector
      .fill(300)(
        Vector.fill(1 + random.nextInt(14))(alphabet(random.nextInt(alphabet.size))).map(Character.toString).mkString
      )
      .filterNot { text =>
        val mine   = byScript.stretchOf(text, shaping)
        val theirs = oneByOne.stretchOf(text, shaping)
        (0 to text.length).forall(at => mine.leftEdgeOf(at) == theirs.leftEdgeOf(at)) &&
        java.util.Arrays.equals(pixels(mine, text.length), pixels(theirs, text.length))
      }
    different shouldBe empty
  }

  private def pixels(stretch: SkiaShapedStretch, length: Int): Array[Int] =
    val surface = Surface.Companion.makeRasterN32Premul(300, 40)
    val paint   = new Paint()
    try
      val _ = surface.getCanvas.clear(0xffffffff)
      paint.setColor(0xff000000)
      stretch.draw(surface.getCanvas, 0, length, 8f, 26f, paint)
      SkiaPixels.read(surface)
    finally
      paint.close()
      surface.close()
