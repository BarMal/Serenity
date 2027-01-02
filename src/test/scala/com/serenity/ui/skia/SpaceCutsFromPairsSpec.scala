package com.serenity.ui.skia

import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import com.serenity.testkit.BundledFontSpecs
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every row a paragraph wraps to asks whether its text can be cut after a space, and a key typed mid-paragraph asks
  * again around the letters it typed, where no earlier answer is held. In a face whose layout tables certify its
  * printable ASCII ([[AsciiTriggerDerivation]]), the pair across the cut and the face's triggers are all that can reach
  * across it, so once the certification is held a window of such text is decided without shaping it: the same decision
  * shaping the window would make.
  */
class SpaceCutsFromPairsSpec extends AnyFlatSpec with Matchers:

  private val Window = 8

  private val faces: Vector[(String, FontSpec)] =
    Vector(
      "Noto Sans"      -> BundledFontSpecs.notoSans(14f),
      "Noto Serif"     -> BundledFontSpecs.notoSerif(14f),
      "Monaspace Neon" -> BundledFontSpecs.monaspaceNeon(14f),
      "Courier Prime"  -> BundledFontSpecs.courierPrime(14f),
      "Inter"          -> BundledFontSpecs.interSubset(14f)
    ).flatMap((name, spec) => Vector(false, true).map(on => (s"$name, ligatures $on", spec.copy(ligatures = on))))

  /** A measurer holding what `spec`'s face's layout tables say of its ASCII: asked about a cut, as typing asks, which
    * starts the face's certification, then waited for.
    */
  private def certified(spec: FontSpec): (SkiaTextMeasurer, ShapingMemos) =
    val memos    = new ShapingMemos()
    val measurer = new SkiaTextMeasurer(TestBundledTypefaces.cacheWithInter(), new SkiaShapedTextCache(), memos = memos)
    measurer.isShapingCut("the quick brown fox", 10, spec): Unit
    memos.certifying.values.asScala.foreach(certifying => certifying.get(10, TimeUnit.SECONDS): Unit)
    (measurer, memos)

  /** A measurer that holds no certification: every window it is asked about is shaped. */
  private def shapingEveryWindow: SkiaTextMeasurer =
    new SkiaTextMeasurer(TestBundledTypefaces.cacheWithInter(), new SkiaShapedTextCache(), memos = new ShapingMemos())

  private val printable = (' ' to '~').toVector

  /** Windows around a cut after a space: random printable ASCII, the face's longer sequences at every offset from the
    * cut, reaching past either end of the window as well as across it, and kerning pairs across the space.
    */
  private def windows(seed: Long): Vector[(String, Int)] =
    val random            = new scala.util.Random(seed)
    def text(length: Int) = Vector.fill(length)(printable(random.nextInt(printable.length))).mkString
    val sequences = Vector("ffil", "....", "ffi", "ffl", "...", "///", "fi", "fl", "ff", "AV", "T,", "Y.", "=>", "->")
    val randomWindows = Vector.fill(600)(s"${text(Window - 1)} ${text(Window)}" -> Window)
    val placed = for
      sequence <- sequences
      at       <- -sequence.length to 2 * Window
    yield
      val base = s"${text(Window - 1)} ${text(Window)}"
      val window = base.indices.map { index =>
        if index == Window - 1 then ' ' else sequence.lift(index - at).getOrElse(base(index))
      }.mkString
      window -> Window
    val pairs = for
      before <- Vector('a', 'T', '.', 'f')
      after  <- printable
    yield s"${text(Window - 2)}$before $after${text(Window - 1)}" -> Window
    randomWindows ++ placed ++ pairs

  "A cut after a space in printable ASCII" should "be decided from the pairs as shaping the window decides it" in
    faces.foreach { (name, spec) =>
      val (fast, memos) = certified(spec)
      val substitutes   = memos.substitutes.values.asScala.exists(_.booleanValue)
      withClue(s"$name substitutes in the probe, so it should hold a certification: ")(
        !substitutes || !memos.certified.isEmpty shouldBe true
      )
      val shaping = shapingEveryWindow
      val differing =
        windows(11L).filter((text, cut) => fast.isShapingCut(text, cut, spec) != shaping.isShapingCut(text, cut, spec))
      withClue(s"$name: ")(differing.take(5) shouldBe empty)
    }

  "Deciding cuts around letters just typed" should "shape once per character after the space, not once per window, once the face is certified" in {
    val spec              = BundledFontSpecs.notoSans(14f).copy(ligatures = true)
    val (measurer, memos) = certified(spec)
    withClue("Noto Sans should be certified: ")(
      memos.certified.values.asScala.exists(_ != AsciiCertification.Refused) shouldBe true
    )
    val random = new scala.util.Random(7L)
    val typed = Vector.fill(400)(
      s"${random.alphanumeric.take(7).mkString.toLowerCase} ${random.alphanumeric.take(8).mkString.toLowerCase}"
    )
    val before = measurer.shaperRuns
    typed.foreach(text => measurer.isShapingCut(text, Window, spec))
    val distinctNext = typed.map(_.charAt(Window)).distinct.size
    (measurer.shaperRuns - before) should be <= (4L * distinctNext + 16L)
  }

  it should "still shape the window when the text around the cut is not printable ASCII" in {
    val spec          = BundledFontSpecs.notoSans(14f).copy(ligatures = true)
    val (measurer, _) = certified(spec)
    val random        = new scala.util.Random(9L)
    val quoted = Vector.fill(50)(
      s"\u201c${random.alphanumeric.take(6).mkString.toLowerCase} ${random.alphanumeric.take(8).mkString.toLowerCase}"
    )
    val before = measurer.shaperRuns
    quoted.foreach(text => measurer.isShapingCut(text, Window, spec))
    (measurer.shaperRuns - before) should be >= 50L
  }
