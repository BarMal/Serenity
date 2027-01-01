package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicBoolean

import com.serenity.testkit.BundledFontSpecs
import com.serenity.ui.layout.TextMeasurer.LineFonts
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Whether a font is shaped with its ligatures travels with the font, so a face the cache has since evicted is still
  * shaped as its spec asked (#3123): the cache used to forget the setting on eviction and take an unknown font to want
  * ligatures.
  */
class SkiaFontLigaturesSpec extends AnyFlatSpec with Matchers:

  // Asks for no ligatures, and has an "fi" ligature for shaping to use when they are on. A logical family such as Serif
  // has one only where the machine's font does, which Windows' Times New Roman does not.
  private val ligating = BundledFontSpecs.notoSans(14f)

  private def glyphPerChar(stretch: SkiaShapedStretch, text: String): Boolean =
    text.indices.forall(stretch.leftEdgeOf(_).isDefined)

  "the fixture" should "ligate fi when ligatures are on, or these specs prove nothing" in {
    val face = TestBundledTypefaces.cacheWithInter().faceFor(ligating.copy(ligatures = true))
    glyphPerChar(new SkiaShapedTextCache().stretchOf("fi", face.shaping), "fi") shouldBe false
  }

  "a face built with ligatures off" should "still be shaped without them after the cache evicts it" in {
    val cache = TestBundledTypefaces.cacheWithInter(maxFaces = 1)
    val face  = cache.faceFor(ligating)
    val _     = cache.faceFor(ligating.copy(sizePt = 15.0f))

    face.shaping.ligatures shouldBe false
    face.shaping.key.ligatures shouldBe false
    glyphPerChar(new SkiaShapedTextCache().stretchOf("fi", face.shaping), "fi") shouldBe true
  }

  "measuring while other threads churn the faces" should "never shape a ligatures-off font with ligatures" in {
    val cache    = TestBundledTypefaces.cacheWithInter(maxFaces = 2)
    val measurer = new SkiaTextMeasurer(cache)
    val fonts    = LineFonts(ligating, Vector.empty)
    val stop     = new AtomicBoolean(false)
    val churn = new Thread(() =>
      Iterator.from(0).takeWhile(_ => !stop.get).foreach { n =>
        val _ = cache.faceFor(ligating.copy(sizePt = 6.0f + (n % 40) * 0.5f))
      }
    )
    churn.setDaemon(true)
    churn.start()
    // A new text each time, so no memo answers for an earlier measurement.
    val ligated =
      try (0 until 400).count(n => measurer.advances(s"fi$n", 0, 2, 0, fonts).cutsLigature(1))
      finally
        stop.set(true)
        churn.join()
    ligated shouldBe 0
  }

  it should "find fi ligated in a font whose spec asks for ligatures, or the count above proves nothing" in {
    val measurer = new SkiaTextMeasurer(TestBundledTypefaces.cacheWithInter())
    val fonts    = LineFonts(ligating.copy(ligatures = true), Vector.empty)
    measurer.advances("fi", 0, 2, 0, fonts).cutsLigature(1) shouldBe true
    (0 until 4).foreach(n =>
      withClue(s"fi$n: ")(measurer.advances(s"fi$n", 0, 2, 0, fonts).cutsLigature(1) shouldBe true)
    )
  }
