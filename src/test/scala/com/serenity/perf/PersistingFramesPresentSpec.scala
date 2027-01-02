package com.serenity.perf

import cats.effect.unsafe.implicits.global
import com.serenity.FramePixels
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.Damage
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame row that presents draws its frames the way the app's window does: through the raster surface factory, whose
  * flush copies the changed area into the window's image, then the carets filled over it. What it shows has to be what
  * the same frame draws without presenting, so timing the present changes what is timed and nothing else.
  */
class PersistingFramesPresentSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private lazy val (beforeTyping, afterTyping) =
    val (stateManager, _) = LaptopFrameBenchmarks.proseStateManager()
    TypingTransition.of(stateManager)

  private val Rgb = 0x00ffffff

  "A frame row that presents" should "show the pixels the same frame draws without presenting" in {
    val plain      = LaptopFrameBenchmarks.PersistingFrames()
    val presenting = LaptopFrameBenchmarks.PersistingFrames(presents = true)
    val damage     = DamageProducer.forTransition(beforeTyping, afterTyping)
    val _          = plain.render(beforeTyping, Damage.Everything)
    val _          = presenting.render(beforeTyping, Damage.Everything)

    val drawn     = plain.render(afterTyping, damage).rgbPixels.map(_ & Rgb)
    val presented = presenting.render(afterTyping, damage).rgbPixels.map(_ & Rgb)

    presented.length shouldBe drawn.length
    withClue("pixels differing between the presented and the drawn frame: ")(
      presented.indices.count(index => presented(index) != drawn(index)) shouldBe 0
    )
  }

  it should "copy each frame's changed area into the window's image, as the app's present does" in {
    val caches     = TestMeasure.renderCaches()
    val presenting = LaptopFrameBenchmarks.PersistingFrames(presents = true, caches = caches)
    val _          = presenting.render(beforeTyping, Damage.Everything)
    val _          = presenting.render(afterTyping, DamageProducer.forTransition(beforeTyping, afterTyping))

    SkiaRasterSurfaceFactory.lastCopiedPixels(caches.backendCaches).getOrElse(0L) should be > 0L
  }

  it should "fill the carets over each frame it presents" in {
    val presenting = LaptopFrameBenchmarks.PersistingFrames(presents = true)
    val _          = presenting.render(beforeTyping, Damage.Everything)

    presenting.lastCarets should not be empty
  }

  it should "present into a window an earlier row drew in, showing what a fresh window shows" in {
    val window  = HeadlessWindow.laptop()
    val earlier = LaptopFrameBenchmarks.PersistingFrames(presentsInto = Some(window))
    val later   = LaptopFrameBenchmarks.PersistingFrames(presentsInto = Some(window))
    val fresh   = LaptopFrameBenchmarks.PersistingFrames(presents = true)
    val first   = earlier.render(beforeTyping, Damage.Everything)

    val reused = later.render(afterTyping, Damage.Everything)
    val shown  = fresh.render(afterTyping, Damage.Everything).rgbPixels.map(_ & Rgb)

    withClue("the later row drew into a new image, not the window's: ")(
      imageOf(reused).exists(image => imageOf(first).exists(_ eq image)) shouldBe true
    )
    val presented = reused.rgbPixels.map(_ & Rgb)
    withClue("pixels differing between the reused and a fresh window: ")(
      presented.indices.count(index => presented(index) != shown(index)) shouldBe 0
    )
  }

  private def imageOf(pixels: FramePixels) = pixels match
    case PresentedFrame(image) => Some(image)
    case _                     => None
