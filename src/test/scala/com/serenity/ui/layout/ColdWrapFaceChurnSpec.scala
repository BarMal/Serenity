package com.serenity.ui.layout

import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicBoolean

import com.serenity.state.manager.ScrollCountExecutor
import com.serenity.testkit.AwtFonts
import com.serenity.ui.layout.WrapFixtures.*
import com.serenity.ui.skia.{SkiaTextMeasurer, TestBundledTypefaces}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The text of #3123, wrapped cold at the width it failed at while another thread churns the faces the wrap measures
  * with. A face evicted mid-measurement used to be shaped with ligatures, which sent the row onto the exact search and
  * ended it four characters early.
  */
class ColdWrapFaceChurnSpec extends AnyFlatSpec with Matchers:

  private val text =
    new String(getClass.getResourceAsStream("/wrap/issue-3123-serif.txt").readAllBytes(), StandardCharsets.UTF_8)

  private val serif = layouts.find(_.name == "serif").getOrElse(fail("WrapFixtures has no serif layout"))
  private val Width = 1311

  "a cold wrap" should "come out the same while the faces it measures with are evicted and rebuilt" in {
    val faces    = TestBundledTypefaces.cacheWithInter(maxFaces = 2)
    val measurer = new SkiaTextMeasurer(faces)
    def cache()  = WrappedLineCache.bounded(layoutMemos = LayoutMemos(ScrollCountExecutor.shared, () => Some(measurer)))
    val base     = AwtFonts.spec(serif.font)

    val quiet = bitwise(wrap(text, cache(), serif, Width).take(30))
    val stop  = new AtomicBoolean(false)
    val churn = new Thread(() =>
      Iterator.from(0).takeWhile(_ => !stop.get).foreach { n =>
        val _ = faces.faceFor(base.copy(sizePt = 6.0f + (n % 40) * 0.5f))
      }
    )
    churn.setDaemon(true)
    churn.start()
    // Trailing text the memos have not seen, so each wrap measures its windows afresh; the first rows do not change.
    val differing =
      try (1 to 40).count(n => bitwise(wrap(text + ("z" * n), cache(), serif, Width).take(30)) != quiet)
      finally
        stop.set(true)
        churn.join()
    differing shouldBe 0
  }
