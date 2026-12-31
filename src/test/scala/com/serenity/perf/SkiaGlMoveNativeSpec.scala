package com.serenity.perf

import com.serenity.perf.SkiaGlMoveBenchmarks.{Scrolled, Way, Window}
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.skia.{SkiaGlContext, SkiaGlWindowFixture}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The ways [[SkiaGlMoveBenchmarks]] compares are worth comparing only while they leave the same page. On the
  * `offscreen` driver (Mesa's software GL), through `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SkiaGlMoveNativeSpec extends AnyFlatSpec with Matchers with SkiaGlWindowFixture:

  private val window = Window("small", 160, 220)

  /** The page before any scroll, after one up, and after the one back down. */
  private def pages(way: Way): List[Vector[Int]] =
    onWindow(_.onSdlThread { owner =>
      SkiaGlContext.open(owner) match
        case Right(context) =>
          val scrolled = Scrolled(context, owner, window, way)
          try
            val still = allPixels(scrolled.surface)
            still :: List.fill(2) {
              scrolled.scroll()
              scrolled.finish()
              allPixels(scrolled.surface)
            }
          finally
            scrolled.close()
            context.close()
        case Left(error) => throw new AssertionError(s"no Skia GL context: ${error.describe}")
    })

  "The app's own way" should "move the page" taggedAs SdlNativeTest in {
    val still :: up :: _ = pages(Way.TwoCopies): @unchecked
    up should not be still
  }

  "Moving the kept rows in one pass" should "leave the page the app's own way leaves" taggedAs SdlNativeTest in {
    pages(Way.OnePass).zip(pages(Way.TwoCopies)).map((a, b) => a.zip(b).count(_ != _)) shouldBe List(0, 0, 0)
  }
