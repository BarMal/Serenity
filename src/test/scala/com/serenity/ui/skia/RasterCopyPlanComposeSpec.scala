package com.serenity.ui.skia

import com.serenity.ui.renderer.{DeviceArea, FrameImage}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Two frames' moves made as one ([[RasterCopyPlan.composed]], #2489): the image must come out as the moves made one
  * after the other leave it, once the rows the single move does not reach are copied in.
  */
class RasterCopyPlanComposeSpec extends AnyFlatSpec with Matchers:

  private val width  = 40
  private val height = 120
  private val whole  = DeviceArea(0, 0, width, height)

  private def imageOf(random: scala.util.Random): FrameImage =
    val image = FrameImage(width, height, opaque = true)
    image.argb.indices.foreach(i => image.argb(i) = random.nextInt())
    image

  private def copyOf(image: FrameImage): FrameImage =
    val copy = FrameImage(width, height, opaque = true)
    System.arraycopy(image.argb, 0, copy.argb, 0, image.argb.length)
    copy

  /** The image both ways: the moves one frame after the other, and the composed moves with the uncovered rows copied
    * from the first, which stands for the surface.
    */
  private def bothWays(
    earlier: List[RasterCopyPlan.Move],
    later: List[RasterCopyPlan.Move],
    seed: Long
  ): (FrameImage, FrameImage, List[RasterCopyPlan.Move]) =
    val start      = imageOf(new scala.util.Random(seed))
    val sequential = copyOf(start)
    (earlier ++ later).foreach(move => ImageMove(sequential, move.area, move.dyPx))
    val (single, uncovered) =
      RasterCopyPlan.composed(earlier, later, whole).getOrElse(fail("the moves did not compose"))
    val composed = copyOf(start)
    single.foreach(move => ImageMove(composed, move.area, move.dyPx))
    uncovered.map(DeviceAreas.intersect(_, whole)).foreach { area =>
      (area.top until area.top + area.height).foreach(row =>
        System.arraycopy(sequential.argb, row * width + area.left, composed.argb, row * width + area.left, area.width)
      )
    }
    (sequential, composed, single)

  private val text   = DeviceArea(6, 20, 34, 90)
  private val gutter = DeviceArea(0, 20, 5, 90)

  private def scroll(dy: Int, band: DeviceArea): RasterCopyPlan.Move =
    if dy < 0 then RasterCopyPlan.Move(band.copy(top = band.top - dy, height = band.height + dy), dy)
    else RasterCopyPlan.Move(band.copy(height = band.height - dy), dy)

  "Composed moves" should "leave the image as a scroll that goes on twice does, moving its rows once" in {
    val earlier                        = List(scroll(-7, text), scroll(-7, gutter))
    val (sequential, composed, single) = bothWays(earlier, earlier, 1L)
    composed.argb.sameElements(sequential.argb) shouldBe true
    single.map(_.dyPx) shouldBe List(-14, -14)
  }

  it should "leave the image as a scroll that turns back does, +14 after -7 and -7 after +14" in
    List((-7, 14), (14, -7)).foreach { (first, second) =>
      val (sequential, composed, single) =
        bothWays(
          List(scroll(first, text), scroll(first, gutter)),
          List(scroll(second, text), scroll(second, gutter)),
          2L
        )
      withClue(s"$first then $second: ")(composed.argb.sameElements(sequential.argb) shouldBe true)
      single.map(_.dyPx) shouldBe List(first + second, first + second)
    }

  it should "leave the image as two moves of the same columns do, whatever rows they take and however far" in
    (1 to 500).foreach { seed =>
      val random = new scala.util.Random(seed)
      val left   = random.nextInt(width - 1)
      val cols   = 1 + random.nextInt(width - left)
      def move() =
        val top = random.nextInt(height + 20) - 10
        RasterCopyPlan.Move(
          DeviceArea(left, top, cols, 1 + random.nextInt(height)),
          random.nextInt(2 * height + 1) - height
        )
      val (sequential, composed, _) = bothWays(List(move()), List(move()), seed.toLong)
      withClue(s"seed $seed: ")(composed.argb.sameElements(sequential.argb) shouldBe true)
    }

  it should "not compose moves of one frame that share columns, or that the other frame's do not match" in {
    val overlapping =
      List(RasterCopyPlan.Move(DeviceArea(0, 0, 20, 50), -3), RasterCopyPlan.Move(DeviceArea(10, 60, 20, 50), -3))
    RasterCopyPlan.composed(overlapping, overlapping, whole) shouldBe None
    RasterCopyPlan.composed(List(scroll(-7, text)), List(scroll(-7, gutter)), whole) shouldBe None
    RasterCopyPlan.composed(List(scroll(-7, text)), Nil, whole) shouldBe None
  }
