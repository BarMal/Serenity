package com.serenity.ui.skia

import scala.util.Random

import com.serenity.ui.renderer.DeviceArea
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `disjoint` runs twice on every frame, over a record per spell-check squiggle: it must give the list it always gave,
  * for any areas, and not allocate in proportion to bands times areas.
  */
class RasterCopyPlanDisjointSpec extends AnyFlatSpec with Matchers:

  import DisjointAreas.{Reference, anyAreas, runsOfSquiggles, squiggles}

  "disjoint" should "give the list it always gave for areas that overlap, touch and are empty" in {
    val random = Random(7)
    (1 to 400).foreach { round =>
      val areas = anyAreas(random, count = 1 + random.nextInt(40), width = 48, height = 64)
      withClue(s"round $round, $areas: ")(RasterCopyPlan.disjoint(areas) shouldBe Reference.disjoint(areas))
    }
  }

  it should "give the list it always gave for squiggles along lines of text" in {
    val random = Random(11)
    (1 to 60).foreach { round =>
      val areas = random.shuffle(squiggles(random, lines = 1 + random.nextInt(40), perLine = 1 + random.nextInt(30)))
      withClue(s"round $round: ")(RasterCopyPlan.disjoint(areas) shouldBe Reference.disjoint(areas))
    }
  }

  it should "give the list it always gave for squiggles that run end to end" in {
    val random = Random(13)
    (1 to 60).foreach { round =>
      val areas =
        random.shuffle(runsOfSquiggles(random, lines = 1 + random.nextInt(40), perLine = 2 + random.nextInt(30)))
      withClue(s"round $round: ")(RasterCopyPlan.disjoint(areas) shouldBe Reference.disjoint(areas))
    }
  }

  it should "give nothing for no areas and for areas with no pixels" in {
    RasterCopyPlan.disjoint(Nil) shouldBe Nil
    RasterCopyPlan.disjoint(List(DeviceArea(3, 3, 0, 5), DeviceArea(1, 1, 4, -1))) shouldBe Nil
  }

  "A frame's damage" should "be every pixel it reported or painted" in {
    val random = Random(17)
    def pixels(areas: List[DeviceArea]): Set[(Int, Int)] =
      areas.flatMap(a => for x <- a.left until a.left + a.width; y <- a.top until a.top + a.height yield (x, y)).toSet
    (1 to 200).foreach { round =>
      val reported = anyAreas(random, count = random.nextInt(4), width = 48, height = 64)
      val painted  = anyAreas(random, count = random.nextInt(40), width = 48, height = 64)
      val damage   = RasterCopyPlan.damage(reported, painted)
      withClue(s"round $round, $reported, $painted: ") {
        pixels(damage) shouldBe pixels(reported ++ painted)
        damage.map(a => a.width.toLong * a.height).sum shouldBe pixels(damage).size.toLong
      }
    }
  }

  it should "be the reported area whole when everything was painted inside it" in {
    val panel   = DeviceArea(40, 40, 400, 300)
    val painted = List.tabulate(100)(i => DeviceArea(50 + i % 7, 45 + i * 2, 60 + i, 9))

    RasterCopyPlan.damage(List(panel), painted) shouldBe List(panel)
  }

  "disjoint" should "allocate less than half of what the band-by-band merge did for a typing frame's squiggles" in {
    RasterCopyPlanAllocationChild.areas.size should be > 800
    RasterCopyPlanAllocationChild.measured() match
      case Left(reason) => fail(reason)
      case Right(None)  => cancel("per-thread allocation is not supported on this JVM")
      case Right(Some((before, after))) =>
        withClue(s"before $before bytes, after $after: ")(after should be < before / 2)
  }
