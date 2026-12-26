package com.serenity.ui.skia

import com.serenity.ui.layout.PixelRect
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class KeptReachSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  private val surface = PixelRect(0, 0, 640, 600)
  private val kept    = KeptReach(List(PixelRect(0, 100, 600, 40)))

  private def pieces(reach: PixelRect): Set[PixelRect] =
    kept.uncoveredWithin(reach, surface, () => ()).toSet

  "The pieces a draw may paint in" should "be what the reach has left once the kept rows are cut out" in {
    pieces(PixelRect(10, 90, 100, 70)) shouldBe Set(
      PixelRect(10, 90, 100, 10),
      PixelRect(10, 140, 100, 20)
    )
  }

  it should "leave out a piece that lies wholly off the surface, as it has no pixels to paint" in {
    pieces(PixelRect(-15, 90, 640, 70)) should not contain PixelRect(-15, 100, 15, 40)
    pieces(PixelRect(-15, 90, 640, 70)) shouldBe Set(
      PixelRect(0, 90, 625, 10),
      PixelRect(0, 140, 625, 20),
      PixelRect(600, 100, 25, 40)
    )
  }

  it should "trim a piece that reaches past the surface to the part on it" in {
    pieces(PixelRect(560, 90, 120, 70)) shouldBe Set(
      PixelRect(560, 90, 80, 10),
      PixelRect(560, 140, 80, 20),
      PixelRect(600, 100, 40, 40)
    )
  }

  it should "be worked out once for the frame, however many draws take their part of it" in {
    val sweeps = java.util.concurrent.atomic.AtomicInteger(0)
    val fresh  = KeptReach(List(PixelRect(0, 100, 600, 40)))
    List(PixelRect(0, 90, 50, 70), PixelRect(300, 400, 30, 20), PixelRect(10, 90, 100, 70)).foreach(reach =>
      fresh.uncoveredWithin(
        reach,
        surface,
        () =>
          val _ = sweeps.incrementAndGet()
      )
    )
    sweeps.get shouldBe 1
  }

  /** What is left of the whole surface once `rows` are cut out, clipped to `reach` and `visible`, with the pieces of
    * one x and width that abut vertically joined: the pieces a draw may paint in, worked out the long way.
    */
  private def leftLongWay(rows: List[PixelRect], reach: PixelRect, visible: PixelRect): Set[PixelRect] =
    val whole   = PixelRect.uncoveredWithin(PixelRect(-(1 << 29), -(1 << 29), 1 << 30, 1 << 30), rows)
    val clipped = whole.flatMap(PixelRect.clippedTo(reach)).flatMap(PixelRect.clippedTo(visible))
    clipped
      .groupBy(piece => (piece.xPx, piece.widthPx))
      .values
      .flatMap(_.sortBy(_.yPx).foldLeft(List.empty[PixelRect]) {
        case (above :: earlier, piece) if above.bottomPx == piece.yPx =>
          above.copy(heightPx = above.heightPx + piece.heightPx) :: earlier
        case (joined, piece) => piece :: joined
      })
      .toSet

  private val rowGen: Gen[PixelRect] =
    for
      x      <- Gen.choose(-40, 600)
      y      <- Gen.choose(-40, 560)
      width  <- Gen.choose(1, 400)
      height <- Gen.choose(1, 60)
    yield PixelRect(x, y, width, height)

  private val reachGen: Gen[PixelRect] =
    for
      x      <- Gen.choose(-80, 640)
      y      <- Gen.choose(-80, 620)
      width  <- Gen.choose(1, 700)
      height <- Gen.choose(1, 200)
    yield PixelRect(x, y, width, height)

  it should "be the pieces worked out the long way, for any kept rows and any draws" in
    forAll(Gen.listOfN(8, rowGen).flatMap(rows => Gen.choose(0, 8).map(rows.take)), Gen.listOfN(6, reachGen)) {
      (rows, reaches) =>
        val frame = KeptReach(rows)
        reaches.foreach { reach =>
          withClue(s"rows $rows, reach $reach: ")(
            frame.uncoveredWithin(reach, surface, () => ()).toSet shouldBe leftLongWay(rows, reach, surface)
          )
        }
    }

  it should "give disjoint pieces, none of which a piece of the same x and width abuts from above" in
    forAll(Gen.listOfN(8, rowGen), reachGen) { (rows, reach) =>
      val pieces = KeptReach(rows).uncoveredWithin(reach, surface, () => ())
      pieces.combinations(2).foreach {
        case List(a, b) =>
          PixelRect.clippedTo(a)(b) shouldBe None
          (a.xPx == b.xPx && a.widthPx == b.widthPx && (a.bottomPx == b.yPx || b.bottomPx == a.yPx)) shouldBe false
        case _ => ()
      }
    }
