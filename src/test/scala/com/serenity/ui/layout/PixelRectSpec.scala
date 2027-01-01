package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PixelRectSpec extends AnyFlatSpec with Matchers:

  "PixelRect.intersects" should "hold for overlapping rectangles" in {
    PixelRect(0, 0, 10, 10).intersects(PixelRect(5, 5, 10, 10)) shouldBe true
  }

  it should "be symmetric" in {
    val a = PixelRect(0, 0, 10, 10)
    val b = PixelRect(5, 5, 10, 10)
    a.intersects(b) shouldBe b.intersects(a)
  }

  it should "not hold for disjoint rectangles" in {
    PixelRect(0, 0, 10, 10).intersects(PixelRect(20, 20, 5, 5)) shouldBe false
  }

  it should "not hold for rectangles that only touch at an edge" in {
    PixelRect(0, 0, 10, 10).intersects(PixelRect(10, 0, 10, 10)) shouldBe false
  }

  it should "hold when one rectangle fully contains the other" in {
    PixelRect(0, 0, 20, 20).intersects(PixelRect(5, 5, 2, 2)) shouldBe true
  }

  "PixelRect.uncoveredWithin" should "return the bounds whole when nothing covers them" in {
    PixelRect.uncoveredWithin(PixelRect(0, 0, 10, 10), Nil) shouldBe List(PixelRect(0, 0, 10, 10))
  }

  it should "return nothing when a hole covers the bounds entirely" in {
    PixelRect.uncoveredWithin(PixelRect(0, 0, 10, 10), List(PixelRect(-5, -5, 30, 30))) shouldBe Nil
  }

  it should "cover exactly the pixels no hole covers, with no overlap" in {
    val bounds = PixelRect(0, 0, 40, 30)
    val holes = List(
      PixelRect(5, 5, 10, 4),
      PixelRect(5, 9, 30, 4),
      PixelRect(30, 20, 20, 20),
      PixelRect(12, 6, 3, 3),
      PixelRect(-4, 25, 8, 2),
      PixelRect(10, 15, 0, 5)
    )
    val pieces = PixelRect.uncoveredWithin(bounds, holes)
    val coverage =
      for
        x <- bounds.xPx until bounds.rightPx
        y <- bounds.yPx until bounds.bottomPx
      yield
        val point = PixelRect(x, y, 1, 1)
        (holes.exists(_.intersects(point)), pieces.count(_.intersects(point)))
    coverage.foreach((inHole, pieceCount) => pieceCount shouldBe (if inHole then 0 else 1))
    pieces.forall(piece => piece.widthPx > 0 && piece.heightPx > 0) shouldBe true
  }

  it should "merge full-width bands between stacked row holes into single rectangles" in {
    val rows   = (0 until 10).map(row => PixelRect(0, row * 10, 100, 9)).toList
    val pieces = PixelRect.uncoveredWithin(PixelRect(0, 0, 100, 100), rows)
    pieces.size shouldBe 10
  }

  /** Kept rows as a frame hands them in: per column, a run of abutting row bands with gaps where rows were redrawn, a
    * rail beside each column, and some rects that overlap others or reach out of the bounds.
    */
  private def keptRows(seed: Int): (PixelRect, List[PixelRect]) =
    val random  = new scala.util.Random(seed)
    val bounds  = PixelRect(0, 0, 300, 220)
    val columns = 1 + random.nextInt(3)
    val rows = (0 until columns).toList.flatMap { column =>
      val left   = 20 + column * 95
      val height = 7 + random.nextInt(4)
      (0 until 220 / height).toList
        .filter(_ => random.nextInt(5) > 0)
        .map(row => PixelRect(left, row * height, 80, height))
    }
    val rails = (0 until columns).toList.map(column => PixelRect(4 + column * 95, 0, 12, 100 + random.nextInt(140)))
    val loose =
      List.fill(random.nextInt(4))(
        PixelRect(random.nextInt(320) - 10, random.nextInt(240) - 10, 1 + random.nextInt(60), 1 + random.nextInt(40))
      )
    (bounds, random.shuffle(rows ++ rails ++ loose))

  private def coverageOf(bounds: PixelRect, pieces: List[PixelRect]): IndexedSeq[Int] =
    for
      x <- bounds.xPx until bounds.rightPx
      y <- bounds.yPx until bounds.bottomPx
    yield pieces.count(_.intersects(PixelRect(x, y, 1, 1)))

  "PixelRect.uncoveredWithin over kept rows" should "leave exactly the pixels no kept rect covers, each in one piece" in
    (1 to 40).foreach { seed =>
      val (bounds, holes) = keptRows(seed)
      val expected        = coverageOf(bounds, holes).map(covered => if covered > 0 then 0 else 1)
      withClue(s"seed $seed: ")(coverageOf(bounds, PixelRect.uncoveredWithin(bounds, holes)) shouldBe expected)
    }

  it should "give the same pieces for stacked row holes as for the runs they join into" in
    (1 to 40).foreach { seed =>
      val (bounds, holes) = keptRows(seed)
      val runs = holes
        .groupBy(rect => (rect.xPx, rect.widthPx))
        .values
        .toList
        .flatMap(_.sortBy(_.yPx).foldLeft(List.empty[PixelRect]) {
          case (above :: earlier, rect) if above.bottomPx >= rect.yPx =>
            above.copy(heightPx = math.max(above.heightPx, rect.bottomPx - above.yPx)) :: earlier
          case (joined, rect) => rect :: joined
        })
      withClue(s"seed $seed: ")(
        PixelRect.uncoveredWithin(bounds, holes).toSet shouldBe PixelRect.uncoveredWithin(bounds, runs).toSet
      )
    }

  /** Often thin, as a scrollbar's column and a row are. */
  private def side(random: scala.util.Random): Int =
    if random.nextBoolean() then 1 + random.nextInt(3) else 1 + random.nextInt(40)

  "PixelRect.coalesced" should "keep rects far apart as separate pieces" in {
    val caretRow  = PixelRect(40, 48, 600, 16)
    val statusRow = PixelRect(0, 624, 960, 16)
    PixelRect.coalesced(List(statusRow, caretRow), maxRects = 8) shouldBe List(caretRow, statusRow)
  }

  it should "merge stacked rows that share an edge into one band" in {
    val rows = (3 to 5).map(row => PixelRect(40, row * 16, 600, 16))
    PixelRect.coalesced(rows, maxRects = 8) shouldBe List(PixelRect(40, 48, 600, 48))
  }

  it should "merge a row with the line-number cell beside it" in {
    PixelRect.coalesced(List(PixelRect(40, 48, 600, 16), PixelRect(0, 48, 40, 16)), maxRects = 8) shouldBe
      List(PixelRect(0, 48, 640, 16))
  }

  it should "keep rects that meet only at a corner apart" in {
    val a = PixelRect(0, 0, 10, 10)
    val b = PixelRect(10, 10, 10, 10)
    PixelRect.coalesced(List(a, b), maxRects = 8) shouldBe List(a, b)
  }

  it should "keep merging when a merged rect reaches a third one" in {
    val left   = PixelRect(0, 0, 10, 10)
    val right  = PixelRect(20, 0, 10, 10)
    val bridge = PixelRect(5, 10, 20, 10)
    PixelRect.coalesced(List(left, right, bridge), maxRects = 8) shouldBe List(PixelRect(0, 0, 30, 20))
  }

  it should "not join a column and a row that cross into the page between them" in {
    val scrollbar = PixelRect(1482, 30, 14, 945)
    val caretRow  = PixelRect(40, 608, 1456, 17)
    val pieces    = PixelRect.coalesced(List(caretRow, scrollbar), maxRects = 8)

    pieces shouldBe List(PixelRect(1482, 30, 14, 578), caretRow, PixelRect(1482, 625, 14, 350))
  }

  it should "end where joining two pieces would cross a third that is not worth joining" in {
    val column = PixelRect(20, 0, 4, 400)
    val rows   = List(PixelRect(0, 100, 20, 16), PixelRect(24, 100, 400, 16), PixelRect(0, 116, 424, 16))
    val pieces = PixelRect.coalesced(column :: rows, maxRects = 8)
    pieces.map(_.areaPx).sum shouldBe (column :: rows).map(_.areaPx).sum - 4 * 16
  }

  it should "give pieces that share no pixel" in {
    val random = scala.util.Random(3)
    (1 to 3000).foreach { _ =>
      val rects = List.fill(2 + random.nextInt(6))(
        PixelRect(random.nextInt(40), random.nextInt(40), side(random), side(random))
      )
      val pieces = PixelRect.coalesced(rects, maxRects = 8)
      withClue(s"$rects gave $pieces: ") {
        pieces.combinations(2).exists {
          case List(one, other) => one.intersects(other)
          case _                => false
        } shouldBe false
        rects.forall(rect =>
          pieces.foldLeft(List(rect))((left, piece) => left.flatMap(_.outside(piece))).isEmpty
        ) shouldBe true
      }
    }
  }

  it should "drop empty rects" in {
    PixelRect.coalesced(List(PixelRect(0, 0, 0, 0), PixelRect(5, 5, 0, 4)), maxRects = 8) shouldBe Nil
  }

  it should "fall back to the union past the limit" in {
    val scattered = (0 until 5).map(index => PixelRect(index * 20, index * 20, 10, 10))
    PixelRect.coalesced(scattered, maxRects = 4) shouldBe List(PixelRect(0, 0, 90, 90))
  }

  it should "cover every pixel its input covers" in {
    val rects = List(
      PixelRect(0, 0, 10, 10),
      PixelRect(5, 5, 10, 10),
      PixelRect(30, 0, 5, 40),
      PixelRect(0, 30, 12, 3),
      PixelRect(12, 33, 10, 3)
    )
    val pieces = PixelRect.coalesced(rects, maxRects = 8)
    for
      x <- 0 until 40
      y <- 0 until 40
      point = PixelRect(x, y, 1, 1)
      if rects.exists(_.intersects(point))
    do pieces.exists(_.intersects(point)) shouldBe true
  }
