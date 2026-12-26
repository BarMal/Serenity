package com.serenity.ui.renderer

import com.serenity.ui.layout.PixelRect
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The kept-row joins and the rows looked at beside a repainted region give what they gave before they stopped
  * allocating per rect (the ereader Perf Nightly reds): the references below are the earlier implementations, run over
  * generated frames of kept rows, chrome and repainted regions.
  */
class KeptRectJoinEquivalenceSpec extends AnyFlatSpec with Matchers:

  private val Seeds = 0 until 60

  /** `PreservedPixels.joinedRows` before it shared [[PixelRect.joinedColumnRuns]]. */
  private def referenceJoinedRows(rects: List[PixelRect]): List[PixelRect] =
    rects
      .groupBy(rect => (rect.xPx, rect.widthPx))
      .values
      .flatMap(_.sortBy(_.yPx).foldLeft(List.empty[PixelRect]) {
        case (above :: earlier, rect) if above.yPx + above.heightPx >= rect.yPx =>
          above.copy(heightPx = math.max(above.heightPx, rect.yPx + rect.heightPx - above.yPx)) :: earlier
        case (joined, rect) => rect :: joined
      })
      .toList

  /** `PaneRowInk.beside` before it stopped boxing the rows it scans. */
  private def referenceBeside(bands: Vector[PixelRect], reachPx: Double)(region: PixelRect): Iterable[Int] =
    val under = bands.indices.filter(row => PaneRowInk.sharesColumn(bands(row), region))
    val above = under.findLast(bands(_).bottomPx <= region.yPx)
    val below = under.find(bands(_).yPx >= region.bottomPx)
    under.filter(row =>
      above.contains(row) || below.contains(row) ||
        (bands(row).yPx - reachPx < region.bottomPx && bands(row).bottomPx + reachPx > region.yPx)
    )

  /** Rows of one or two columns, some kept and repeated, with chrome rects of other widths and some that overlap. */
  private def keptRects(seed: Int): List[PixelRect] =
    val random  = new scala.util.Random(seed)
    val columns = if random.nextBoolean() then List((0, 900)) else List((0, 440), (460, 440))
    val rows = columns.flatMap { (left, width) =>
      Iterator
        .iterate(random.nextInt(30))(_ + 14 + random.nextInt(8))
        .takeWhile(_ < 900)
        .filter(_ => random.nextInt(4) > 0)
        .map(top => PixelRect(left, top, width, 18 + random.nextInt(3)))
        .toList
    }
    val chrome = List.fill(random.nextInt(6))(
      PixelRect(random.nextInt(800), random.nextInt(880), 1 + random.nextInt(200), 1 + random.nextInt(40))
    )
    random.shuffle(rows ++ chrome ++ rows.filter(_ => random.nextInt(5) == 0))

  private def bandsOf(seed: Int): Vector[PixelRect] =
    val random = new scala.util.Random(seed * 31 + 7)
    val left   = (0 until 30).map(row => PixelRect(0, 10 + row * 20, 440, 18))
    val right  = if random.nextBoolean() then (0 until 30).map(row => PixelRect(460, 10 + row * 20, 440, 18)) else Nil
    (left ++ right).toVector

  private def regionsOf(seed: Int): List[PixelRect] =
    val random = new scala.util.Random(seed * 17 + 3)
    List.fill(1 + random.nextInt(5))(
      PixelRect(random.nextInt(860), random.nextInt(620), 1 + random.nextInt(500), 1 + random.nextInt(40))
    )

  "The joined kept rows" should "be the rects the earlier join gave, for every generated frame" in
    Seeds.foreach { seed =>
      val rects = keptRects(seed)
      withClue(s"seed $seed: ")(PreservedPixels.joinedRows(rects).toSet shouldBe referenceJoinedRows(rects).toSet)
    }

  "PixelRect.joinedColumnRuns" should "join each stack of one x and width that overlaps or abuts, and nothing else" in
    Seeds.foreach { seed =>
      val rects = keptRects(seed)
      withClue(s"seed $seed: ")(
        PixelRect.joinedColumnRuns(rects.toArray).toSet shouldBe referenceJoinedRows(rects).toSet
      )
    }

  it should "leave fewer than two rects as they are" in {
    PixelRect.joinedColumnRuns(Array.empty[PixelRect]) shouldBe empty
    PixelRect.joinedColumnRuns(Array(PixelRect(1, 2, 3, 4))).toList shouldBe List(PixelRect(1, 2, 3, 4))
  }

  "The rows looked at beside repainted regions" should "be those the earlier scan gave, for every generated frame" in
    Seeds.foreach { seed =>
      val bands   = bandsOf(seed)
      val regions = regionsOf(seed)
      val reachPx = (seed % 4) * 6.0
      val ink     = PaneRowInk(bands, _ => None, reachPx)
      withClue(s"seed $seed: ")(
        ink.candidates(Set.empty, regions) shouldBe regions.flatMap(referenceBeside(bands, reachPx)).toSet
      )
    }
