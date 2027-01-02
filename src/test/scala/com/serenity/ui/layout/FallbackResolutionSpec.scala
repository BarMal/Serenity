package com.serenity.ui.layout

import scala.util.Random

import com.serenity.testkit.TestFontSpecs
import com.serenity.text.AllocationProbe
import com.serenity.text.fallback.{FallbackRun, FontSlot}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.TextCaretMeasurement.{ColumnFontRun, LineFontResolver}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FallbackResolutionSpec extends AnyFlatSpec with Matchers:

  private val base     = TestFontSpecs.logical("Serif", 14f)
  private val fonts    = Vector(10f, 14f, 18f).map(TestFontSpecs.logical("Serif", _))
  private val fallback = FontFallback(Vector("Noto Sans"), Some("Noto Emoji"))

  /** What each column is drawn in, looked for among all of the runs. */
  private def expected(resolver: LineFontResolver, itemised: Vector[FallbackRun], firstColumn: Int) =
    val fallbackRuns = itemised
      .filter(_.slot != FontSlot.Primary)
      .map(run => run.copy(from = run.from + firstColumn, until = run.until + firstColumn))
    val cuts = (resolver.runs.flatMap(run => Vector(run.startColumn, run.endColumn)) ++
      fallbackRuns.flatMap(run => Vector(run.from, run.until))).distinct.sorted
    cuts.zip(cuts.drop(1)).flatMap { (from, until) =>
      val original = resolver.runs.find(run => from >= run.startColumn && from < run.endColumn)
      fallbackRuns.find(run => from >= run.from && from < run.until) match
        case None => original.map(_.copy(startColumn = from, endColumn = until))
        case Some(FallbackRun(_, _, slot)) =>
          val drawnIn = fallback.specFor(slot, original.fold(base)(_.font))
          Some(ColumnFontRun(from, until, drawnIn, original.exists(_.hidden), slot))
    }

  private def itemisedLine(random: Random): Vector[FallbackRun] =
    val edges = (0 +: Vector.fill(random.nextInt(12))(random.nextInt(60)) :+ 60).distinct.sorted
    edges.zip(edges.drop(1)).map((from, until) => FallbackRun(from, until, FontSlot(random.nextInt(4))))

  private def styledRuns(random: Random): Vector[ColumnFontRun] =
    val edges = Vector.fill(2 * random.nextInt(5))(random.nextInt(70))
    val runs = edges.grouped(2).toVector.collect {
      case Vector(a, b) =>
        ColumnFontRun(a.min(b), a.max(b), fonts(random.nextInt(3)), hidden = random.nextInt(4) == 0)
    }
    if random.nextBoolean() then runs
    else
      val sorted = edges.sorted
      runs.zip(sorted.grouped(2)).collect { case (run, Vector(a, b)) => run.copy(startColumn = a, endColumn = b) }

  "A line with fallback runs" should "draw each column as a search of all its runs says, whatever its own runs are" in {
    val random = Random(7)
    (1 to 2000).foreach { line =>
      val resolver    = LineFontResolver(base, styledRuns(random))
      val itemised    = itemisedLine(random)
      val firstColumn = random.nextInt(3) * 5
      withClue(s"line $line, $itemised over ${resolver.runs}: ") {
        val resolved = FallbackResolution(resolver, itemised, firstColumn, fallback)
        if itemised.forall(_.slot == FontSlot.Primary) then resolved should be theSameInstanceAs resolver
        else resolved.runs shouldBe expected(resolver, itemised, firstColumn)
      }
    }
  }

  private def alternating(runs: Int): Vector[FallbackRun] =
    Vector.tabulate(runs)(index => FallbackRun(index * 2, index * 2 + 2, FontSlot(if index % 2 == 0 then 0 else 2)))

  private val MostBytesPerRun = 80L

  for runs <- List(40, 400) do
    s"A line of $runs runs" should s"cost no more than $MostBytesPerRun bytes a run" in {
      val resolver = LineFontResolver(base, Vector.empty)
      val itemised = alternating(runs)
      AllocationProbe.allocatedBytes(FallbackResolution(resolver, itemised, 0, fallback)).foreach { bytes =>
        info(s"${bytes / runs} bytes a run")
        bytes / runs should be <= MostBytesPerRun
      }
    }

  "Finding the fonts of a whole line" should s"cost no more than $MostBytesPerRun bytes a run" in {
    val resolver = FallbackResolution(LineFontResolver(base, Vector.empty), alternating(400), 0, fallback)
    AllocationProbe.allocatedBytes(resolver.fontRuns(0, 800)).foreach { bytes =>
      info(s"${bytes / 400} bytes a run")
      bytes / 400 should be <= MostBytesPerRun
    }
  }
