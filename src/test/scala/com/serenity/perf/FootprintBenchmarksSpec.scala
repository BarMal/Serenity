package com.serenity.perf

import com.serenity.testkit.HeapMeasurementTest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The figures are measured by [[FootprintChild]] in a JVM of its own, so no other suite's objects fall between a
  * build's two heap readings; this suite holds wherever it runs.
  */
class FootprintBenchmarksSpec extends AnyFlatSpec with Matchers:

  private lazy val measured: FootprintChild.Measured = FootprintChild.measured().fold(fail(_), identity)

  private def retained(name: String): Long =
    withClue(s"scenario $name: ")(measured.retained.keySet should contain(name))
    measured.retained.getOrElse(name, -1L)

  "the footprint scenarios" should "cover the editor states the app actually holds" taggedAs HeapMeasurementTest in {
    FootprintBenchmarks.scenarios.map(_.name) shouldBe List(
      "footprint.empty_editor",
      "footprint.plain_document_15k_lines",
      "footprint.rich_document",
      "footprint.after_1000_edits",
      "footprint.ten_buffers",
      "footprint.prose_frame.stable_text",
      "footprint.prose_frame.fresh_text",
      "footprint.two_runtimes.prose_frame.stable_text",
      "footprint.buffers_1_shown.code",
      "footprint.buffers_1_shown.prose",
      "footprint.buffers_20_shown.code",
      "footprint.buffers_20_shown.prose"
    )
  }

  "a rendered prose frame" should "retain more heap than the state it drew, through the caches it filled" taggedAs HeapMeasurementTest in {
    retained("footprint.prose_frame.stable_text") should be > retained("footprint.empty_editor")
  }

  it should "be dominated by the state and per-runtime caches, so process-wide cache growth stays small beside it" taggedAs HeapMeasurementTest in {
    val stable = retained("footprint.prose_frame.stable_text")
    retained("footprint.prose_frame.fresh_text") should (be > stable * 9 / 10 and be < stable * 11 / 10)
  }

  "two runtimes drawing one document" should "retain close to twice the heap of one" taggedAs HeapMeasurementTest in {
    retained("footprint.two_runtimes.prose_frame.stable_text") should be > retained(
      "footprint.prose_frame.stable_text"
    ) * 18 / 10
  }

  "a 15,000-line document" should "retain more heap than the empty editor" taggedAs HeapMeasurementTest in {
    retained("footprint.plain_document_15k_lines") should be > retained("footprint.empty_editor")
  }

  it should "retain at least the text it holds" taggedAs HeapMeasurementTest in {
    retained("footprint.plain_document_15k_lines") should be > 15_000L * 60L
  }

  "ten open buffers" should "retain more heap than one such document" taggedAs HeapMeasurementTest in {
    retained("footprint.ten_buffers") should be > retained("footprint.plain_document_15k_lines")
  }

  "a thousand edits" should "retain the edited document, not only the empty editor" taggedAs HeapMeasurementTest in {
    retained("footprint.after_1000_edits") should be > retained("footprint.plain_document_15k_lines") / 2
  }

  "a measurement" should "report no time columns and a retained value in its CSV row" taggedAs HeapMeasurementTest in {
    val fields = measured.firstRow.split(",", -1)
    fields(0) shouldBe "footprint.empty_editor"
    fields.length shouldBe 13
    fields(10).toLong should be >= 0L
    fields.drop(11).toList shouldBe List("", "")
  }

  "retainedBytes" should "see the size of a held array and ignore garbage built along the way" taggedAs HeapMeasurementTest in {
    measured.heldArrayBytes should (be >= 3_900_000L and be <= 4_400_000L)
  }

end FootprintBenchmarksSpec
