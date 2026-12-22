package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RowBandsSpec extends AnyFlatSpec with Matchers:

  "Row bands" should "span every area whose rows overlap or touch as one area across all of them" in {
    RowBands.of(List(DeviceArea(10, 0, 5, 4), DeviceArea(30, 2, 5, 4), DeviceArea(0, 6, 3, 2))).areas shouldBe
      List(DeviceArea(0, 0, 35, 8))
  }

  it should "keep runs of rows that neither overlap nor touch as bands of their own, top first" in {
    RowBands.of(List(DeviceArea(0, 20, 5, 4), DeviceArea(3, 0, 5, 4))).areas shouldBe
      List(DeviceArea(3, 0, 5, 4), DeviceArea(0, 20, 5, 4))
  }

  it should "leave out empty areas" in {
    RowBands.of(List(DeviceArea(0, 0, 0, 9), DeviceArea(4, 4, 3, 0))).areas shouldBe Nil
  }

  it should "end with the bands a plan over every area would give, whatever order the areas are added in" in {
    val random = new scala.util.Random(2489L)
    (0 until 200).foreach { _ =>
      val areas =
        List.fill(1 + random.nextInt(40))(
          DeviceArea(random.nextInt(300), random.nextInt(300), random.nextInt(20), random.nextInt(12))
        )
      areas.foldLeft(RowBands.empty)(_.add(_)).areas shouldBe RowBands.of(areas).areas
    }
  }

  it should "merge a band that joins two others into one" in {
    RowBands.empty
      .add(DeviceArea(0, 0, 4, 4))
      .add(DeviceArea(8, 10, 4, 4))
      .add(DeviceArea(2, 4, 1, 6))
      .areas shouldBe List(DeviceArea(0, 0, 12, 14))
  }
