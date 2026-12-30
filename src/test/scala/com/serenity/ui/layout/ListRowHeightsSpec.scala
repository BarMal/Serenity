package com.serenity.ui.layout

import com.serenity.command.CommandRunner
import com.serenity.config.{InterfaceDensity, ListRowShape, ListRows}
import com.serenity.state.models.SurfaceContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ListRowHeightsSpec extends AnyFlatSpec with Matchers:

  "ListRows" should "read and write the ui.list_rows keys" in {
    ListRows.values.map(_.configKey).toList shouldBe List("auto", "two-line", "one-line")
    ListRows.values.foreach(rows => ListRows.fromConfigKey(rows.configKey) shouldBe Some(rows))
    ListRows.fromConfigKey(" Two-Line ") shouldBe Some(ListRows.TwoLine)
    ListRows.fromConfigKey("three-line") shouldBe None
  }

  "ListRowShape.forSetting" should "make auto two-line at Comfortable and Spacious and one-line at Compact" in {
    ListRowShape.forSetting(ListRows.Auto, InterfaceDensity.Compact) shouldBe ListRowShape.OneLine
    ListRowShape.forSetting(ListRows.Auto, InterfaceDensity.Comfortable) shouldBe ListRowShape.TwoLine
    ListRowShape.forSetting(ListRows.Auto, InterfaceDensity.Spacious) shouldBe ListRowShape.TwoLine
  }

  it should "keep an explicit shape at every density" in
    InterfaceDensity.values.foreach { density =>
      ListRowShape.forSetting(ListRows.TwoLine, density) shouldBe ListRowShape.TwoLine
      ListRowShape.forSetting(ListRows.OneLine, density) shouldBe ListRowShape.OneLine
    }

  "SurfaceFrameLayout.listRowTargetRows" should "keep one-line rows at today's 1 / 2 / 2 cells" in {
    SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Compact) shouldBe 1
    SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Comfortable) shouldBe 2
    SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Spacious) shouldBe 2
  }

  it should "make two-line rows 2 cells at every density" in
    InterfaceDensity.values.foreach(density =>
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.TwoLine, density) shouldBe 2
    )

  "SurfaceFrameLayout.itemTargetRowsFor" should "size command runner items by their list row shape" in {
    val palette = SurfaceContent.CommandPalette(CommandRunner.empty)

    SurfaceFrameLayout.itemTargetRowsFor(palette, InterfaceDensity.Compact, ListRows.Auto) shouldBe 1
    SurfaceFrameLayout.itemTargetRowsFor(palette, InterfaceDensity.Compact, ListRows.TwoLine) shouldBe 2
    SurfaceFrameLayout.itemTargetRowsFor(palette, InterfaceDensity.Comfortable, ListRows.Auto) shouldBe 2
    SurfaceFrameLayout.itemTargetRowsFor(palette, InterfaceDensity.Spacious, ListRows.OneLine) shouldBe 2
  }

  it should "leave surfaces that are not lists unaffected by the setting" in
    InterfaceDensity.values.foreach { density =>
      ListRows.values.foreach { rows =>
        SurfaceFrameLayout.itemTargetRowsFor(SurfaceContent.QuickInfo("hint"), density, rows) shouldBe 1
      }
    }
