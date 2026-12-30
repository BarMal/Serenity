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

  "SurfaceFrameLayout.listRowTargetRows" should "keep one-line rows at today's 1 / 2 / 2 cells, on pixels and grids alike" in
    List(false, true).foreach { cellGrid =>
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Compact, cellGrid) shouldBe 1
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Comfortable, cellGrid) shouldBe 2
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.OneLine, InterfaceDensity.Spacious, cellGrid) shouldBe 2
    }

  it should "make two-line rows 3 cells on a surface that draws in pixels, at every density" in
    InterfaceDensity.values.foreach(density =>
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.TwoLine, density, cellGrid = false) shouldBe 3
    )

  it should "keep two-line rows at 2 cells on a cell grid, which has no sub-cell padding to give them" in
    InterfaceDensity.values.foreach(density =>
      SurfaceFrameLayout.listRowTargetRows(ListRowShape.TwoLine, density, cellGrid = true) shouldBe 2
    )

  "SurfaceFrameLayout.itemTargetRowsFor" should "size command runner items by their list row shape" in {
    val palette = SurfaceContent.CommandPalette(CommandRunner.empty)

    SurfaceFrameLayout.itemTargetRowsFor(palette, InterfaceDensity.Compact, ListRows.Auto, cellGrid = false) shouldBe 1
    SurfaceFrameLayout.itemTargetRowsFor(
      palette,
      InterfaceDensity.Compact,
      ListRows.TwoLine,
      cellGrid = false
    ) shouldBe 3
    SurfaceFrameLayout.itemTargetRowsFor(
      palette,
      InterfaceDensity.Comfortable,
      ListRows.Auto,
      cellGrid = false
    ) shouldBe 3
    SurfaceFrameLayout.itemTargetRowsFor(
      palette,
      InterfaceDensity.Spacious,
      ListRows.OneLine,
      cellGrid = false
    ) shouldBe 2
    SurfaceFrameLayout.itemTargetRowsFor(
      palette,
      InterfaceDensity.Comfortable,
      ListRows.Auto,
      cellGrid = true
    ) shouldBe 2
  }

  it should "leave surfaces that are not lists unaffected by the setting" in
    InterfaceDensity.values.foreach { density =>
      ListRows.values.foreach { rows =>
        List(false, true).foreach { cellGrid =>
          SurfaceFrameLayout.itemTargetRowsFor(SurfaceContent.QuickInfo("hint"), density, rows, cellGrid) shouldBe 1
        }
      }
    }
