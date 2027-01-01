package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The row of a title bar the application draws: menu titles from the left, the window's title in the middle, the
  * window's controls at the end, in one row.
  */
class TitleBarSurfaceCompositionSpec extends AnyFlatSpec with Matchers:

  private val menus   = List("File", "Edit", "View")
  private val title   = "notes.md - Serenity"
  private val onLinux = WindowControlLayout.forOs("Linux")

  private def row(
    width: Int,
    menuShown: Boolean = false,
    maximized: Boolean = false,
    controls: WindowControlLayout = onLinux,
    windowTitle: String = title,
    hovered: Option[WindowControlKind] = None
  ): ResolvedSurfaceComposition =
    TitleBarSurfaceComposition.forRow(
      TitleBarSurfaceComposition.Row(
        menuTitles = if menuShown then menus else Nil,
        openMenu = None,
        letters = Nil,
        title = windowTitle,
        controls = controls,
        maximized = maximized,
        hovered = hovered
      ),
      LayoutRect(0, 0, width, 1)
    )

  private def controlsOf(composition: ResolvedSurfaceComposition): List[(WindowControlKind, Double)] =
    composition.paintBoxes.flatMap(box =>
      box.focusId.flatMap(TitleBarSurfaceComposition.controlKindOf).map(_ -> box.rect.x)
    )

  private def titleBox(composition: ResolvedSurfaceComposition): Option[SurfacePaintBox] =
    composition.paintBoxes.find(box => box.text.contains(title))

  private def menuTitles(composition: ResolvedSurfaceComposition): List[String] =
    composition.paintBoxes.flatMap(box =>
      box.focusId.flatMap(MenuBarSurfaceComposition.titleIndexOf).flatMap(menus.lift)
    )

  "A drawn title bar" should "put the window's controls at the row's end, each its own width, in the OS's order" in {
    val controlWidth = TitleBarSurfaceComposition.ControlCells.toDouble
    controlsOf(row(100)) shouldBe List(
      WindowControlKind.Minimize -> (100 - 3 * controlWidth),
      WindowControlKind.Maximize -> (100 - 2 * controlWidth),
      WindowControlKind.Close    -> (100 - controlWidth)
    )
  }

  it should "show Restore in place of Maximize while the window is maximised" in {
    controlsOf(row(100, maximized = true)).map(_._1) shouldBe
      List(WindowControlKind.Minimize, WindowControlKind.Restore, WindowControlKind.Close)
  }

  it should "centre the window's title in the row, as text nobody can focus" in {
    val shown = titleBox(row(100)).getOrElse(fail("no title"))
    shown.rect.x shouldBe ((100 - title.length) / 2).toDouble
    shown.focusId shouldBe None
  }

  it should "show the menu titles from the row's start, beside the title, when the menu bar is shown" in {
    val composition = row(100, menuShown = true)
    menuTitles(composition) shouldBe menus
    titleBox(composition) should not be empty
  }

  it should "leave the title out where it would overlap the menu titles" in {
    val composition = row(44, menuShown = true)
    menuTitles(composition) shouldBe menus
    titleBox(composition) shouldBe empty
  }

  it should "leave the title out where it would overlap the controls" in
    (titleBox(row(title.length + 4)) shouldBe empty)

  it should "keep every control focusable and named, after the menu titles in focus order" in {
    val composition = row(100, menuShown = true)
    composition.hitRegions.map(_.semanticLabel).takeRight(3) shouldBe List("Minimize", "Maximize", "Close")
    composition.focusOrder.takeRight(3).flatMap(TitleBarSurfaceComposition.controlKindOf) shouldBe
      List(WindowControlKind.Minimize, WindowControlKind.Maximize, WindowControlKind.Close)
  }

  it should "put the controls first and the menu titles after them where the OS puts its controls on the left" in {
    val composition  = row(100, menuShown = true, controls = WindowControlLayout.forOs("Mac OS X"))
    val controlWidth = TitleBarSurfaceComposition.ControlCells.toDouble
    controlsOf(composition) shouldBe List(
      WindowControlKind.Close    -> 0.0,
      WindowControlKind.Minimize -> controlWidth,
      WindowControlKind.Maximize -> 2 * controlWidth
    )
    composition.paintBoxes
      .find(_.focusId.flatMap(MenuBarSurfaceComposition.titleIndexOf).contains(0))
      .map(_.rect.x) shouldBe Some(3 * controlWidth)
  }

  it should "draw no title for a window with none" in
    (row(100, windowTitle = "").paintBoxes.count(_.kind == SurfacePaintKind.Text) shouldBe 0)

  it should "mark the control under the pointer, and only that one" in {
    val marked = row(100, hovered = Some(WindowControlKind.Close)).paintBoxes.filter(_.selected)
    marked.flatMap(_.focusId.flatMap(TitleBarSurfaceComposition.controlKindOf)) shouldBe List(WindowControlKind.Close)
  }
