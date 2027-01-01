package com.serenity.ui.layout

import com.serenity.command.{Command, CommandIntent, FileIntent}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Coverage for `ContextMenuSurfaceComposition` (issue #819, slice 2): the editor's right-click context menu resolved
  * into one paint/hit-test/focus plan, the same way `ModalSurfaceComposition` already does for blocking workflows. Both
  * painting and hit-testing are derived from the same `SurfaceFrameLayout.contentRowSlotsFor` row positions the
  * pre-migration renderer/hit-tester separately called, so the two can never disagree about where a row sits.
  */
class ContextMenuSurfaceCompositionSpec extends AnyFlatSpec with Matchers:

  private val save = Command.typed("save", "Save file", CommandIntent.File(FileIntent.SaveCurrentFile), label = "Save")
  private val cut  = Command.typed("cut", "Cut", CommandIntent.Edit(com.serenity.command.EditIntent.Cut), label = "Cut")
  private val copyIt =
    Command.typed("copy", "Copy", CommandIntent.Edit(com.serenity.command.EditIntent.Copy), label = "Copy")

  private def menu(items: List[Command], selectedIndex: Int = 0): ContextMenu =
    ContextMenu(
      title = "editor",
      targetFocus = Focus.EditorPane(PaneId(0)),
      items = items.map(c => ContextMenuItem.running(c.name, c.label, c)),
      selectedIndex = selectedIndex
    )

  "forMenu" should "paint a row for each item and nothing else, its title being for assistive technology" in {
    val resolved = ContextMenuSurfaceComposition.forMenu(menu(List(save, cut)), LayoutRect(0, 0, 28, 8))

    resolved.paintBoxes.map(_.kind).distinct shouldBe List(SurfacePaintKind.ActionItem)
    resolved.paintBoxes.flatMap(_.text) shouldBe List("Save", "Cut")
  }

  it should "paint one selectable ActionItem box per menu item, addressed and labelled by item index" in {
    val resolved =
      ContextMenuSurfaceComposition.forMenu(menu(List(save, cut, copyIt), selectedIndex = 1), LayoutRect(0, 0, 28, 8))

    val itemBoxes = resolved.paintBoxes.filter(_.kind == SurfacePaintKind.ActionItem)
    itemBoxes.map(_.text) shouldBe List(Some("Save"), Some("Cut"), Some("Copy"))
    itemBoxes.map(_.focusId) shouldBe List(
      Some(SurfaceFocusId("context-menu-item-0")),
      Some(SurfaceFocusId("context-menu-item-1")),
      Some(SurfaceFocusId("context-menu-item-2"))
    )
    itemBoxes.map(_.actionId) shouldBe List(
      Some(SurfaceActionId("context-menu-item-0")),
      Some(SurfaceActionId("context-menu-item-1")),
      Some(SurfaceActionId("context-menu-item-2"))
    )
    itemBoxes.map(_.selected) shouldBe List(false, true, false)
  }

  it should "say there is more only where the items do not all fit, and paint nothing for an empty menu" in {
    val three = menu(List(save, cut, copyIt))
    val whole = ContextMenuSurfaceComposition.forMenu(three, LayoutRect(0, 0, 28, 5))
    val short = ContextMenuSurfaceComposition.forMenu(menu(List.fill(6)(save)), LayoutRect(0, 0, 28, 6))
    val empty = ContextMenuSurfaceComposition.forMenu(three.copy(items = Nil), LayoutRect(0, 0, 28, 8))

    whole.paintBoxes.filter(_.kind == SurfacePaintKind.Text) shouldBe Nil
    val more = short.paintBoxes.filter(_.kind == SurfacePaintKind.Text)
    more.flatMap(_.text) shouldBe List("▾")
    more.map(_.actionId) shouldBe List(None)
    empty.paintBoxes shouldBe Nil
  }

  it should "resolve hitAt to the exact item clicked, matching what was painted" in {
    val resolved = ContextMenuSurfaceComposition.forMenu(menu(List(save, cut, copyIt)), LayoutRect(0, 0, 28, 8))

    val itemBox = resolved.paintBoxes.find(_.text.contains("Cut")).get
    val hit     = resolved.hitAt(itemBox.rect.x, itemBox.rect.y)

    hit.map(_.focusId) shouldBe Some(SurfaceFocusId("context-menu-item-1"))
    hit.flatMap(_.actionId) shouldBe Some(SurfaceActionId("context-menu-item-1"))
    hit.map(_.semanticLabel) shouldBe Some("Cut")
  }

  it should "expose a focus order matching on-screen item order" in {
    val resolved = ContextMenuSurfaceComposition.forMenu(menu(List(save, cut, copyIt)), LayoutRect(0, 0, 28, 8))

    resolved.focusOrder shouldBe List(
      SurfaceFocusId("context-menu-item-0"),
      SurfaceFocusId("context-menu-item-1"),
      SurfaceFocusId("context-menu-item-2")
    )
  }

  it should "windows a menu taller than its frame, keeping the selected item visible and its index absolute" in {
    val items = (0 until 10)
      .map(i =>
        Command
          .typed(s"cmd-$i", s"Item $i", CommandIntent.Edit(com.serenity.command.EditIntent.Copy), label = s"Item $i")
      )
      .toList
    val resolved = ContextMenuSurfaceComposition.forMenu(menu(items, selectedIndex = 9), LayoutRect(0, 0, 28, 8))

    val itemBoxes = resolved.paintBoxes.filter(_.kind == SurfacePaintKind.ActionItem)
    itemBoxes.map(_.text) should contain(Some("Item 9"))
    itemBoxes.find(_.selected).flatMap(_.text) shouldBe Some("Item 9")
    itemBoxes.find(_.selected).flatMap(_.focusId) shouldBe Some(SurfaceFocusId("context-menu-item-9"))
  }

  it should "leave a genuine, un-hittable gap row between items at non-default itemTargetRows/itemGapRows, matching what the pre-migration hit-tester expected" in {
    val resolved = ContextMenuSurfaceComposition.forMenu(
      menu(List(save, cut, copyIt)),
      LayoutRect(0, 0, 28, 10),
      itemGapRows = 1.0,
      itemTargetRows = 2
    )

    val itemBoxes  = resolved.paintBoxes.filter(_.kind == SurfacePaintKind.ActionItem)
    val firstRowY  = itemBoxes.headOption.map(_.rect.y).getOrElse(fail("expected a first item row"))
    val secondRowY = itemBoxes.lift(1).map(_.rect.y).getOrElse(fail("expected a second item row"))

    // itemHeight = itemTargetRows(2) + itemGapRows(1) = 3: the row directly between two item rows is a real gap,
    // not a third item -- hitAt there must resolve to nothing, matching `isContextMenuItemGap`'s contract.
    secondRowY - firstRowY shouldBe 3.0
    resolved.hitAt(itemBoxes.head.rect.x, firstRowY + 1) shouldBe None
  }

  // `SurfaceFrameLayout.frameHeightForItemRows` is the exact call `FloatingSurfaceLayout`'s `ContextMenu` case makes
  // today (`itemRows = menu.items.length`, no header and no footer, default border
  // cells) -- asserting against it directly, rather than hand-derived numbers, proves `frameHeight` behavior-preserving
  // for every item count/gap/target-row combination that migration touches.
  "frameHeight" should "match SurfaceFrameLayout.frameHeightForItemRows for a populated menu" in {
    val populated = menu(List(save, cut, copyIt))
    for
      itemGapRows    <- List(0.0, 1.0, 2.0)
      itemTargetRows <- List(1, 2, 3)
    do
      val expected = SurfaceFrameLayout.frameHeightForItemRows(
        itemRows = populated.items.length,
        hasHeader = false,
        hasFooter = false,
        borderCells = SurfaceFrameLayout.DefaultBorderCells,
        itemGapRows = itemGapRows,
        itemTargetRows = itemTargetRows
      )

      ContextMenuSurfaceComposition.frameHeight(populated, itemGapRows, itemTargetRows) shouldBe expected
    end for
  }

  it should "be the border alone for an empty menu, matching frameHeightForItemRows" in {
    val empty = ContextMenu(title = "empty", targetFocus = Focus.EditorPane(PaneId(0)), items = Nil)

    val expected = SurfaceFrameLayout.frameHeightForItemRows(
      itemRows = 0,
      hasHeader = false,
      hasFooter = false,
      borderCells = SurfaceFrameLayout.DefaultBorderCells
    )

    ContextMenuSurfaceComposition.frameHeight(empty) shouldBe expected
  }

  it should "default itemGapRows/itemTargetRows the same way forMenu does" in {
    val populated = menu(List(save, cut, copyIt))

    ContextMenuSurfaceComposition.frameHeight(populated) shouldBe
      ContextMenuSurfaceComposition.frameHeight(populated, itemGapRows = 0.0, itemTargetRows = 1)
  }

  "A menu in groups" should "mark the row above which each later group begins, and change nothing else" in {
    val flat    = menu(List(save, cut, copyIt))
    val grouped = flat.copy(items = flat.items.map(item => item.copy(startsGroup = item.id == "cut")))
    val rect    = LayoutRect(0, 0, 28, 8)

    val plain    = ContextMenuSurfaceComposition.forMenu(flat, rect)
    val resolved = ContextMenuSurfaceComposition.forMenu(grouped, rect)

    resolved.paintBoxes.filter(_.dividerAbove).map(_.text) shouldBe List(Some("Cut"))
    resolved.hitRegions shouldBe plain.hitRegions
    resolved.paintBoxes.map(_.copy(dividerAbove = false)) shouldBe plain.paintBoxes
    ContextMenuSurfaceComposition.frameHeight(grouped) shouldBe ContextMenuSurfaceComposition.frameHeight(flat)
  }

  it should "leave out the divider of a group that begins at the first row shown" in {
    val many    = menu(List.fill(12)(save), selectedIndex = 11)
    val grouped = many.copy(items = many.items.map(_.copy(startsGroup = true)))
    val shown = ContextMenuSurfaceComposition
      .forMenu(grouped, LayoutRect(0, 0, 28, 8))
      .paintBoxes
      .filter(_.kind == SurfacePaintKind.ActionItem)

    shown.size should be > 1
    shown.map(_.dividerAbove) shouldBe false :: List.fill(shown.size - 1)(true)
  }

  private def itemBoxes(items: List[ContextMenuItem]) =
    ContextMenuSurfaceComposition
      .forMenu(ContextMenu("Edit", Focus.EditorPane(PaneId(0)), items), LayoutRect(0, 0, 40, 10))
      .paintBoxes
      .filter(_.kind == SurfacePaintKind.ActionItem)

  "A menu item with a key" should "show its label on the left and the key on the right, muted" in {
    val box = itemBoxes(List(ContextMenuItem.running("save", "Save", save).copy(accelerator = Some("Ctrl+S")))).head
    box.layout shouldBe SurfacePaintLayout.Split
    box.segments.map(segment => (segment.text, segment.tone)) shouldBe
      List("Save" -> OverlayTone.Normal, "Ctrl+S" -> OverlayTone.Muted)
  }

  "A disabled menu item" should "be muted, its key too" in {
    val plain = itemBoxes(List(ContextMenuItem.running("save", "Save", save).copy(enabled = false))).head
    plain.tone shouldBe OverlayTone.Muted
    val keyed =
      itemBoxes(List(ContextMenuItem.running("save", "Save", save).copy(enabled = false, accelerator = Some("Ctrl+S"))))
    keyed.head.segments.map(_.tone).distinct shouldBe List(OverlayTone.Muted)
  }

  "A menu with an item that is on or off" should "keep a column for the check mark, so every label lines up" in {
    val boxes = itemBoxes(
      List(
        ContextMenuItem.running("wrap", "Word wrap", save).copy(checked = Some(true)),
        ContextMenuItem.running("numbers", "Line numbers", save).copy(checked = Some(false)),
        ContextMenuItem.running("save", "Save", save)
      )
    )
    boxes.flatMap(_.text) shouldBe List("✓ Word wrap", "  Line numbers", "  Save")
  }

  "A menu with no item that is on or off" should "keep no check column" in {
    itemBoxes(List(ContextMenuItem.running("save", "Save", save))).flatMap(_.text) shouldBe List("Save")
  }

  "A menu's width" should "fit the widest label with its key, the check column and a gap between them" in {
    val items = List(
      ContextMenuItem.running("wrap", "Word wrap", save).copy(checked = Some(true), accelerator = Some("Alt+Z"))
    )
    ContextMenuSurfaceComposition.preferredWidth(ContextMenu("E", Focus.EditorPane(PaneId(0)), items)) shouldBe
      2 + "Word wrap".length + 2 + "Alt+Z".length + 2
  }

  "A menu bar item with a letter" should "underline it in its label, beside its key" in {
    val box = itemBoxes(
      List(ContextMenuItem.running("save", "Save", save).copy(accelerator = Some("Ctrl+S"), mnemonic = Some(0)))
    ).head
    box.segments.map(segment => (segment.text, segment.mnemonic)) shouldBe List("Save" -> Some(0), "Ctrl+S" -> None)
  }

  it should "underline it with no key, as one segment in the label's tone, highlighted as the only item" in {
    val box =
      itemBoxes(List(ContextMenuItem.running("save", "Save", save).copy(enabled = false, mnemonic = Some(2)))).head
    box.segments shouldBe List(OverlaySegment("Save", selected = true, tone = OverlayTone.Muted, mnemonic = Some(2)))
  }

  it should "count the check column before its label" in {
    val boxes = itemBoxes(
      List(
        ContextMenuItem.running("wrap", "Word wrap", save).copy(checked = Some(true), mnemonic = Some(0)),
        ContextMenuItem.running("save", "Save", save).copy(mnemonic = Some(1))
      )
    )
    boxes.map(_.segments.map(_.mnemonic)) shouldBe List(List(Some(2)), List(Some(3)))
  }

  "A menu item with no letter" should "paint as before, with no segments of its own" in {
    itemBoxes(List(ContextMenuItem.running("save", "Save", save))).head.segments shouldBe Nil
  }

  "A submenu row" should "show an arrow on the right where a key would go, muted" in {
    val box = itemBoxes(List(ContextMenuItem("session", "Session", ContextMenuAction.Open(Nil)))).head
    box.layout shouldBe SurfacePaintLayout.Split
    box.segments.map(segment => (segment.text, segment.tone)) shouldBe
      List("Session" -> OverlayTone.Normal, ContextMenuSurfaceComposition.SubmenuArrow -> OverlayTone.Muted)
  }

  it should "count its arrow in the menu's width" in {
    val items = List(ContextMenuItem("session", "Session", ContextMenuAction.Open(Nil)))
    ContextMenuSurfaceComposition.preferredWidth(ContextMenu("E", Focus.EditorPane(PaneId(0)), items)) shouldBe
      "Session".length + 2 + 1 + 2
  }
