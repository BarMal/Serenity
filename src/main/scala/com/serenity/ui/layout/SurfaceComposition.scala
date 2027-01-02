package com.serenity.ui.layout

import com.serenity.config.ListRowShape
import com.serenity.state.models.FindOption
import com.serenity.ui.renderer.FontSpec

/** Stable keyboard-focus identity for an interactive surface primitive. */
final case class SurfaceFocusId(value: String)

/** Stable action identity for a selectable surface item. */
final case class SurfaceActionId(value: String)

/** What clicking a surface item does, carried as data so the reducer that handles it matches a case instead of parsing
  * an id string back apart.
  */
enum SurfaceAction:
  case SelectFindResult(index: Int)
  case ToggleFindOption(option: FindOption)

/** Device-independent intrinsic size produced by the pure surface layout pass. */
final case class SurfaceIntrinsicSize(width: Double, height: Double)

/** Immutable text metrics used to resolve proportional surface content in logical pixels, measured by the owner of
  * `memos`.
  */
final private[serenity] case class SurfaceCompositionMetrics(font: FontSpec, lineHeightPx: Double, memos: LayoutMemos):

  /** Measure text with the same proportional shaping helper used by editor and overlay rendering. */
  def textWidth(text: String): Double =
    TextLayoutSnapshot.caretXsForText(text, font, memos).lastOption.getOrElse(0.0f).toDouble

private[serenity] object SurfaceCompositionMetrics:

  /** Build immutable composition metrics from a UI font, its line box as the owner of `memos` measures it. */
  def fromFont(font: FontSpec, memos: LayoutMemos): SurfaceCompositionMetrics =
    SurfaceCompositionMetrics(font, TextLayoutSnapshot.cellMetricsOf(font, memos).lineHeight.max(1).toDouble, memos)

/** Paint operation emitted by the declarative surface layout. */
enum SurfacePaintKind:
  case Text
  case Spacer
  case TextInput
  case ActionItem
  case Heading
  // Chrome rows a generic, non-bespoke composition (`RowsSurfaceComposition`, issue #1683) tags distinctly from a
  // plain `Text` item row, mirroring `Heading`'s existing role for a header row.
  case Footer
  case KeyHint

/** Layout strategy for text carried by a composed paint box. */
enum SurfacePaintLayout:
  case Plain
  case Split
  case Inline
  case Columns
  // Multiple child boxes in one row, each carrying its own `allocatedWidth` on its `SurfacePaintBox.segments` entry,
  // with an inter-segment `│` glyph drawn where `trailingSeparator` is set -- owned by the gap between segments, not
  // by either one. Mirrors `OverlayRowLayout.Distributed` (issue #819 prep).
  case Distributed
  case List(shape: ListRowShape, parts: ListRowParts)

/** One clipped paint box. Interactive boxes carry the same identity and rectangle as their hit region. */
final case class SurfacePaintBox(
    kind: SurfacePaintKind,
    rect: LogicalPixelRect,
    text: Option[String] = None,
    focusId: Option[SurfaceFocusId] = None,
    actionId: Option[SurfaceActionId] = None,
    semanticLabel: Option[String] = None,
    selected: Boolean = false,
    cursorOffset: Option[Int] = None,
    segments: List[OverlaySegment] = Nil,
    layout: SurfacePaintLayout = SurfacePaintLayout.Plain,
    tone: OverlayTone = OverlayTone.Normal,
    action: Option[SurfaceAction] = None,
    // Set for a frame only, on the box whose text holds what an input method is composing (#2349).
    preedit: Option[ShownPreedit] = None,
    dividerAbove: Boolean = false,
    // Drawn in bold, as a list's section heading is, so it reads as a heading rather than a line of the row above.
    bold: Boolean = false,
    // An inline completion's untyped rest, which the painter draws muted right after this box's text and cuts with an
    // ellipsis at its edge. Not part of the field's text, so it is left out of what the field says it holds, and it
    // gives way to input-method text being composed.
    completion: Option[String] = None,
    // A field's label, its first segment, is drawn muted in a column this wide, and what is typed starts after it.
    labelCells: Option[Int] = None,
    // Part of the field typing goes to, which is filled more quietly than a choice that is picked.
    fieldInUse: Boolean = false,
    // Goes on with the line above it: a message that wraps.
    continuesLine: Boolean = false
)

/** One semantic pointer target emitted from the same box used for painting. */
final case class SurfaceHitRegion(
    rect: LogicalPixelRect,
    focusId: SurfaceFocusId,
    actionId: Option[SurfaceActionId],
    semanticLabel: String,
    action: Option[SurfaceAction] = None
)

/** Pure, immutable surface layout output shared by rendering, focus traversal, and pointer hit testing. */
final case class ResolvedSurfaceComposition(
    bounds: LogicalPixelRect,
    intrinsicSize: SurfaceIntrinsicSize,
    paintBoxes: List[SurfacePaintBox],
    hitRegions: List[SurfaceHitRegion],
    focusOrder: List[SurfaceFocusId],
    // Set by `RowsSurfaceComposition.forResolved` and by `RowCompositionSupport.planWithRowHits` (issue #1683).
    // `RowsSurfaceComposition.contentRowSlots` recovers row slots by assuming every non-chrome paint box is a plain
    // `Item` at the exact `SurfaceFrameLayout.contentRowSlotsFor` position -- true for both of those (the generic
    // adapter and the flat per-row panel compositions built on `RowCompositionSupport`: `OutlineSurfaceComposition`,
    // `DiagnosticsSurfaceComposition`, `DirectoryTreeSurfaceComposition`, `CommentsSurfaceComposition`), but not for a
    // menu/toolbar-shaped bespoke composition (`CommandRunnerSurfaceComposition`, `ContextMenuSurfaceComposition`,
    // `ContextualToolbarSurfaceComposition`, `CommentLensSurfaceComposition`, `ModalSurfaceComposition`,
    // `TabBarSurfaceComposition`), which paints real rows through its own, differently-shaped paint-box layout, and
    // reverse-engineering slots from those would misreport content that was never meant to be read back that way.
    builtByRowsAdapter: Boolean = false,
    // What the surface paints of the whole cells it is placed in, where that is not all of them.
    frame: Option[LogicalPixelRect] = None
):

  /** Resolve the topmost semantic hit at a logical-pixel position. */
  def hitAt(pixelX: Double, pixelY: Double): Option[SurfaceHitRegion] =
    hitRegions.reverse.find(_.rect.contains(pixelX, pixelY))
