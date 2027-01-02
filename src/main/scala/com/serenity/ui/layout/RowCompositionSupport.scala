package com.serenity.ui.layout

/** Shared row-geometry and hit-region-plan helpers for the flat, per-row pinned/floating surface compositions (issue
  * #819 slices 4-5: `OutlineSurfaceComposition`, `DiagnosticsSurfaceComposition`, `DirectoryTreeSurfaceComposition`,
  * `CommentsSurfaceComposition`, `CommentLensSurfaceComposition`) -- each resolves one row list into paint boxes at
  * row-height slots inside `bounds`, then clips them to it. Pulled out once this trio was duplicated identically across
  * all five objects, so a future fix to row/clip geometry is made in one place instead of five.
  *
  * `CommentLensSurfaceComposition` uses `rowRect`/`logicalRect` but not `planWithRowHits`: its lens body is one
  * click-anywhere target rather than per-row hit targets, so it keeps its own no-hits `plan`.
  */
private[layout] trait RowCompositionSupport:

  protected def logicalRect(x: Int, y: Int, width: Int, height: Int): LogicalPixelRect =
    LogicalPixelRect(x.toDouble, y.toDouble, width.toDouble, height.toDouble)

  protected def rowRect(bounds: LogicalPixelRect, row: Int): LogicalPixelRect =
    LogicalPixelRect(
      bounds.x,
      bounds.y + row,
      bounds.width,
      math.min(1.0, math.max(0.0, bounds.bottom - bounds.y - row))
    )

  /** `row`'s box, with everything the row says in it: its name, and whatever stands beside that in a tone or at the
    * right edge. Only a row with a `focusId` can be pointed at.
    */
  protected def rowBox(
    row: OverlayRow,
    rect: LogicalPixelRect,
    focusId: Option[SurfaceFocusId] = None,
    actionId: Option[SurfaceActionId] = None
  ): SurfacePaintBox =
    SurfacePaintBox(
      kind = SurfacePaintKind.Text,
      rect = rect,
      text = Some(row.plainText),
      focusId = focusId,
      actionId = actionId,
      semanticLabel = focusId.map(_ => row.plainText),
      selected = row.selected,
      segments = row.segments,
      layout = if row.layout == OverlayRowLayout.Split then SurfacePaintLayout.Split else SurfacePaintLayout.Plain
    )

  /** Clips `boxes` to `bounds` and turns each surviving box that carries a focus id and semantic label into a hit
    * region keyed by that same id -- the shared "one row, one paint box, one hit region" plan every row-list surface
    * but `CommentLensSurfaceComposition` uses.
    */
  protected def planWithRowHits(bounds: LogicalPixelRect, boxes: List[SurfacePaintBox]): ResolvedSurfaceComposition =
    val clipped = boxes.flatMap(box => box.rect.intersection(bounds).map(rect => box.copy(rect = rect)))
    val hits = clipped.flatMap { box =>
      for
        focusId <- box.focusId
        label   <- box.semanticLabel
      yield SurfaceHitRegion(box.rect, focusId, box.actionId, label)
    }
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = clipped,
      hitRegions = hits,
      focusOrder = hits.map(_.focusId),
      // Every box here is a plain item row at the exact `SurfaceFrameLayout.contentRowSlotsFor` position
      // `EditorLayoutContract.pinnedGeometry`/`floatingGeometry` independently derive from the same row count (see
      // this trait's own doc comment) -- unlike a menu/toolbar-shaped bespoke composition (`CommandRunnerSurfaceComposition`,
      // `ContextMenuSurfaceComposition`, ...), so `RowsSurfaceComposition.contentRowSlots` can recover real slots from
      // it the same way it does for its own generic adapter (issue #1683).
      builtByRowsAdapter = true
    )
