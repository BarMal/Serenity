package com.serenity.ui.layout

import com.serenity.state.models.SurfaceContent
import com.serenity.ui.widget.ListScroll

/** Declarative composition plan for the pinned/expanded comments panel (issue #819, slice 5). Mirrors
  * `OutlineSurfaceComposition`'s pattern: one resolved plan produces both the paint boxes and the hit regions, from the
  * exact same `SurfaceFrameLayout.contentRowSlotsFor` row positions `EditorLayoutContract.pinnedGeometry` already
  * derives, so painting and mouse hit-testing can never disagree about where a row sits.
  *
  * Row *content* stays sourced from `PanelContentResolver.commentsRowViews` -- the same, separately-tested row builder
  * the pre-migration plain-rows path used -- so this object owns row *position*, *clipping*, and *hit addressing* only.
  * A row is only given a hit region when `commentsRowViews` marks it addressable (`Vertical`/`Square` geometry's
  * per-symbol rows) -- the `Horizontal`/`Compact` summary rows stay non-interactive, matching
  * `PinnedPanelMouseHitTesting.pinnedCommentsMouseHitAt`'s pre-migration behaviour.
  */
object CommentsSurfaceComposition extends RowCompositionSupport:

  def forComments(
    symbols: List[Symbol],
    activeLocation: Option[Location],
    frameRect: LayoutRect,
    scroll: ListScroll = ListScroll()
  ): ResolvedSurfaceComposition =
    val content     = SurfaceContent.Comments(symbols, activeLocation, scroll)
    val contentRect = SurfaceFrameLayout.forContent(frameRect, content).contentRect
    val bounds      = logicalRect(contentRect.x, contentRect.y, contentRect.width, contentRect.height)
    val rowViews    = PanelContentResolver.commentsRowViews(frameRect, symbols, activeLocation, scroll)

    val slots = SurfaceFrameLayout.contentRowSlotsFor(
      contentRect,
      rowViews.size,
      hasHeader = false,
      hasFooter = false
    )

    val boxes = slots.collect {
      case SurfaceContentRowSlot(SurfaceContentRowKind.Item(index), y) if rowViews.isDefinedAt(index) =>
        toRowBox(rowViews(index), rowRect(bounds, y - contentRect.y))
    }

    planWithRowHits(bounds, boxes)

  private def toRowBox(
    view: PanelContentResolver.CommentsRowView,
    rect: LogicalPixelRect
  ): SurfacePaintBox =
    val address = view.symbolIndex.map(index => s"comments-symbol-$index")
    rowBox(view.row, rect, address.map(SurfaceFocusId(_)), address.map(SurfaceActionId(_)))
