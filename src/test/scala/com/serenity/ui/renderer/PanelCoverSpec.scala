package com.serenity.ui.renderer

import com.serenity.state.models.{BufferId, Damage, PaneId, SurfaceId}
import com.serenity.ui.layout.{PixelRect, TextLayoutSnapshot}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which panels keep their edges, over a page of thirty rows of ten pixels. */
class PanelCoverSpec extends AnyFlatSpec with Matchers:

  private val RowPx    = 10
  private val CornerPx = 12
  private val buffer   = BufferId(1)

  private val page = Map(
    PaneId(1) -> PaneFrameRecord(
      bufferId = buffer,
      rowBufferLines = Vector.range(0, 30),
      rowRects = Vector.tabulate(30)(row => PixelRect(0, row * RowPx, 1000, RowPx)),
      overflowingRows = Set.empty,
      snapshot = TextLayoutSnapshot(Vector.empty, panelWidthPx = 1000, lineHeightPx = RowPx, ascentPx = 8)
    )
  )

  private val tall   = SurfaceId("tall")
  private val beside = SurfaceId("beside")
  private val stands = Map(tall -> PixelRect(100, 50, 300, 150), beside -> PixelRect(600, 40, 200, 30))

  private def settled(damage: Damage): (PanelCover, Damage) =
    val betweenCorners = stands.view
      .mapValues(panel => panel.copy(yPx = panel.yPx + CornerPx, heightPx = panel.heightPx - 2 * CornerPx))
      .toMap
    PanelCover(stands, stands, betweenCorners.get, identity, steady = stands.keySet)
      .settled(damage, page, Map.empty)((cover, named, _, record) =>
        Damage.rowFactsFor(buffer, named).lines ++ cover.uncoveredRows(named, record.rowRects)
      )

  "A panel that alone has changed" should "keep its edges, with the one beside it left as it is" in {
    val (cover, damage) = settled(Damage.Surface(beside))

    cover.steady should contain(beside)
    Damage.surfaceIds(damage) shouldBe Set(beside)
  }

  "A panel with text drawn again under it" should "have its edges painted, and those of a panel its corners are beside" in {
    val (cover, damage) = settled(Damage.BufferRows(buffer, Set(10)))

    cover.steady shouldBe empty
    Damage.surfaceIds(damage) shouldBe Set(tall, beside)
  }
