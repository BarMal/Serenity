package com.serenity.ui.layout

import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import com.serenity.rope.Rope
import com.serenity.state.models.{Buffer, BufferId}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.ColumnPaging.{ColumnStart, DirtyFrom, Page}
import com.serenity.ui.layout.VisualLineIndexStore.StampRelation
import com.serenity.ui.openings.OpeningSettings
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.HeadingSettings

/** What a column pager lays a page out with, besides the document: two pages laid out with the same are laid out alike.
  */
final private[layout] case class PageInputs(
    columnWidthPx: Int,
    font: FontSpec,
    cellMetricsOverride: Option[CellMetrics],
    forceCellLayout: Boolean,
    proseScale: Float,
    dropCapsEnabled: Boolean,
    tabSize: Int,
    headings: HeadingSettings,
    openings: OpeningSettings,
    dropCapGapEm: Float,
    fallback: FontFallback,
    visibleLines: Int
)

/** The page each buffer's columns were last laid out as, so the next layout of the same page after an edit lays out
  * only from the first column the edit can reach ([[ColumnPager.repage]]). One page per buffer: a page laid out with
  * other inputs (a zoom, another width) takes its place, and a buffer no longer laid out ages out of the bound.
  *
  * The lines an edit cannot reach are those before the first line the document's recorded change touches and before the
  * first line whose paragraph the layout no longer agrees on ([[VisualLineIndexStore.stampsRelate]]), which is what the
  * edit-following line counts keep their measurements by. A change the document did not record lays the page out from
  * nothing. With `crossCheck` every page is laid out from nothing as well, and a page that differs is counted.
  */
final private[serenity] class ColumnPages(crossCheck: Boolean = false):
  import ColumnPages.Entry

  private val entries   = BoundedRefCache[BufferId, Entry](AtomicInteger(ColumnPages.Capacity))
  private val differing = AtomicLong(0L)

  /** How many pages laid out after an edit differed from the page laid out from nothing; counted with `crossCheck`. */
  def mismatches: Long = differing.get()

  private[layout] def pageFor(
    buffer: Buffer,
    inputs: PageInputs,
    stamp: AnyRef,
    pager: ColumnPager,
    start: ColumnStart,
    columnCount: Int
  ): Page =
    val page = entries
      .get(buffer.id)
      .filter(entry => entry.inputs == inputs && entry.start == start && entry.columnCount == columnCount)
      .fold(pager.page(start, columnCount))(entry => pager.repage(entry.page, dirtyFrom(entry, buffer, stamp, pager)))
    if crossCheck && page.columns != pager.page(start, columnCount).columns then differing.incrementAndGet(): Unit
    entries.put(
      buffer.id,
      Entry(inputs, start, columnCount, buffer.document.content, buffer.document.contentVersion, stamp, page)
    )
    page

  private def dirtyFrom(entry: Entry, buffer: Buffer, stamp: AnyRef, pager: ColumnPager): DirtyFrom =
    val text = textDirtyFrom(entry, buffer, pager)
    VisualLineIndexStore.stampsRelate(entry.stamp, stamp) match
      case StampRelation.Same                                   => text
      case StampRelation.AgreesBefore(line) if line > text.line => text
      case StampRelation.AgreesBefore(line)                     => DirtyFrom(math.min(text.line, line), 0)
      case StampRelation.Unrelated                              => DirtyFrom(0, 0)

  /** Where the document's recorded change starts, with the rows of its first line that the line's last wrap shows the
    * change leaves alone.
    */
  private def textDirtyFrom(entry: Entry, buffer: Buffer, pager: ColumnPager): DirtyFrom =
    if entry.content eq buffer.document.content then DirtyFrom(Int.MaxValue, 0)
    else
      buffer.document.changeSinceText(entry.version, entry.content).fold(DirtyFrom(0, 0)) { change =>
        change.parts.headOption.fold(DirtyFrom(Int.MaxValue, 0)) { first =>
          val (line, column) = entry.content.offsetToLineColumn(first.from)
          val rowsKept = entry.content
            .getLine(line)
            .flatMap(oldText => pager.unchangedRowsBefore(line, oldText, column))
            .getOrElse(0)
          DirtyFrom(line, rowsKept)
        }
      }

private[serenity] object ColumnPages:

  /** More buffers than the panes of a window lay out in columns at once. */
  private val Capacity = 16

  final private case class Entry(
      inputs: PageInputs,
      start: ColumnStart,
      columnCount: Int,
      content: Rope,
      version: Long,
      stamp: AnyRef,
      page: Page
  )
