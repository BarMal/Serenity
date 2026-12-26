package com.serenity.ui.layout

import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}

import com.serenity.rope.Rope
import com.serenity.state.models.{Buffer, BufferId}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.layout.ColumnPaging.{ColumnStart, Dirty, Page}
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
  * edit-following line counts keep their measurements by. A change within one line, with the layout agreeing on every
  * paragraph, leaves every other line as it was. A change the document did not record lays the page out from nothing.
  * With `crossCheck` every page is laid out from nothing as well, and a page that differs is counted.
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
      .fold(pager.page(start, columnCount))(entry => pager.repage(entry.page, dirty(entry, buffer, stamp)))
    if crossCheck && page.columns != pager.page(start, columnCount).columns then differing.incrementAndGet(): Unit
    entries.put(
      buffer.id,
      Entry(inputs, start, columnCount, buffer.document.content, buffer.document.contentVersion, stamp, page)
    )
    page

  private def dirty(entry: Entry, buffer: Buffer, stamp: AnyRef): Dirty =
    val content = buffer.document.content
    val text =
      if entry.content eq content then Dirty(Int.MaxValue, lineOnly = false)
      else
        buffer.document
          .changeSinceText(entry.version, entry.content)
          .fold(Dirty(0, lineOnly = false)) { change =>
            change.lineSpans(entry.content) match
              case Vector(span) if span.oldFirst == span.oldLast && span.newFirst == span.newLast =>
                Dirty(span.oldFirst, lineOnly = span.oldFirst == span.newFirst)
              case spans => Dirty(spans.headOption.fold(Int.MaxValue)(_.oldFirst), lineOnly = false)
          }
    VisualLineIndexStore.stampsRelate(entry.stamp, stamp) match
      case StampRelation.Same               => text
      case StampRelation.AgreesBefore(line) => Dirty(math.min(text.line, line), lineOnly = false)
      case StampRelation.Unrelated          => Dirty(0, lineOnly = false)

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
