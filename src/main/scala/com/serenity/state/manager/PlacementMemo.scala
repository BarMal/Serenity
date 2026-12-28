package com.serenity.state.manager

import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

import com.serenity.config.MarkdownViewMode
import com.serenity.state.models.{BufferId, Document, Viewport}
import com.serenity.ui.fonts.FontFallback
import com.serenity.ui.openings.OpeningSettings
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.HeadingSettings

/** The last placement [[CursorViewport.adjustForCursor]] measured on the input path, so the next key can skip measuring
  * the pane again when it cannot have moved the view ([[CursorPlacementShortcut]]).
  *
  * It holds a pure function's inputs and output, never committed state: a placement may be made for a model the commit
  * then drops, and the shortcut still checks every input it relies on against the call in front of it.
  */
final private[manager] class PlacementMemo:
  // Placement is pure, synchronous code called from inside state transitions rather than in IO, so the memo is an
  // AtomicReference, not a Ref[IO, _].
  private val last  = new AtomicReference[Option[PlacementMemo.Entry]](None)
  private val taken = new AtomicLong(0L)

  def entryFor(bufferId: BufferId): Option[PlacementMemo.Entry] = last.get.filter(_.bufferId == bufferId)

  def remember(entry: PlacementMemo.Entry): Unit = last.set(Some(entry))

  def shortcutTaken(): Unit =
    val _ = taken.incrementAndGet()

  /** How many placements the shortcut answered, for the specs that check it is taken. */
  def shortcutsTaken: Long = taken.get

object PlacementMemo:

  def apply(): PlacementMemo = new PlacementMemo

  /** One visual row's band as the pane stacks it: the space above it, its text box and the space below it. */
  final case class RowBand(spaceBeforePx: Int, textBoxPx: Int, spaceAfterPx: Int)

  /** A measured placement of `bufferId` for `document`: the `viewport` it returned, the caret line's row bands, and how
    * far below the pane's top that line's first row paints (`lineTopPx`). `inputs` are the rest of what it read.
    */
  final case class Entry(
      bufferId: BufferId,
      document: Document,
      inputs: Inputs,
      viewport: Viewport,
      caretLine: Int,
      caretLineBands: Vector[RowBand],
      lineTopPx: Int
  )

  /** Everything else a placement reads that an edit on the caret's line leaves alone. */
  final case class Inputs(
      font: FontSpec,
      wrapWidthPx: Int,
      paneHeightPx: Int,
      visibleRows: Int,
      cellGrid: Boolean,
      dropCaps: Boolean,
      markdownView: MarkdownViewMode,
      tabSize: Int,
      fallback: FontFallback,
      headings: HeadingSettings,
      openings: OpeningSettings,
      dropCapGapEm: Float,
      markdownLiveOnCells: Boolean
  )
