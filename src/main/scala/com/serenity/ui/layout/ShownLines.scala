package com.serenity.ui.layout

/** The logical lines a screen shows from its top line, the last one counted even when the screen cuts it short: what a
  * scroll measures whatever it leaves to an estimate. Lines, not rows: a screen of wrapped prose shows a few paragraphs
  * however many rows tall it is (#2445).
  */
opaque type ShownLines = Int

object ShownLines:

  def apply(lines: Int): ShownLines = lines.max(0)

  /** The lines `snapshot` draws, from `topLine` through the last it reaches. */
  def drawnBy(snapshot: TextLayoutSnapshot, topLine: Int): ShownLines =
    snapshot.visualLines.iterator.map(_.bufferLine).maxOption.fold(apply(0))(last => apply(last - topLine + 1))

  extension (shown: ShownLines) def count: Int = shown
