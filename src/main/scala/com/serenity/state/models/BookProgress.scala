package com.serenity.state.models

import java.nio.file.Path

import com.serenity.text.TextStatistics

/** How far the book beside the focused document has got (#3225): `words` across every source, `uncounted` the sources
  * that could not be read, and the book's own goal if its conf sets one.
  */
final case class BookProgress(words: Int, uncounted: Int, goal: Option[Int])

object BookProgress:

  /** The book the active document is a source of. An open source counts by its live text, so unsaved typing counts; the
    * rest as last read from disk.
    */
  def of(state: AppState): Option[BookProgress] =
    for
      book   <- state.runtime.bookOutline
      active <- state.activeBuffer.flatMap(pathOf)
      if book.contains(active)
    yield
      val open   = state.persisted.buffers.values.flatMap(buffer => pathOf(buffer).map(_ -> buffer)).toMap
      val counts = book.sources.map(source => open.get(source.path).map(liveWords).orElse(source.words))
      BookProgress(counts.flatten.sum, counts.count(_.isEmpty), book.goal)

  private def pathOf(buffer: Buffer): Option[Path] = buffer.document.filePath.map(_.toAbsolutePath.normalize)

  private def liveWords(buffer: Buffer): Int = TextStatistics.of(buffer.document.content).wordCount
