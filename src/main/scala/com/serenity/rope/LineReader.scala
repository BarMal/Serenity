package com.serenity.rope

import java.util.concurrent.atomic.AtomicReference

/** The lines of `content`, read from where the last read stopped when they are asked for in order. `getLine` walks the
  * rope from its root for every line, which a whole-document row count, reading every line in turn, paid for each of
  * them (#2445). A read out of order starts afresh from that line; whichever thread reads takes the position, so two
  * threads reading at once each still get the line they asked for.
  */
final class LineReader private (content: Rope):

  private val position = AtomicReference(Option.empty[(Int, Iterator[(Int, String)])])

  /** [[Rope.getLine]]`(line)`. */
  def line(line: Int): Option[String] =
    val lines = position
      .getAndSet(None)
      .collect { case (next, rest) if next == line => rest }
      .getOrElse(content.linesIteratorFrom(line))
    lines.nextOption().map { (_, text) =>
      position.set(Some((line + 1, lines)))
      text
    }

object LineReader:
  def apply(content: Rope): LineReader = new LineReader(content)
