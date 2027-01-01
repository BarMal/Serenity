package com.serenity.state.models

import java.nio.file.Path

import com.serenity.ui.layout.Symbol

/** The headings of every source a `manuscript.conf` includes, in its order (#3225), as last read from disk, and the
  * book's word goals, for the whole book and for a day, if the conf sets them.
  */
final case class BookOutline(
    confDir: Path,
    sources: Vector[BookSource],
    goal: Option[Int] = None,
    dailyGoal: Option[Int] = None
):

  def contains(path: Path): Boolean = sources.exists(_.path == path)

/** One source's headings and whole word count, or why they could not be read. `stamp` is what the file was when read,
  * so an unchanged one is not read again.
  */
final case class BookSource(
    path: Path,
    stamp: Option[BookSource.Stamp],
    headings: Either[BookSource.Unread, List[Symbol]],
    words: Option[Int] = None
)

object BookSource:

  final case class Stamp(size: Long, modifiedMillis: Long)

  enum Unread:
    case Unreadable, TooLarge

  export Unread.{TooLarge, Unreadable}
