package com.serenity.text

import java.util.concurrent.atomic.AtomicReference

/** The word count of each section of text counted for the outline (#3225), so a refresh after an edit counts again only
  * the sections whose text changed: one keystroke changes one section, and a novel has a hundred.
  *
  * It holds only the sections the last call asked about, so it never outgrows the document. It has no parameters, so
  * every memo is equal to every other, as [[RangeStatisticsMemo]] is: what it holds never changes what the state
  * carrying it means.
  */
final case class SectionWordMemo():

  private val held = new AtomicReference[Map[String, Int]](Map.empty)

  /** The words of each of `sections`, in order, remembering them for the next call in place of what it held. */
  def wordsOf(sections: Vector[String]): Vector[Int] =
    val before = held.get()
    val counts = sections.map(text => before.getOrElse(text, TextCounts.of(text).words))
    held.set(sections.zip(counts).toMap)
    counts
