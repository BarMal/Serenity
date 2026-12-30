package com.serenity.spellcheck

import java.util.Arrays

/** Affixes by their append text, one character per level: read from a word's end for suffixes (built from reversed
  * appends) or its start for prefixes. Walking a word from its end visits, in order of length, exactly the suffixes it
  * could end with, without cutting a key out of the word for every length (#3225, item 5).
  */
final private[spellcheck] class AffixTrie private (
    val affixes: List[PreparedAffix],
    keys: Array[Char],
    children: Array[AffixTrie]
):

  /** The level below for `char`, or [[AffixTrie.Empty]] when no append continues with it. */
  def child(char: Char): AffixTrie =
    val at = Arrays.binarySearch(keys, char)
    if at >= 0 then children(at) else AffixTrie.Empty

  def isEmpty: Boolean = affixes.isEmpty && keys.isEmpty

private[spellcheck] object AffixTrie:

  val Empty: AffixTrie = new AffixTrie(Nil, Array.emptyCharArray, Array.empty[AffixTrie])

  /** `byAppend` as a trie read from the start of each append, or from its end when `fromEnd`. Each node keeps its
    * affixes in the order `byAppend` lists them.
    */
  def apply(byAppend: Map[String, List[PreparedAffix]], fromEnd: Boolean): AffixTrie =
    build(byAppend.toList.map((append, affixes) => (if fromEnd then append.reverse else append) -> affixes), 0)

  private def build(entries: List[(String, List[PreparedAffix])], depth: Int): AffixTrie =
    if entries.isEmpty then Empty
    else
      val (here, deeper) = entries.partition(_._1.length == depth)
      val byChar         = deeper.groupBy(_._1.charAt(depth)).toList.sortBy(_._1)
      new AffixTrie(
        here.flatMap(_._2),
        byChar.map(_._1).toArray,
        byChar.map((_, below) => build(below, depth + 1)).toArray
      )
