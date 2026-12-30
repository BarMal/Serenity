package com.serenity.testkit

import scala.io.Source
import scala.util.Random

import com.serenity.spellcheck.DictionaryContext

/** Prose whose vocabulary is as varied as a real novel's, drawn from the bundled dictionary: a few thousand distinct
  * words in a hundred thousand, at Zipf frequencies, with suffixed forms the dictionary accepts and about one word in
  * fifty misspelt. The novel fixture repeats a few hundred words, which flatters anything that leans on repetition
  * (#3225).
  */
object VariedVocabulary:

  private val FunctionWords = List(
    "the",
    "and",
    "of",
    "to",
    "a",
    "in",
    "that",
    "it",
    "was",
    "he",
    "she",
    "for",
    "on",
    "is",
    "with",
    "as",
    "his",
    "her",
    "at",
    "by",
    "had",
    "not",
    "but",
    "from",
    "they",
    "this",
    "be",
    "which",
    "or",
    "have",
    "an",
    "were",
    "one",
    "all",
    "there",
    "would",
    "their",
    "we",
    "him",
    "been",
    "has",
    "when",
    "who",
    "will",
    "more",
    "no",
    "if",
    "out",
    "so",
    "said"
  )

  private val Suffixes = Vector("s", "ed", "ing", "ly", "er", "ness")

  /** `paragraphs` paragraphs, one line each and blank lines between, the same for the same `seed`. */
  def prose(dictionary: DictionaryContext, paragraphs: Int, seed: Long, stems: Int = 11_000): String =
    val random     = new Random(seed)
    val vocabulary = (FunctionWords ++ varied(dictionary, random, stems)).toVector
    val weights    = vocabulary.indices.map(rank => 1.0 / (rank + 1)).scanLeft(0.0)(_ + _).tail.toArray
    def word(): String =
      val found = java.util.Arrays.binarySearch(weights, random.nextDouble() * weights.last)
      vocabulary((if found >= 0 then found else -found - 1).min(vocabulary.size - 1))
    def sentence(): String =
      val words = List.fill(8 + random.nextInt(14))(word())
      (words.headOption.fold("")(_.capitalize) :: words.drop(1)).mkString(" ") + "."
    List.fill(paragraphs)(List.fill(4 + random.nextInt(6))(sentence()).mkString(" ")).mkString("\n\n")

  private def varied(dictionary: DictionaryContext, random: Random, stems: Int): Vector[String] =
    random.shuffle(dictionaryStems).take(stems).map { stem =>
      val roll = random.nextDouble()
      if roll < 0.30 then
        val affixed = stem + Suffixes(random.nextInt(Suffixes.size))
        if dictionary.knows(affixed) then affixed else stem
      else if roll < 0.32 then
        val at = random.nextInt(stem.length)
        stem.substring(0, at) + ('a' + random.nextInt(26)).toChar + stem.substring((at + 1).min(stem.length))
      else stem
    }

  private lazy val dictionaryStems: Vector[String] =
    Option(getClass.getResourceAsStream("/spellcheck/en_GB.dic")).fold(Vector.empty[String]) { stream =>
      val source = Source.fromInputStream(stream, "UTF-8")
      try
        source
          .getLines()
          .drop(1)
          .map(_.takeWhile(_ != '/'))
          .filter(word => word.length >= 3 && word.forall(_.isLetter) && word.headOption.exists(_.isLower))
          .toVector
      finally source.close()
    }
