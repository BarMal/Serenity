package com.serenity.spellcheck

import java.nio.charset.StandardCharsets
import java.util.regex.Pattern

import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The affix matcher tests conditions and strips affixes without regular expressions or substrings (#3225, item 5). It
  * must accept exactly the words the matcher it replaced did: ReferenceAffixedWordList is that matcher, unchanged.
  */
class AffixMatchEquivalenceSpec extends AnyFlatSpec with Matchers:

  private def bundled(name: String): List[String] =
    val stream = getClass.getResourceAsStream(s"/spellcheck/$name")
    try String(stream.readAllBytes(), StandardCharsets.UTF_8).stripPrefix("\uFEFF").linesIterator.map(_.trim).toList
    finally stream.close()

  private lazy val rules = HunspellFormat.parseAffixRules(bundled("en_GB.aff"))

  private lazy val entries = bundled("en_GB.dic")
    .dropWhile(line => line.forall(_.isDigit))
    .filter(line => line.nonEmpty && !line.startsWith("#"))
    .flatMap(line => HunspellFormat.parseEntry(line, rules))

  private lazy val matcher   = AffixedWordList.build(entries.iterator, rules)
  private lazy val reference = ReferenceAffixedWordList.build(entries.iterator, rules)

  private def mismatches(words: IterableOnce[String]): List[String] =
    words.iterator.filter(word => matcher.contains(word) != reference.contains(word)).take(20).toList

  private lazy val stems = matcher.stems.keys.toVector.sorted

  private lazy val allSuffixes = rules.suffixes.values.flatten.toVector
  private lazy val allPrefixes = rules.prefixes.values.flatten.toVector

  private def suffixedBy(stem: String, rule: HunspellAffixRule): Option[String] =
    val strip = DictionaryWord.normalize(rule.strip)
    Option.when(stem.endsWith(strip))(stem.dropRight(strip.length) + DictionaryWord.normalize(rule.append))

  private def prefixedBy(stem: String, rule: HunspellAffixRule): Option[String] =
    val strip = DictionaryWord.normalize(rule.strip)
    Option.when(stem.startsWith(strip))(DictionaryWord.normalize(rule.append) + stem.drop(strip.length))

  private def flagsOf(stem: String): Set[String] = matcher.stems.getOrElse(stem, Nil).flatten.toSet

  /** The forms the dictionary's rules make of `stem` -- by its own flags, and by each suffix's continuation flags in
    * turn -- and a few made by rules it does not carry, which should mostly be refused.
    */
  private def forms(stem: String, random: Random): List[String] =
    val flags     = flagsOf(stem)
    val ownSuffix = rules.suffixes.view.filterKeys(flags.contains).values.flatten.toList
    val ownPrefix = rules.prefixes.view.filterKeys(flags.contains).values.flatten.toList
    val once      = ownSuffix.flatMap(rule => suffixedBy(stem, rule).map(_ -> rule))
    val twofold = once.flatMap { (form, rule) =>
      rules.suffixes.view.filterKeys(rule.continuationFlags.contains).values.flatten.flatMap(suffixedBy(form, _))
    }
    val prefixedSuffixed = for
      (form, _) <- once
      prefix    <- ownPrefix
      both      <- prefixedBy(form, prefix)
    yield both
    val foreign = List.fill(3)(allSuffixes(random.nextInt(allSuffixes.size))).flatMap(suffixedBy(stem, _)) ++
      List.fill(2)(allPrefixes(random.nextInt(allPrefixes.size))).flatMap(prefixedBy(stem, _))
    once.map(_._1) ++ twofold ++ ownPrefix.flatMap(prefixedBy(stem, _)) ++ prefixedSuffixed ++ foreign

  "The matcher" should "accept every stem of the bundled dictionary as the reference does" in {
    mismatches(stems) shouldBe empty
  }

  it should "judge the forms the rules make of every stem, and some they do not, as the reference does" in {
    val random = new Random(3225L)
    mismatches(stems.iterator.flatMap(forms(_, random))) shouldBe empty
  }

  it should "judge misspellings as the reference does" in {
    val random  = new Random(1808L)
    val letters = "abcdefghijklmnopqrstuvwxyzéü'"
    val edits = new Random(7L).shuffle(stems).take(20000).filter(_.length > 1).map { stem =>
      val at = random.nextInt(stem.length)
      random.nextInt(3) match
        case 0 => stem.patch(at, "", 1)
        case 1 => stem.patch(at, letters(random.nextInt(letters.length)).toString, 1)
        case _ => stem.patch(at, letters(random.nextInt(letters.length)).toString, 0)
    }
    mismatches(edits ++ edits.flatMap(edit => allSuffixes.take(40).flatMap(suffixedBy(edit, _)))) shouldBe empty
  }

  "Every condition of the bundled dictionary" should "be read without a regular expression" in {
    val conditions = (rules.suffixes.values.flatten.map(_.condition -> true) ++
      rules.prefixes.values.flatten.map(_.condition -> false)).toList.distinct
    conditions.filterNot((condition, suffix) => AffixCondition.parse(condition, suffix).isDefined) shouldBe empty
  }

  "A condition" should "hold of a base exactly when its regular expression matched it" in {
    val random = new Random(97199L)
    val parts  = Vector("a", "b", "y", "é", "É", "Y", ".", "[ab]", "[^ab]", "[yé]", "[^y]", "'")
    val bases  = Vector("", "a", "b", "y", "ab", "ba", "by", "ya", "aby", "byé", "Éa", "aY", "'a", "aaa", "bab")
    (1 to 3000).foreach { _ =>
      val condition = Iterator.fill(1 + random.nextInt(4))(parts(random.nextInt(parts.size))).mkString
      val suffix    = random.nextBoolean()
      val anchored  = if suffix then s".*(?:$condition)" else s"(?:$condition).*"
      val pattern   = Pattern.compile(anchored, Pattern.DOTALL | Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE)
      val parsed    = AffixCondition.parse(condition, suffix)
      parsed shouldBe defined
      bases.foreach { base =>
        withClue(s"'$condition' (${if suffix then "suffix" else "prefix"}) on '$base': ")(
          parsed.exists(_.holdsFor(base)) shouldBe pattern.matcher(base).matches
        )
      }
    }
  }

  "A condition outside hunspell's plain grammar" should "be left to its regular expression" in
    List("[a-c]", "a|b", "(ab)", "a*", "a+", "a?", "\\w", "a{2}", "[[a]]", "^a", "a$").foreach { condition =>
      withClue(condition)(AffixCondition.parse(condition, suffix = true) shouldBe None)
    }
