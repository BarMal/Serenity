package com.serenity.perf

import java.util.concurrent.atomic.AtomicInteger

import scala.util.Random

/** A seeded, novel-length Markdown manuscript: 30 chapters of about 4,000 words, each headed and split into scenes,
  * written in a novelist's punctuation (curly and straight quotes, apostrophes inside words, em and en dashes,
  * ellipses, the odd italic). Every word is one a dictionary accepts, bar a misspelling about every 400 words, so a
  * spell check marks it at about the rate a writer leaves slips.
  */
private[perf] object NovelManuscript:

  val Chapters: Int = 30

  private val WordsPerChapter  = 4_000
  private val MisspellingEvery = 400
  private val seed             = 19_570_312L

  final private case class Manuscript(text: String, misspelt: Int)

  private lazy val written = writeManuscript()

  private val reads = AtomicInteger(0)

  /** How many times the manuscript has been read: declaring a benchmark must read it no time, as rows that build their
    * fixtures when they are declared write it before the suite's first row is timed and disturb that row.
    */
  def timesRead: Int = reads.get

  def markdown: String =
    val _ = reads.incrementAndGet()
    written.text

  def misspellings: Int = written.misspelt

  /** The manuscript written again from its seed. */
  def write(): String = writeManuscript().text

  def chapterHeading(chapter: Int): String = s"# Chapter $chapter: ${chapterTitles((chapter - 1) % chapterTitles.size)}"

  /** The 0-based line of `chapter`'s heading. */
  def headingLine(chapter: Int): Int = markdown.linesIterator.indexWhere(_ == chapterHeading(chapter))

  /** The 0-based line of a narration paragraph about halfway through `chapter`. */
  def midChapterLine(chapter: Int): Int =
    val lines = markdown.linesIterator.toVector
    val from  = headingLine(chapter)
    val until = if chapter < Chapters then headingLine(chapter + 1) else lines.size
    val prose = (from until until).filter(line => lines(line).headOption.exists(_.isLetter))
    prose.lift(prose.size / 2).getOrElse(from)

  private val chapterTitles = Vector(
    "The Ferry",
    "A Letter from Home",
    "Salt and Smoke",
    "The Long Field",
    "Winter Lamps",
    "What the River Kept",
    "The Lighthouse Keeper",
    "Market Day",
    "A House of Clocks",
    "Old Debts",
    "The Narrow Road",
    "Small Hours",
    "The Orchard",
    "Under the Bridge",
    "A Borrowed Coat",
    "The Harbour Wall",
    "Glass and Iron",
    "The Second Draft",
    "Bells at Dusk",
    "The Quiet Room",
    "Rain on the Roof",
    "A Map of the Coast",
    "The Last Train",
    "Chalk and Slate",
    "The Spare Key",
    "High Water",
    "The Empty Chair",
    "A Change of Wind",
    "The Return",
    "Morning Again"
  )

  private val sceneTitles = Vector(
    "The Kitchen",
    "On the Pier",
    "Later That Night",
    "The Station",
    "At the Library",
    "In the Garden",
    "The Morning After",
    "Upstairs",
    "By the Fire",
    "The Market Square"
  )

  private val names = Vector("Mara", "Elias", "Ines", "Tom", "Wren", "Oskar")

  private val narration = Vector(
    "The morning light came slowly across the fields, and the village was quiet.",
    "She had always believed that a letter written by hand meant more than any message sent in a hurry.",
    "Nobody in the house remembered who had planted the apple tree, but everyone knew where to find the best fruit.",
    "We walked along the river until the path turned away from the water and climbed towards the hills.",
    "It was a different kind of silence from the one he had known in the city.",
    "Before the rain arrived, the children brought the washing in and set the table for supper.",
    "The old library smelled of dust and polish, and the floorboards creaked with every step.",
    "He kept the map folded in his pocket — he preferred asking for directions to being told he was lost.",
    "The train was late again, so the passengers stood together on the platform and complained about the weather.",
    "Every autumn the market filled with pumpkins, chestnuts and the bright scarves that her mother knitted.",
    "Somewhere beyond the trees a bell was ringing, though no one could say which church it belonged to.",
    "The photographs from 1914–1918 were kept in a tin box under the stairs.",
    "The London–Paris train left at nine, and she meant to be on it.",
    "He read pages 12–40 twice before he understood what the author wanted.",
    "The miller’s cart stood in the yard, its wheels thick with last week’s mud.",
    "It wasn't the first time the roof had leaked, and it wouldn't be the last.",
    "Someone had chalked a sign on the gate that said don't feed the swans.",
    "The radio in the corner played rock'n'roll all afternoon, and nobody turned it off.",
    "She had *never* liked the sea, though she had lived beside it all her life.",
    "The lamps along the harbour came on one by one… and then, all at once, the rest.",
    "There were, as there always are, a great many reasons to leave and only one good reason to stay.",
    "Over the years the house had been painted many colours — each one still showed faintly through the next.",
    "The ferry crossed the bay twice a day, carrying post, bread and the occasional visitor.",
    "When the lamps were lit the square looked smaller, and the voices from the cafe sounded closer.",
    "Behind the shop there was a yard full of crates, where the cat slept through most of the afternoon.",
    "The mountains were further away than they looked, and the afternoon was already fading when we arrived.",
    "Her brother’s rock’n’roll records were stacked by the door, waiting to be sold.",
    "Their conversation moved easily from the price of coal to the habits of swans.",
    "It takes a long time to understand a place, and longer still to be understood by it.",
    "The teacher handed back the essays with a single comment on each, written in careful green ink."
  )

  private val spoken = Vector(
    "I don’t think the boat will come today",
    "You said you’d be back before dark",
    "We can’t keep pretending nothing happened",
    "She told me, ‘Wait by the door,’ and so I waited",
    "If it rains again we’ll take the long way home",
    "There’s bread on the table and tea in the pot",
    "I wasn’t asking for your opinion",
    "Do you remember the summer the river froze",
    "He’s been gone three days and nobody’s looked for him",
    "It isn’t far, only across the bridge and up the hill",
    "Leave the lamp on, would you",
    "Mother always said, ‘Never trust a quiet harbour’"
  )

  private val slips = Map(
    "morning"      -> "mornign",
    "believed"     -> "beleived",
    "different"    -> "diferent",
    "through"      -> "thorugh",
    "because"      -> "becuase",
    "together"     -> "togther",
    "which"        -> "wich",
    "before"       -> "befor",
    "arrived"      -> "arrvied",
    "village"      -> "vilage",
    "afternoon"    -> "afternon",
    "weather"      -> "wether",
    "remembered"   -> "rememberd",
    "library"      -> "libary",
    "photographs"  -> "photograps",
    "conversation" -> "converstion",
    "understood"   -> "understod",
    "harbour"      -> "harbuor"
  )

  private def writeManuscript(): Manuscript =
    val random = Random(seed)

    def paragraph(): String =
      random.nextInt(5) match
        case 0 | 1 =>
          val name = names(random.nextInt(names.size))
          val line = spoken(random.nextInt(spoken.size))
          val tail = narration(random.nextInt(narration.size))
          random.nextInt(3) match
            case 0 => s"“$line,” $name said. $tail"
            case 1 => s"“$line?” $name asked, and waited. $tail"
            case _ => s"$tail “$line—” $name began, and then stopped."
        case _ => Vector.fill(3 + random.nextInt(4))(narration(random.nextInt(narration.size))).mkString(" ")

    def scene(words: Int): Vector[String] =
      Iterator
        .continually(paragraph())
        .scanLeft((Vector.empty[String], 0))((acc, next) => (acc._1 :+ next, acc._2 + next.split(' ').length))
        .takeWhile((_, written) => written <= words)
        .foldLeft(Vector.empty[String])((_, within) => within._1)

    val blocks = (1 to Chapters).toVector.flatMap { chapter =>
      val scenes = 2 + random.nextInt(2)
      chapterHeading(chapter) +: (1 to scenes).toVector.flatMap { _ =>
        s"## ${sceneTitles(random.nextInt(sceneTitles.size))}" +: scene(WordsPerChapter / scenes)
      }
    }
    val (slipped, slipping) = blocks.foldLeft((Vector.empty[String], Slipping.start)) {
      case ((done, slipping), block) =>
        if block.startsWith("#") then (done :+ block, slipping)
        else
          val (words, next) =
            block.split(' ').foldLeft((Vector.empty[String], slipping))((acc, word) => acc._2.next(acc._1, word))
          (done :+ words.mkString(" "), next)
    }
    Manuscript(slipped.mkString("\n\n"), slipping.count)

  /** Counts words and, every `MisspellingEvery` words, owes a misspelling that the next word with one pays. */
  final private case class Slipping(seen: Int, owed: Boolean, count: Int):

    def next(done: Vector[String], word: String): (Vector[String], Slipping) =
      val seenNow = seen + 1
      val owing   = owed || seenNow % MisspellingEvery == 0
      val letters = word.takeWhile(_.isLetter)
      slips.get(letters) match
        case Some(slip) if owing =>
          (done :+ (slip + word.drop(letters.length)), copy(seen = seenNow, owed = false, count = count + 1))
        case _ => (done :+ word, copy(seen = seenNow, owed = owing))

  private object Slipping:
    val start: Slipping = Slipping(seen = 0, owed = false, count = 0)

end NovelManuscript
