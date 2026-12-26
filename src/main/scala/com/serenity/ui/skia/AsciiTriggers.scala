package com.serenity.ui.skia

/** A set of printable ASCII characters, one bit each for `' '` to `'~'`. */
final private[skia] case class AsciiCharSet(low: Long, high: Long):

  def contains(char: Char): Boolean =
    val index = char - AsciiCharSet.First
    if index < 0 || index >= AsciiCharSet.Span then false
    else if index < 64 then ((low >>> index) & 1L) != 0L
    else ((high >>> (index - 64)) & 1L) != 0L

  def union(other: AsciiCharSet): AsciiCharSet = AsciiCharSet(low | other.low, high | other.high)

  def isEmpty: Boolean = low == 0L && high == 0L

  def size: Int = java.lang.Long.bitCount(low) + java.lang.Long.bitCount(high)

  /** The characters held, as offsets from `' '`. */
  def offsets: Vector[Int] =
    (0 until AsciiCharSet.Span).filter(index => contains((AsciiCharSet.First + index).toChar)).toVector

private[skia] object AsciiCharSet:

  val First: Int = ' '.toInt
  val Span: Int  = '~' - ' ' + 1

  val Empty: AsciiCharSet = AsciiCharSet(0L, 0L)

  def of(char: Char): AsciiCharSet =
    val index = char - First
    if index < 0 || index >= Span then Empty
    else if index < 64 then AsciiCharSet(1L << index, 0L)
    else AsciiCharSet(0L, 1L << (index - 64))

  def of(chars: String): AsciiCharSet = chars.foldLeft(Empty)((set, char) => set.union(of(char)))

/** The character sequences a font's shaping reads across three or more characters, which its ASCII table, read off
  * pairs, cannot answer for: each pattern is a set of characters per position, and a stretch holding a run of
  * characters, one from each set in order, is shaped instead. The scan sits on the typing path, so a position whose
  * character starts no pattern costs one bit test, and the patterns tried at the others are only those whose first two
  * sets hold the characters there.
  */
final private[skia] class AsciiTriggers private (patterns: Vector[Vector[AsciiCharSet]]):

  private val starts: AsciiCharSet = patterns.flatMap(_.headOption).foldLeft(AsciiCharSet.Empty)(_.union(_))

  private val single: IArray[IArray[IArray[AsciiCharSet]]] =
    bucketed(patterns.filter(_.length == 1), AsciiCharSet.Span)(pattern => pattern(0).offsets)

  private val byPair: IArray[IArray[IArray[AsciiCharSet]]] =
    bucketed(patterns.filter(_.length >= 2), AsciiCharSet.Span * AsciiCharSet.Span) { pattern =>
      for
        first  <- pattern(0).offsets
        second <- pattern(1).offsets
      yield first * AsciiCharSet.Span + second
    }

  private def bucketed(of: Vector[Vector[AsciiCharSet]], buckets: Int)(
    keys: Vector[AsciiCharSet] => Vector[Int]
  ): IArray[IArray[IArray[AsciiCharSet]]] =
    val byKey = of.flatMap(pattern => keys(pattern).map(_ -> IArray.from(pattern))).groupMap(_._1)(_._2)
    IArray.tabulate(buckets)(key => IArray.from(byKey.getOrElse(key, Vector.empty)))

  def patternCount: Int = patterns.size

  /** How many patterns would start, on average, at a position of uniformly random printable ASCII. */
  def density: Double = patterns.map(_.map(_.size.toDouble / AsciiCharSet.Span).product).sum

  def matchesIn(chars: String): Boolean = patterns.nonEmpty && scanFrom(chars, 0)

  // One entry per char below 128, read off `starts` once: this loop runs over every character the table measures, and
  // picking a word of `starts` by the character's range is a branch that mixed-case text mispredicts at every letter.
  private val startTable: IArray[Boolean] = IArray.tabulate(128)(code => starts.contains(code.toChar))

  @annotation.tailrec
  private def scanFrom(chars: String, start: Int): Boolean =
    if start >= chars.length then false
    else
      val char     = chars.charAt(start)
      val starting = char < 128 && startTable(char)
      if starting && startsAt(chars, start) then true else scanFrom(chars, start + 1)

  private def offsetAt(chars: String, index: Int): Int = chars.charAt(index) - AsciiCharSet.First

  private def startsAt(chars: String, start: Int): Boolean =
    val first = offsetAt(chars, start)
    single(first).nonEmpty || (start + 1 < chars.length && {
      val second = offsetAt(chars, start + 1)
      second >= 0 && second < AsciiCharSet.Span &&
      byPair(first * AsciiCharSet.Span + second)
        .exists(pattern => pattern.length <= chars.length - start && restMatches(pattern, chars, start, 2))
    })

  @annotation.tailrec
  private def restMatches(pattern: IArray[AsciiCharSet], chars: String, start: Int, position: Int): Boolean =
    position >= pattern.length ||
      (pattern(position).contains(chars.charAt(start + position)) && restMatches(pattern, chars, start, position + 1))

private[skia] object AsciiTriggers:

  val none: AsciiTriggers = of(Vector.empty)

  def of(patterns: Iterable[Vector[AsciiCharSet]]): AsciiTriggers = new AsciiTriggers(patterns.toVector.distinct)
