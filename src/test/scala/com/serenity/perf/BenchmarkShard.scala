package com.serenity.perf

/** One contiguous slice of the suite, `index` of `count` (1-based), so that CI can run part of it in each of several
  * jobs and each shard keeps the suite's order (the warm-up budget is spent in that order).
  *
  * Slices are equal except for two shards: the rows of the first half of the suite cost more than the second half's
  * (one unsharded run, 132 timed rows: half of the time the rows themselves took, leaving out the warm-up extension,
  * was spent by row 61, i.e. at 46%), so the first shard takes the first 40% and the second the rest. That figure is
  * from one run and moves as rows are added.
  *
  * 40, not 45, since CI run 41996744074 (#2618): at 45 the 1x first shard's base+head pair cost about 644 s against
  * about 457 s for the second, and its job ran 47.8 min against 38.3. The 2x gap was smaller (42.2 against 37.5 min),
  * so one constant cannot balance both scales; 40 sits between what each wanted.
  *
  * The 1x suite runs as three shards (#2464), split at 32% and 63% of the rows once every row gets its full warm-up
  * (#2988). At 33% and 66% the first two trains with it (CI 51377223439 and 51393462893) ran about 283 and 274 s per
  * run on shard 1, 260 and 270 on shard 2 and 249 and 251 on shard 3. At 31% and 64% (CI 51414045888) they ran 235, 276
  * and 254 s, which priced the rows that moved: about 13 s each for the three at 31-33%, 4 s for those at 64-66%. One
  * of the former back and two of the latter on puts each near 255 s. The 2x suite stays at two shards.
  */
final private[perf] case class BenchmarkShard(index: Int, count: Int):

  def select[A](rows: List[A]): List[A] =
    rows.slice(boundary(index - 1, rows.size), boundary(index, rows.size))

  private def boundary(slice: Int, size: Int): Int =
    (count, slice) match
      case (2, 1) => size * BenchmarkShard.FirstOfTwoPercent / 100
      case (3, 1) => size * BenchmarkShard.FirstOfThreePercent / 100
      case (3, 2) => size * BenchmarkShard.FirstTwoOfThreePercent / 100
      case _      => size * slice / count

private[perf] object BenchmarkShard:

  val FirstOfTwoPercent: Int      = 40
  val FirstOfThreePercent: Int    = 32
  val FirstTwoOfThreePercent: Int = 63

  private val Option = "--shard="

  def parse(text: String): Either[String, BenchmarkShard] =
    text.split("/", -1).toList match
      case index :: count :: Nil =>
        (index.toIntOption, count.toIntOption) match
          case (Some(i), Some(c)) if c >= 1 && i >= 1 && i <= c => Right(BenchmarkShard(i, c))
          case _ => Left(s"not a shard: '$text' (expected index/count, 1 <= index <= count)")
      case _ => Left(s"not a shard: '$text' (expected index/count)")

  /** The `--shard=i/n` option, if there is one, and the other arguments (benchmark names) as they were. */
  def fromArgs(args: List[String]): Either[String, (scala.Option[BenchmarkShard], List[String])] =
    val (options, names) = args.partition(_.startsWith(Option))
    options.headOption.map(option => parse(option.stripPrefix(Option))) match
      case Some(Left(error))  => Left(error)
      case Some(Right(shard)) => Right((Some(shard), names))
      case None               => Right((None, names))
