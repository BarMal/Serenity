package com.serenity.perf

import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.CRC32

/** One part of the suite, `index` of `count` (1-based), so that CI can run each part in a job of its own. A shard keeps
  * the suite's order (the warm-up budget is spent in that order).
  *
  * A row's shard is a hash of its name and nothing else. CI runs the base commit's suite and the head's, each picking
  * its own rows, and can compare a row only where one job ran both: with slices by position, each row a commit added
  * moved another over a slice's edge, and that row was not judged. Changing the hash moves most rows at once, so the
  * commit that does so is compared on few of them.
  */
final private[perf] case class BenchmarkShard(index: Int, count: Int):

  def select[A](rows: List[A])(name: A => String): List[A] =
    rows.filter(row => BenchmarkShard.checksum(name(row)) % count == index - 1)

private[perf] object BenchmarkShard:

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

  private def checksum(name: String): Long =
    val crc = new CRC32()
    crc.update(name.getBytes(UTF_8))
    crc.getValue
