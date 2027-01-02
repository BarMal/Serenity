package com.serenity.perf

import java.util.concurrent.atomic.AtomicReference

import scala.util.Random

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.keystroke.events.InsertChar
import com.serenity.rope.Balance
import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.StateManagerOwner

/** `skia.laptop.render.typing_frame_2x` in lines that mix Latin, Cyrillic, Korean and emoji, and in lines of Latin with
  * joined emoji and variants, with new text on every call: one call is the keystroke through the `StateManager` and the
  * damaged frame it reports. Such text was shaped through Skiko's `TextLine`, at 5 to 8 ms for each new piece of it
  * (#3181).
  *
  * {{{xvfb-run -a sbt "app/Test/runMain com.serenity.perf.MixedScriptTypingBenchmarks"}}}
  */
private[perf] object MixedScriptTypingBenchmarks:

  given Balance = Balance.default

  private val MixedScripts = Vector(
    "lorem",
    "ipsum",
    "dolor",
    "sit",
    "привет",
    "сегодня",
    "работа",
    "город",
    "한국어",
    "문장은",
    "오늘",
    "편집기",
    "\ud83d\ude42",
    "\ud83d\ude80",
    "\ud83c\udf89"
  )

  /** A family, two hearts, a rainbow flag and a keycap: characters joined or varied by ones that show nothing. */
  private val JoinedEmoji = Vector(
    "lorem",
    "ipsum",
    "dolor",
    "\ud83d\udc69\u200d\ud83d\udc67",
    "\u2764\ufe0f",
    "\u2764\ufe0f\u200d\ud83d\udd25",
    "\ud83c\udff3\ufe0f\u200d\ud83c\udf08",
    "1\ufe0f\u20e3"
  )

  private val WordsPerParagraph = 40

  private def prose(words: Vector[String], paragraphs: Int): String =
    val random = new Random(11)
    Vector
      .fill(paragraphs)(Vector.fill(WordsPerParagraph)(words(random.nextInt(words.size))).mkString(" "))
      .mkString("\n")

  private def letters: Iterator[Char] =
    val random = new Random(42)
    Iterator.continually(random.nextInt(7)).map {
      case 0     => ' '
      case 1 | 2 => ('a' + random.nextInt(26)).toChar
      case 3 | 4 => ('\u0430' + random.nextInt(32)).toChar
      case _     => ('\uac00' + random.nextInt(11172)).toChar
    }

  def benchmarks(using IORuntime, StateManagerOwner): List[BenchmarkRunner.Benchmark] =
    typing("laptop.render.typing_frame_2x.mixed_scripts.skia_raster", MixedScripts) ++
      typing("laptop.render.typing_frame_2x.joined_emoji.skia_raster", JoinedEmoji)

  private def typing(name: String, words: Vector[String])(using
    IORuntime,
    StateManagerOwner
  ): List[BenchmarkRunner.Benchmark] =
    lazy val (stateManager, _) =
      LaptopFrameBenchmarks.stateManagerHolding(prose(words, paragraphs = 300), cursorLine = 150, cursorColumn = 40)
    def current: AppState = stateManager.getCurrentState.unsafeRunSync()
    lazy val frames       = LaptopFrameBenchmarks.PersistingFrames(presents = true)
    lazy val shown        = AtomicReference(current)
    lazy val firstFrame   = frames.render(shown.get, Damage.Everything)
    val typed             = letters
    def typeAndShow(): FramePixels =
      stateManager.applyEvent(InsertChar(typed.next())).unsafeRunSync()
      val after  = current
      val before = shown.getAndSet(after)
      frames.render(after, DamageProducer.forTransition(before, after))
    BenchmarkRunner.Benchmark.sharing((stateManager, frames, shown, firstFrame))(
      List(
        BenchmarkRunner.Benchmark(
          name,
          3,
          BenchmarkIterationCounts.RandomTyping,
          () =>
            val before = current
            assert(LaptopFrameBenchmarks.hasPixels(typeAndShow()), "typing a letter drew nothing")
            assert(current.persisted.buffers != before.persisted.buffers, "typing a letter changed nothing")
          ,
          () => typeAndShow(),
          growing = Some(BenchmarkRunner.Growing(warmups = 40))
        )
      )
    )

  def main(args: Array[String]): Unit = BenchmarkMain.run {
    StateManagerOwner.scoped:
      given IORuntime = IORuntime.global
      BenchmarkRunner.printResults(BenchmarkRunner.runMatching(args.toList, AllThreadsRows(benchmarks)))
  }
