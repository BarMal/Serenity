package com.serenity.perf

import cats.effect.unsafe.IORuntime
import cats.effect.{ExitCode, IO, IOApp}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.{InsertChar, ModalDismiss, ModalInsertChar, ToggleCommandRunner}
import com.serenity.testkit.StateManagerOwner
import com.serenity.ui.animation.AnimationPose
import com.serenity.ui.sdl.{Sdl, SdlGlWindow}
import com.serenity.ui.skia.SkiaGlPresenter

/** What the palette's fade costs around it (`docs/design-language.md`, Performance impact analysis): each row with the
  * fade off and on, from handing a changed state to the painter until its swap has returned. The poses are played with
  * nothing waited for between them, so `pose` is what one costs, not how often it comes.
  *
  * On a window of the laptop's size at 2x, on SDL's `offscreen` driver unless `-Dserenity.sdl3.driver` names another.
  * Not part of the perf gate; run it as [[SkiaGlPresentBenchmarks]] is, or from the perf jar.
  */
private[perf] object PaletteFadeBenchmarks extends IOApp:

  private val Scale         = 2
  private val StepsPerRound = 30
  private val Rounds        = 4
  private val Hz            = 60.0

  /** What was timed, in the order it was: a row's readings are all of one name. */
  private type Readings = Vector[(String, Double)]

  def run(args: List[String]): IO[ExitCode] =
    for
      sdl <- IO(Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)).fold(e => sys.error(e.describe), identity))
      _   <- measured(sdl).flatMap(readings => IO(report(readings)))
    yield ExitCode.Success

  private def measured(sdl: Sdl): IO[Readings] =
    val (width, height) = (LaptopFrameBenchmarks.LogicalWidthPx, LaptopFrameBenchmarks.LogicalHeightPx)
    val driver          = sys.props.getOrElse("serenity.sdl3.driver", "offscreen")
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("palette fade", width * Scale, height * Scale, Some(driver), swapInterval = 0))
      .use {
        case Left(error) => IO.raiseError(new IllegalStateException(error.describe))
        case Right(window) =>
          SkiaGlPresenter.open(window).use {
            case Left(error) => IO.raiseError(new IllegalStateException(error.describe))
            case Right(presenter) =>
              window.renderer
                .flatMap(name => IO.println(s"driver=$driver renderer=$name ${width * Scale}x${height * Scale}")) *>
                IO.blocking(rounds(presenter, width, height))
          }
      }

  /** Off and on in turn, the order reversed each round; the first round of each only warms the JVM up. */
  private def rounds(presenter: SkiaGlPresenter, width: Int, height: Int): Readings =
    val kinds = List("off" -> FadingEditor.still, "on" -> FadingEditor.animated)
    (0 to Rounds).toVector.flatMap { round =>
      val readings = (if round % 2 == 0 then kinds else kinds.reverse).toVector.flatMap((name, config) =>
        steps(presenter, width, height, config).map((row, ms) => s"$row.$name" -> ms)
      )
      if round == 0 then Vector.empty else readings
    }

  private def timed(row: String)(work: => Unit): (String, Double) =
    val started = System.nanoTime()
    work
    row -> (System.nanoTime() - started) / 1e6

  private def steps(presenter: SkiaGlPresenter, width: Int, height: Int, config: AppConfig): Readings =
    given IORuntime = IORuntime.global
    StateManagerOwner.scoped {
      val editor = FadingEditor(presenter, width, height, Scale.toDouble, config)
      editor.start()

      def painted(row: String): (String, Double) =
        editor.settle()
        timed(row)(editor.paintLatest())

      def poses(row: String, all: Vector[AnimationPose]): Readings =
        all.map(pose => timed(row)(editor.pose(pose)))

      val readings = (0 until StepsPerRound).toVector.flatMap { step =>
        editor.handle(InsertChar(('a' + step % 26).toChar))
        val typed = painted("key")
        editor.handle(ToggleCommandRunner)
        val opened  = painted("open")
        val opening = if editor.moves.isDefined then editor.poses(Hz) else Vector.empty
        val fadedIn = poses("pose_opening", opening)
        if opening.nonEmpty then editor.finish()
        editor.handle(ModalInsertChar('s'))
        val first = painted("first_palette_key")
        editor.handle(ModalInsertChar('a'))
        val second = painted("palette_key")
        editor.handle(ModalDismiss)
        val closed  = painted("close")
        val closing = if editor.moves.isDefined then editor.poses(Hz) else Vector.empty
        val before  = poses("pose_closing", closing.take(closing.size / 2))
        editor.handle(InsertChar('x'))
        val midway = painted("key_while_closing")
        val after  = poses("pose_closing", closing.drop(closing.size / 2))
        if closing.nonEmpty then editor.finish()
        Vector(typed, opened, first, second, closed, midway) ++ fadedIn ++ before ++ after
      }
      require(editor.reported.isEmpty, editor.reported.mkString("; "))
      readings
    }

  private def report(readings: Readings): Unit =
    println("row,samples,p50_ms,p95_ms")
    readings.groupMap(_._1)(_._2).toVector.sortBy(_._1).foreach { (row, all) =>
      val sorted = all.sorted
      println(f"$row,${sorted.size},${sorted(sorted.size / 2)}%.3f,${sorted(sorted.size * 95 / 100)}%.3f")
    }
