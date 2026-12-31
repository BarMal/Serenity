package com.serenity.ui.sdl

import java.io.{BufferedReader, InputStreamReader, OutputStreamWriter}

import scala.concurrent.duration.*
import scala.sys.process.Process

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.testkit.SdlNativeTest
import io.circe.parser.parse
import io.circe.{ACursor, Json}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A borderless window on Wayland moving itself after SDL has passed the press on (#2380): with the seat it binds
  * beside SDL's, on a headless sway, pointed at through ci/sdl3/vptr. The window floats, so sway lets it move, and sway
  * says where it is.
  */
@DoNotDiscover
class SdlWindowMoveNativeSpec extends AnyFlatSpec with Matchers:

  private val onWayland = sys.env.contains("WAYLAND_DISPLAY") && sys.env.contains("SWAYSOCK")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private lazy val vptr: String = sys.env.getOrElse(
    "SERENITY_VPTR",
    fail("ci/sdl3/with-sway.sh did not build the virtual pointer: it needs libwayland-dev")
  )

  private val Title = "serenity-move-spec"

  /** The virtual pointer, which answers each command once the compositor has had it. */
  final private class Pointer(process: java.lang.Process):
    private val in  = new OutputStreamWriter(process.getOutputStream)
    private val out = new BufferedReader(new InputStreamReader(process.getInputStream))
    expectOk()

    def send(command: String): IO[Unit] =
      IO.blocking { in.write(command + "\n"); in.flush(); expectOk() } *> IO.sleep(100.millis)

    private def expectOk(): Unit = withClue("vptr's answer")(out.readLine() shouldBe "ok")

    def close(): Unit =
      in.close()
      val _ = process.waitFor()

  private def pointer: cats.effect.Resource[IO, Pointer] =
    cats.effect.Resource.make(IO.blocking(Pointer(new ProcessBuilder(vptr, "1920", "1080").start())))(pointer =>
      IO.blocking(pointer.close())
    )

  private def swaymsg(arguments: String*): IO[String] = IO.blocking(Process("swaymsg" +: arguments).!!)

  /** Where sway has the window, on the output. */
  private def position: IO[(Int, Int)] =
    swaymsg("-t", "get_tree").map { tree =>
      def find(node: Json): Option[Json] =
        if node.hcursor.get[String]("name").contains(Title) then Some(node)
        else
          (node.hcursor.downField("nodes").focus.toList ++ node.hcursor.downField("floating_nodes").focus.toList)
            .flatMap(_.asArray.toList.flatten)
            .collectFirstSome(find)
      val rect: ACursor =
        find(parse(tree).fold(throw _, identity)).getOrElse(fail(s"sway has no $Title")).hcursor.downField("rect")
      (rect.get[Int]("x").fold(throw _, identity), rect.get[Int]("y").fold(throw _, identity))
    }

  // The press SDL passed on reaches the window's own seat a moment later, on SDL's thread.
  private def moveOnceHeld(window: SdlGlWindow, seats: SdlWaylandSeats, tries: Int = 40): IO[Boolean] =
    window
      .onSdlThread(_ => seats.beginMove())
      .flatMap(moved =>
        if moved || tries == 0 then IO.pure(moved) else IO.sleep(50.millis) *> moveOnceHeld(window, seats, tries - 1)
      )

  private def canMove(window: SdlGlWindow, seats: SdlWaylandSeats, tries: Int = 40): IO[Boolean] =
    window
      .onSdlThread(_ => seats.canMove)
      .flatMap(can =>
        if can || tries == 0 then IO.pure(can) else IO.sleep(50.millis) *> canMove(window, seats, tries - 1)
      )

  /** Drags from a point on the window to one 300 to the right and 200 down; `moving` says whether the window starts a
    * move once the press is held. Gives where sway had the window before and after.
    */
  private def dragged(moving: Boolean): ((Int, Int), (Int, Int), Boolean) =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings(Title, 320, 240, Some("wayland"), borderless = true))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .flatMap(window =>
        SdlWaylandSeats
          .of(window)
          .evalMap(seats => IO.fromEither(seats.leftMap(error => new AssertionError(error.describe))))
          .map(seats => (window, seats.getOrElse(fail("no seats on a Wayland window"))))
      )
      .flatMap((window, seats) => pointer.map((window, seats, _)))
      .use { (window, seats, pointer) =>
        for
          _      <- window.clearAndSwap(0f, 0f, 0f) *> IO.sleep(300.millis)
          _      <- swaymsg(s"[title=\"^$Title$$\"]", "floating enable, move position 100 100")
          _      <- IO.sleep(200.millis)
          can    <- canMove(window, seats)
          before <- position
          _      <- pointer.send("a 200 120") *> pointer.send("p")
          moved  <- if moving then moveOnceHeld(window, seats) else IO.pure(false)
          _      <- pointer.send("a 350 220") *> pointer.send("a 500 320") *> pointer.send("r")
          _      <- IO.sleep(300.millis)
          after  <- position
        yield
          withClue("the window's seat should have a pointer once vptr makes one")(can shouldBe true)
          (before, after, moved)
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  "A borderless window on Wayland" should "move itself, with the press SDL passed on, until it is released" taggedAs SdlNativeTest in {
    assume(onWayland, "no sway to move a window on")
    val (before, after, moved) = dragged(moving = true)
    moved shouldBe true
    (after._1 - before._1, after._2 - before._2) shouldBe (300, 200)
  }

  it should "stay where it is when the same drag does not start a move" taggedAs SdlNativeTest in {
    assume(onWayland, "no sway to move a window on")
    val (before, after, _) = dragged(moving = false)
    after shouldBe before
  }

  /** Where sway had a window before and after a drag on its title bar, which the window's control follows as it does in
    * the application: the press reaches it from SDL, and the drag past the threshold starts the move.
    */
  private def draggedByTitleBar: ((Int, Int), (Int, Int)) =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings(Title, 320, 240, Some("wayland"), borderless = true))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .flatMap(window =>
        cats.effect.Resource
          .eval(SdlWindowControl.of(window, com.serenity.ui.layout.CellMetrics(10, 20, 15), _ => ()))
          .evalMap(control => IO.fromEither(control.leftMap(error => new AssertionError(error.describe))))
          .flatMap(control =>
            SdlWaylandSeats
              .of(window)
              .evalMap(seats => IO.fromEither(seats.leftMap(error => new AssertionError(error.describe))))
              .map(seats => seats.getOrElse(fail("no seats on a Wayland window")))
              .evalTap(seats => IO(control.moveWith(seats)))
              .map((control, _))
          )
          .map((window, _))
      )
      .flatMap((window, moving) => pointer.map((window, moving, _)))
      .use {
        case (window, (control, seats), pointer) =>
          // Each step waits for the window's seat to see it, so the move starts while the button is held.
          def until(seen: SdlWaylandSeats => Boolean, tries: Int = 40): IO[Boolean] =
            window
              .onSdlThread(_ => seen(seats))
              .flatMap(now => if now || tries == 0 then IO.pure(now) else IO.sleep(50.millis) *> until(seen, tries - 1))
          def itself(tries: Int = 40): IO[Boolean] =
            IO(control.movesItself).flatMap(can =>
              if can || tries == 0 then IO.pure(can) else IO.sleep(50.millis) *> itself(tries - 1)
            )
          for
            _   <- window.clearAndSwap(0f, 0f, 0f) *> IO.sleep(300.millis)
            _   <- swaymsg(s"[title=\"^$Title$$\"]", "floating enable, move position 100 100")
            _   <- IO.sleep(200.millis)
            can <- itself()
            _ <- IO(
              control.publishChrome(
                ChromeRegions(
                  320,
                  240,
                  IArray(SdlRect(0, 0, 320, 30)),
                  IArray.empty,
                  6,
                  ChromeRegions.MoveBy.Application
                )
              )
            )
            before <- position
            _      <- pointer.send("a 200 115") *> pointer.send("p")
            held   <- until(_.holdsPress)
            _      <- pointer.send("a 210 115")
            begun  <- until(!_.holdsPress)
            _      <- pointer.send("a 350 215") *> pointer.send("a 500 315") *> pointer.send("r")
            _      <- IO.sleep(300.millis)
            after  <- position
          yield
            withClue("the window should move itself once vptr makes a pointer")(can shouldBe true)
            withClue("the window's seat should see the press")(held shouldBe true)
            withClue("the drag past the threshold should start the move")(begun shouldBe true)
            (before, after)
      }
      .timeout(30.seconds)
      .unsafeRunSync()

  it should "move from its title bar once a drag on it passes the threshold" taggedAs SdlNativeTest in {
    assume(onWayland, "no sway to move a window on")
    val (before, after) = draggedByTitleBar
    val (dx, dy)        = (after._1 - before._1, after._2 - before._2)
    withClue(s"moved by ($dx, $dy)") {
      dx should be >= 280
      dy should be >= 190
    }
  }
