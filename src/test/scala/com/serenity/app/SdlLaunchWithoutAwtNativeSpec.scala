package com.serenity.app

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.TimeUnit

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.sys.process.Process

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO, Ref, Resource}
import com.serenity.TestTemp
import com.serenity.testkit.SdlNativeTest
import com.serenity.ui.sdl.SdlLibrary
import fs2.{io, text}
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A launch on the SDL host never starts AWT: SDL owns the window, the input and the clipboard, and an AWT toolkit
  * beside it costs startup time and can fight SDL for the display. The app runs as the user starts it, `Main
  * --window-host=sdl3`, in a child JVM with `-verbose:class`, which lists every class the launch touched; ci/sdl3/vkbd
  * types into its window as a keyboard would. Run with `sbt sdlNativeTest`.
  */
@DoNotDiscover
class SdlLaunchWithoutAwtNativeSpec extends AnyFlatSpec with Matchers:

  // Read apart from `assume`, which would print the whole environment into the log of a run without one.
  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private val Forbidden = List("java.awt.", "sun.awt.", "javax.swing.", "sun.java2d.")

  private val ReadyLine = "Initial render completed"

  private lazy val vkbd: String = sys.env.getOrElse(
    "SERENITY_VKBD",
    fail("ci/sdl3/with-sway.sh did not build the virtual keyboard: it needs libwayland-dev and libxkbcommon-dev")
  )

  // evdev codes, from linux/input-event-codes.h
  private val (keyH, keyE, keyL, keyO, keyEnter)            = (35, 18, 38, 24, 28)
  private val (keyA, keyC, keyV, keyS, keyQ, keyEsc)        = (30, 46, 47, 31, 16, 1)
  private val (keyPageDown, leftCtrl, keyP, keyR)           = (109, 29, 25, 19)
  private def tap(code: Int): List[String]                  = List(s"t$code")
  private def withCtrl(code: Int): List[String]             = List(s"p$leftCtrl", s"t$code", s"r$leftCtrl")
  private def pause(duration: FiniteDuration): List[String] = List(s"s${duration.toMillis}")

  /** Type, select all, copy, paste, page down, open the file dialog and leave it, open the releases page from the
    * command palette, save, then quit. Without a browser to hand the page to, as on CI's sway, opening it fails; the
    * attempt is what must not load AWT.
    */
  private val session: List[String] =
    List(keyH, keyE, keyL, keyL, keyO, keyEnter).flatMap(tap) ++ pause(500.millis) ++
      withCtrl(keyA) ++ withCtrl(keyC) ++ withCtrl(keyV) ++ pause(500.millis) ++
      tap(keyPageDown) ++ tap(keyPageDown) ++ pause(500.millis) ++
      withCtrl(keyO) ++ pause(3.seconds) ++ tap(keyEsc) ++ pause(1.second) ++
      withCtrl(keyP) ++ pause(500.millis) ++ List(keyR, keyE, keyL, keyE, keyA, keyS, keyE, keyS).flatMap(tap) ++
      pause(500.millis) ++ tap(keyEnter) ++ pause(1500.millis) ++
      withCtrl(keyS) ++ pause(1.second) ++ withCtrl(keyQ)

  final private case class Launch(exitCode: Int, output: Vector[String]):
    def awtClasses: Vector[String] =
      output.filter(line => Forbidden.exists(prefix => line.contains(s" $prefix") || line.contains(s"[$prefix")))

  private def javaBin: String = Paths.get(System.getProperty("java.home"), "bin", "java").toString

  /** The editor launched on `document` with its own home, so nothing of the user's is read or written. `keys` are typed
    * once the first frame is on screen; with none, the launch is expected to end by itself.
    */
  private def launch(home: Path, libraryPath: String, document: Path, keys: List[String]): Launch =
    val builder = new ProcessBuilder(
      List(
        javaBin,
        "-Xshare:auto",
        "-verbose:class",
        s"-Duser.home=$home",
        s"-D${SdlLibrary.PathProperty}=$libraryPath",
        "-cp",
        testClasspath,
        "Main",
        "--window-host=sdl3",
        document.toString
      ).asJava
    ).redirectErrorStream(true)
    List("XDG_CONFIG_HOME", "XDG_STATE_HOME", "XDG_DATA_HOME", "XDG_CACHE_HOME").foreach(builder.environment.remove)
    // The releases page goes to `xdg-open`, which would hand it to the runner's own browser through the desktop's
    // registered handler; with no desktop and no handlers to find, it runs `$BROWSER`, here a command that does nothing.
    val noHandlers = Files.createDirectories(home.resolveSibling("no-url-handlers"))
    builder.environment.putAll(
      Map(
        "BROWSER"             -> "true",
        "XDG_CURRENT_DESKTOP" -> "",
        "XDG_DATA_DIRS"       -> noHandlers.toString,
        "XDG_CONFIG_DIRS"     -> noHandlers.toString
      ).asJava
    )

    Resource
      .make(IO.blocking(builder.start()))(process => IO.blocking(process.destroyForcibly()).void)
      .use { process =>
        for
          lines <- Ref.of[IO, Vector[String]](Vector.empty)
          ready <- Deferred[IO, Unit]
          reader <- io
            .readInputStream(IO.pure(process.getInputStream), 8192, closeAfterUse = false)
            .through(text.utf8.decode)
            .through(text.lines)
            .evalTap(line => lines.update(_ :+ line) >> IO.whenA(line.contains(ReadyLine))(ready.complete(()).void))
            .compile
            .drain
            .start
          _ <- IO.whenA(keys.nonEmpty)(
            ready.get.timeoutTo(2.minutes, lines.get.flatMap(seen => IO(fail(s"no first frame:\n${tail(seen)}")))) >>
              IO.blocking(Process(vkbd :: "us" :: "" :: "" :: "s300" :: keys).!)
                .flatMap(status => IO(withClue("vkbd")(status shouldBe 0)))
          )
          exited <- IO.blocking(process.waitFor(2, TimeUnit.MINUTES))
          // A launch that hangs keeps its output open, so say what it last printed rather than time out on the reader.
          _ <- lines.get.flatMap(seen => IO(withClue(s"the launch did not end:\n${tail(seen)}")(exited shouldBe true)))
          _ <- reader.join.timeoutTo(
            10.seconds,
            lines.get.flatMap(seen => IO(fail(s"the launch ended but its output stayed open:\n${tail(seen)}")))
          )
          output <- lines.get
        yield Launch(process.exitValue(), output)
      }
      .unsafeRunSync()

  private def tail(output: Vector[String]): String =
    output.filterNot(_.contains("[class,load]")).takeRight(40).mkString("\n")

  private def document(folder: Path): Path =
    Files.writeString(folder.resolve("doc.txt"), (1 to 300).map(n => s"line $n").mkString("", "\n", "\n"))

  "An SDL launch" should "load no AWT class while it types, copies, pastes, pages, opens the file dialog and the " +
    "releases page, and quits, on its first run and when it returns" taggedAs SdlNativeTest in {
      assume(onWayland, "no Wayland compositor to open a window on")
      val libraryPath = sys.props.getOrElse(SdlLibrary.PathProperty, fail(s"-D${SdlLibrary.PathProperty} is not set"))
      TestTemp.within("sdl-no-awt") { folder =>
        val home = Files.createDirectory(folder.resolve("home"))
        val doc  = document(folder)
        List("first run", "returning").foreach { run =>
          val launched = launch(home, libraryPath, doc, session)
          withClue(s"$run:\n${tail(launched.output)}\n")(launched.exitCode shouldBe 0)
          withClue(s"$run: ")(launched.awtClasses shouldBe Vector.empty)
        }
      }
    }

  it should "load no AWT class when libSDL3 cannot be loaded and it reports the failure" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to open a window on")
    TestTemp.within("sdl-no-awt-failure") { folder =>
      val home     = Files.createDirectory(folder.resolve("home"))
      val noSdl    = Files.createDirectory(folder.resolve("no-sdl"))
      val launched = launch(home, noSdl.toString, document(folder), keys = Nil)
      withClue(tail(launched.output))(launched.exitCode should not be 0)
      launched.output.exists(_.contains("Serenity could not start")) shouldBe true
      launched.awtClasses shouldBe Vector.empty
    }
  }

  private lazy val testClasspath: String =
    val stream = Option(getClass.getResourceAsStream("/crash/test-classpath.txt"))
      .getOrElse(fail("build.sbt did not generate crash/test-classpath.txt"))
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
    finally stream.close()
