package com.serenity.ui.sdl

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The SDL host's clipboard against the real library, called from off the SDL thread as the app calls it. Run with
  * `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlClipboardNativeSpec extends AnyFlatSpec with Matchers:

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  "The SDL host's clipboard" should "carry Unicode text out and back through the window's SDL thread" taggedAs SdlNativeTest in {
    val read = SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("clipboard spec", 320, 240, Some("offscreen")))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use { window =>
        val clipboard = SdlClipboard(window)
        clipboard.writeText("copied é中 ✓") >> clipboard.readText
      }
      .timeout(30.seconds)
      .unsafeRunSync()
    read shouldBe Right(Some("copied é中 ✓"))
  }

  "The SDL host's primary selection" should "carry Unicode text out and back through the window's SDL thread" taggedAs SdlNativeTest in {
    val read = SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("primary selection spec", 320, 240, Some("offscreen")))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use { window =>
        val primary = SdlClipboard.primary(window)
        primary.writeText("selected é中 ✓") >> primary.readText
      }
      .timeout(30.seconds)
      .unsafeRunSync()
    read shouldBe Right(Some("selected é中 ✓"))
  }
