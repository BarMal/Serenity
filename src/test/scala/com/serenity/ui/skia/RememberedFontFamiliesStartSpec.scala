package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.app.AppRuntime
import com.serenity.config.AppConfig
import com.serenity.frontend.FrontendRuntime
import com.serenity.input.{InputHandler, SystemClipboard}
import com.serenity.keystroke.KeyStrokeInfo
import com.serenity.keystroke.events.Event
import com.serenity.rope.Balance
import com.serenity.state.manager.RenderCaches
import com.serenity.state.models.{AppState, Damage}
import com.serenity.testkit.HangBound
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.ViewportSize
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.{NoOpFactory, NoOpLogger}
import org.typelevel.log4cats.{Logger, LoggerFactory}

final class RememberedFontFamiliesStartSpec extends AnyFlatSpec with Matchers:

  private given Balance           = Balance.default
  private given LoggerFactory[IO] = NoOpFactory[IO]
  private given Logger[IO]        = NoOpLogger[IO]

  private object SilentInput extends InputHandler[IO]:
    override def keyStrokeInfoStream: Stream[IO, KeyStrokeInfo] = Stream.never
    override def eventStream: Stream[IO, Event]                 = Stream.never
    override def shutdown: IO[Unit]                             = IO.unit

  "The installed font families" should "be read once the first frame is drawn, and not before" in {
    val happened = AtomicReference(Vector.empty[String])
    val fonts = new InstalledFonts:
      def names: List[String] =
        happened.updateAndGet(_ :+ "fonts read")
        Nil
      def classify(index: Int): Option[FontFamilyRecord.Offered] = None
    val drawn = (_: AppState, _: Boolean, _: Option[RenderColor], _: Damage, _: RenderCaches) =>
      IO(happened.updateAndGet(_ :+ "frame")).void
    TestTemp.within("font-families") { folder =>
      val remembered = RememberedFontFamilies(FontFamilyStore(folder.resolve("font-families.json")), fonts)

      val program = AppRuntime.run(
        systemClipboard = SystemClipboard.infallible[IO](read = IO.none, write = _ => IO.unit),
        initialViewportSize = ViewportSize(100, 30),
        checkResize = IO.pure(None),
        runtime =
          FrontendRuntime(inputHandler = _ => IO.pure(SilentInput), renderFull = drawn, renderCursorOnly = drawn),
        appConfig = AppConfig.default,
        onFirstFrame = remembered.rememberInBackground,
        fontFamilies = remembered.catalogue,
        awaitExternalQuit = (IO.sleep(20.millis) >> IO(happened.get)).iterateUntil(_.contains("fonts read")).void
      )

      HangBound.unsafeRunTimed(program, 20.seconds).getOrElse(fail("the fonts were never read"))
      happened.get.headOption shouldBe Some("frame")
      happened.get.count(_ == "fonts read") shouldBe 1
    }
  }
