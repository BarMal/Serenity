package com.serenity.input

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.config.InputConfig
import com.serenity.keystroke.events.Event
import com.serenity.keystroke.translators.TextEntryTranslator
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The window and terminal handlers turn a wheel notch into lines on their own threads, so they read the setting from
  * the router rather than the one captured when they were built.
  */
class InputRouterWheelScrollLinesSpec extends AnyFlatSpec with Matchers:

  "The router's wheel scroll lines" should "start as the default" in {
    InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync().wheelScrollLines shouldBe
      InputConfig().wheelScrollLines
  }

  it should "follow the value it was last given" in {
    val router = InputRouter.create[IO, Event](new TextEntryTranslator).unsafeRunSync()

    router.setWheelScrollLines(7).unsafeRunSync()

    router.wheelScrollLines shouldBe 7
  }
