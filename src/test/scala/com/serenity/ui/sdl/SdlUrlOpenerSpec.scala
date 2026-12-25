package com.serenity.ui.sdl

import java.net.URI

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlUrlOpenerSpec extends AnyFlatSpec with Matchers:

  private val page = URI.create("https://github.com/BarMal/Serenity/releases?tab=all&q=1")

  "The SDL URL opener" should "hand SDL the URL exactly, query and all" in {
    val asked  = Ref.unsafe[IO, List[String]](Nil)
    val opener = SdlUrlOpener.of(url => asked.update(_ :+ url).as(Right(())))
    opener(page).unsafeRunSync()
    asked.get.unsafeRunSync() shouldBe List(page.toString)
  }

  it should "fail, with SDL's reason, when SDL cannot open it, so the caller's notice carries the URL" in {
    val refused = SdlError.Call("SDL_OpenURL", "no browser")
    val outcome = SdlUrlOpener.of(_ => IO.pure(Left(refused)))(page).attempt.unsafeRunSync()
    outcome.left.map(error => (error.getClass, error.getMessage)) shouldBe
      Left((classOf[UnsupportedOperationException], refused.describe))
  }
