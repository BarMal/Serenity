package com.serenity

import java.net.URI

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.command.{Command, CommandCategory, CommandIntent, FileIntent}
import com.serenity.io.ReleasesPage
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StateManagerUrlOpenerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  "A state manager" should "open the releases page with the URL opener its window host gave it" in {
    val opened = Ref.unsafe[IO, List[URI]](Nil)
    val manager = acquire(
      StateManager
        .apply(
          testLogger("StateManagerUrlOpenerSpec"),
          sessionRootOverride = Some(TestTemp.directory("url-opener-state-manager")),
          urlOpener = uri => opened.update(_ :+ uri)
        )
    ).unsafeRunSync()

    manager
      .executeCommand(
        Command.typed(
          "open-releases-page",
          "Open releases page",
          CommandIntent.File(FileIntent.OpenReleasesPage),
          CommandCategory.File
        )
      )
      .unsafeRunSync()

    opened.get.unsafeRunSync() shouldBe List(ReleasesPage.uri)
  }
