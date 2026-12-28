package com.serenity

import java.nio.file.Paths

import cats.effect.unsafe.implicits.global
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.MoveDown
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1: with the readout on, a caret that comes to rest gets its readout from the rest lane. */
class CursorReadoutStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  given Balance = Balance.default

  "A caret at rest" should "be read out once the rest lane runs" in {
    val stateManager = createStateManager(
      "CursorReadoutStateManagerSpec",
      initialConfig = AppConfig.default.withReadoutEnabled(true).withReadoutRestMillis(0L)
    )
    val _ = stateManager.createBuffer("# Arrival\none two\n", Some(Paths.get("/docs/readout.md"))).unsafeRunSync()

    val state =
      (stateManager.applyEvent(MoveDown) >> stateManager.runtimeLifecycle.awaitEffects >>
        stateManager.getCurrentState).unsafeRunSync()

    state.runtime.cursorReadout.map(_.text) shouldBe Some("Arrival")
  }

  it should "not be read out while the readout is off" in {
    val stateManager = createStateManager("CursorReadoutStateManagerSpec", initialConfig = AppConfig.default)
    val _ = stateManager.createBuffer("# Arrival\none two\n", Some(Paths.get("/docs/readout.md"))).unsafeRunSync()

    val state =
      (stateManager.applyEvent(MoveDown) >> stateManager.runtimeLifecycle.awaitEffects >>
        stateManager.getCurrentState).unsafeRunSync()

    state.runtime.cursorReadout shouldBe None
  }
