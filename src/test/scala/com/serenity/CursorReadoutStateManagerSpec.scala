package com.serenity

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.command.FileFinderCommands
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.MoveDown
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.AppState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1: with the readout on, a caret that comes to rest gets its readout from the rest lane. */
class CursorReadoutStateManagerSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private def chapter(): Path =
    Files.writeString(
      TestTemp.directory("cursor-readout").resolve("01.md"),
      "# Arrival\none two\n",
      StandardCharsets.UTF_8
    )

  private def restedAfterMovingDown(config: AppConfig): AppState =
    val stateManager: StateManager = createStateManager("CursorReadoutStateManagerSpec", initialConfig = config)
    (stateManager.executeCommand(
      FileFinderCommands.openFile(chapter())
    ) >> stateManager.runtimeLifecycle.awaitEffects >>
      stateManager.applyEvent(MoveDown) >> stateManager.runtimeLifecycle.awaitEffects >>
      stateManager.getCurrentState).unsafeRunSync()

  "A caret at rest" should "be read out once the rest lane runs" in {
    val state = restedAfterMovingDown(AppConfig.default.withReadoutEnabled(true).withReadoutRestMillis(0L))

    state.activeCursorPosition.map(_.line) shouldBe Some(1)
    state.runtime.cursorReadout.map(_.text) shouldBe Some("Arrival")
  }

  it should "not be read out while the readout is off" in {
    restedAfterMovingDown(AppConfig.default).runtime.cursorReadout shouldBe None
  }
