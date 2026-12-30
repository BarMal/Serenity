package com.serenity

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import com.serenity.command.{CommandCategory, CommandIntent, FileFinderCommands, NavigationIntent}
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4: picking a heading in another of the book's sources opens that file at the heading's line, or goes to the
  * line in the buffer already showing it.
  */
class OpenFileAtLineSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private def settled(stateManager: StateManager, command: com.serenity.command.Command): AppState =
    (stateManager.executeCommand(command) >> stateManager.runtimeLifecycle.awaitEffects >>
      stateManager.getCurrentState).unsafeRunSync()

  private def chapter(): java.nio.file.Path =
    val dir = TestTemp.directory("open-file-at-line")
    Files.writeString(dir.resolve("02.md"), "# Night\none\n\n## Harbour\ntwo\n", StandardCharsets.UTF_8)

  "Opening a file at a line" should "open the file with the cursor at the start of that line" in {
    val path         = chapter()
    val stateManager = createStateManager("OpenFileAtLineSpec")

    val state = settled(stateManager, FileFinderCommands.openFileAtLine(path, 3))

    state.focusedBufferId.flatMap(state.persisted.buffers.get).flatMap(_.document.filePath) shouldBe Some(path)
    state.activeCursorPosition shouldBe Some(CursorPosition(3, 0))
  }

  it should "go to the line in the buffer already showing the file, without opening it again" in {
    val path         = chapter()
    val stateManager = createStateManager("OpenFileAtLineSpec")
    val _            = settled(stateManager, FileFinderCommands.openFile(path))

    val state = settled(stateManager, FileFinderCommands.openFileAtLine(path, 3))

    state.persisted.buffers.values.count(_.document.filePath.contains(path)) shouldBe 1
    state.focusedBufferId.flatMap(state.persisted.buffers.get).flatMap(_.document.filePath) shouldBe Some(path)
    state.activeCursorPosition shouldBe Some(CursorPosition(3, 0))
  }

  it should "be a jump Navigate Back returns from, to where the cursor was before the file opened" in {
    val path         = chapter()
    val origin       = Files.writeString(path.resolveSibling("01.md"), "# Arrival\none\ntwo\nthree\n")
    val stateManager = createStateManager("OpenFileAtLineSpec")
    val _            = settled(stateManager, FileFinderCommands.openFileAtLine(origin, 2))
    val _            = settled(stateManager, FileFinderCommands.openFileAtLine(path, 3))

    val back = settled(
      stateManager,
      com.serenity.command.Command.typed(
        "navigate-back",
        "Go back.",
        CommandIntent.Navigation(NavigationIntent.NavigateBack),
        CommandCategory.View
      )
    )

    back.focusedBufferId.flatMap(back.persisted.buffers.get).flatMap(_.document.filePath) shouldBe Some(origin)
    back.activeCursorPosition shouldBe Some(CursorPosition(2, 0))
  }
