package com.serenity

import java.nio.file.{Files, Path}
import javax.imageio.ImageIO

import cats.effect.unsafe.implicits.global
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.ui.layout.{LayoutEngine, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Notice-strip prototype (#2570): every notice as a full-width strip on the top or bottom edge, through the real Skia
  * renderer. With `NOTICE_STRIP_DIR=<dir>` set each frame is also written there as a PNG.
  */
class NoticeStripPrototypeSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val viewport  = ViewportSize(120, 34)
  private val directory = sys.env.get("NOTICE_STRIP_DIR").map(Path.of(_))

  private val document =
    """Chapter three

      |The lamps along the quay had gone out one by one, and Marta walked the last stretch by the sound of the water
      |against the stones. She had told nobody she was coming back. The ferry man had looked at her bag, then at her
      |shoes, and had said nothing, which she took for kindness.
      |
      |At the end of the quay the shutters of the net-mender's house were open. A single candle burned in the window,
      |and in its light a figure bent over a table, working a needle through something dark and heavy.
      |
      |"You are late," the figure said, without looking up. "The tide was at the turn an hour ago."
      |""".stripMargin

  private val infoNotice = Notice(NoticeLevel.Info, "Saved chapter-3.md")
  private val warning =
    Notice(NoticeLevel.Warning, "chapter-3.md changed on disk since it was opened; saving will overwrite it")

  private val error = Notice(
    NoticeLevel.Error,
    "Could not save chapter-3.md: permission denied",
    hint = Some("Check the folder is writable")
  )

  private val question = Notice(
    NoticeLevel.Info,
    "Scala language server: New sbt workspace detected, would you like to import the build?",
    prompt = Some(NoticePrompt(NoticePromptId(1), List("Import build", "Not now", "Don't ask again")))
  )

  private val long = Notice(
    NoticeLevel.Warning,
    "The language server for this project stopped responding and was restarted twice in the last minute. Completion, " +
      "hover and diagnostics are paused until it is back; if this keeps happening, check the server log for the cause " +
      "and make sure the project builds from the command line before reopening the folder in the editor."
  )

  private def openDocument(driver: UiScenarioDriver): Unit =
    val notes   = driver.stateManager.createBuffer("Notes", None).unsafeRunSync()
    val chapter = driver.stateManager.createBuffer(document, None).unsafeRunSync()
    val pane    = PaneId(0)
    driver
      .updateState(state =>
        state.copy(persisted =
          state.persisted.copy(
            bufferOrder = List(notes, chapter),
            layout = state.persisted.layout.copy(
              editorPanes = Map(pane -> EditorPane.withBuffer(pane, chapter)),
              activeEditorPaneId = Some(pane)
            ),
            focus = Focus.EditorPane(pane)
          )
        )
      )
      .unsafeRunSync()

  private def stripRects(state: AppState) =
    LayoutEngine.calculateLayoutWithUIUncached(state, viewport, 0.0).cornerOverlayStack.map(_._2)

  private def shownAt(edge: Option[String], state: AppState, notice: Notice): AppState =
    edge.foreach(System.setProperty("serenity.notice.strip", _))
    try NoticeReducer.shown(state, notice, 0L)
    finally System.clearProperty("serenity.notice.strip")

  private def scenarios(edge: Option[String]): List[(String, AppState => AppState)] =
    def unfocused(notice: Notice): AppState => AppState = state =>
      val after = shownAt(edge, state, notice)
      after.copy(persisted = after.persisted.copy(focus = state.persisted.focus))
    def focused(notice: Notice): AppState => AppState = state =>
      NoticeReducer.highlighted(shownAt(edge, state, notice), NoticePromptId(1), 1)
    List(
      "a-info"             -> ((state: AppState) => shownAt(edge, state, infoNotice)),
      "b-warning"          -> ((state: AppState) => shownAt(edge, state, warning)),
      "b-error"            -> ((state: AppState) => shownAt(edge, state, error)),
      "c-question"         -> unfocused(question),
      "d-question-focused" -> focused(question),
      "e-two-notices"      -> ((state: AppState) => shownAt(edge, shownAt(edge, state, warning), error)),
      "f-long-message"     -> ((state: AppState) => shownAt(edge, state, long))
    )

  for
    edge  <- List(Some("top"), Some("bottom"))
    theme <- List("dark", "light")
  do
    s"A notice strip at the ${edge.get} in the $theme theme" should "span the window on its edge, for every kind of notice" in {
      val driver = UiScenarioDriver
        .create("strip", UiScenarioEnvironment(viewport, deviceScale = 2.0, themeName = theme))
        .unsafeRunSync()
      openDocument(driver)
      val base = driver.state.unsafeRunSync()

      scenarios(edge).foreach { (name, setup) =>
        driver.updateState(_ => setup(base)).unsafeRunSync()
        val frame = driver.renderFrame(s"strip-${edge.get}-$theme-$name").unsafeRunSync()
        directory.foreach { dir =>
          Files.createDirectories(dir)
          ImageIO.write(frame.image, "png", dir.resolve(s"strip-${edge.get}-$theme-$name.png").toFile)
        }
        val rects = stripRects(driver.state.unsafeRunSync())
        withClue(s"$name: ") {
          rects should not be empty
          rects.foreach(_.width shouldBe viewport.width)
          if edge.contains("top") then rects.map(_.y).min shouldBe 0
          else rects.map(_.bottom).max shouldBe viewport.height
        }
      }
    }

  "Today's corner notice" should "paint for comparison" in {
    val driver = UiScenarioDriver
      .create("corner", UiScenarioEnvironment(viewport, deviceScale = 2.0, themeName = "dark"))
      .unsafeRunSync()
    openDocument(driver)
    driver.updateState(shownAt(None, _, question)).unsafeRunSync()
    val frame = driver.renderFrame("corner-dark-question").unsafeRunSync()
    directory.foreach { dir =>
      Files.createDirectories(dir)
      ImageIO.write(frame.image, "png", dir.resolve("corner-dark-question.png").toFile)
    }
    stripRects(driver.state.unsafeRunSync()).foreach(_.width should be <= 60)
    stripRects(driver.state.unsafeRunSync()) should not be empty
  }
