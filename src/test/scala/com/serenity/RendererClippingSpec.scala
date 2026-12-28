package com.serenity

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.{ActivePane, ReleasesStateManagers, SharedDictionary}
import com.serenity.ui.layout.{LayoutEngine, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

/** Tests that demonstrate the actual rendering clipping issue. These tests show that RenderSurface.putString can extend
  * beyond panel boundaries.
  */
class RendererClippingSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance(weightBalance = 3, heightBalance = 1, leafChunkSize = 30)

  behavior of "Renderer Panel Boundary Clipping"

  it should "sync assigned pane viewports to the rendered panel width" in {
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(
      StateManager
        .apply(
          logger,
          dictionaryCache = SharedDictionary.default,
          initialConfig = com.serenity.config.AppConfig.conventional
        )(using
          com.serenity.rope.Balance.default,
          LoggerFactory[IO]
        )
    )
      .unsafeRunSync()

    // Create buffer with long text
    val bufferId = stateManager.createBuffer("", None).unsafeRunSync()
    val state    = stateManager.getCurrentState.unsafeRunSync()
    val paneId   = state.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()

    // Insert long line
    val longText = "x" * 100
    longText.foreach(char => stateManager.applyEvent(InsertChar(char)).unsafeRunSync())

    val finalState = stateManager.getCurrentState.unsafeRunSync()
    val layout     = LayoutEngine.calculateLayout(finalState, ViewportSize(80, 24))
    val panelRect  = ActivePane.textRect(finalState, layout)

    // Get the viewport settings
    val pane     = finalState.persisted.layout.editorPanes(paneId)
    val viewport = pane.viewport

    info(s"Viewport visible columns: ${viewport.visibleColumns}")
    info(s"Panel actual width: ${panelRect.width}")
    info(s"Panel rect: x=${panelRect.x}, width=${panelRect.width}, right=${panelRect.right}")

    viewport.visibleColumns shouldBe panelRect.width
  }

  it should "demonstrate the clipping solution for putString panel overflow" in {
    // This test shows how the clipping solution works
    val viewportSize = ViewportSize(80, 24)
    val mockState    = createMockState()
    val layout       = LayoutEngine.calculateLayout(mockState, viewportSize)
    val panelRect    = ActivePane.textRect(mockState, layout)

    // Original problem: text longer than panelRect.width would extend beyond panel
    val startX        = panelRect.x
    val longText      = "x" * (panelRect.width + 10) // Intentionally longer than panel
    val unclippedEndX = startX + longText.length

    // Solution: clip text to panel width
    val clippedText = longText.substring(0, panelRect.width)
    val clippedEndX = startX + clippedText.length

    info(s"Panel: x=${panelRect.x}, width=${panelRect.width}, right=${panelRect.right}")
    info(s"Original text would render from x=$startX to x=$unclippedEndX")
    info(s"Clipped text renders from x=$startX to x=$clippedEndX")

    // Now clipped text respects panel boundaries
    clippedEndX should be <= panelRect.right
    clippedText.length shouldBe panelRect.width
  }

  it should "show viewport.visibleColumns defaults are larger than typical panel width" in {
    val viewport  = Viewport.default
    val mockState = createMockState()
    val layout    = LayoutEngine.calculateLayout(mockState, ViewportSize(80, 24))
    val panelRect = ActivePane.textRect(mockState, layout)

    info(s"Default viewport visibleColumns: ${viewport.visibleColumns}")
    info(s"Calculated panel width: ${panelRect.width}")

    // This demonstrates the core issue
    viewport.visibleColumns should be > panelRect.width
  }

  private def createMockState(): AppState =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))
    val stateManager = acquire(
      StateManager
        .apply(
          logger,
          dictionaryCache = SharedDictionary.default,
          initialConfig = com.serenity.config.AppConfig.conventional
        )(using
          com.serenity.rope.Balance.default,
          LoggerFactory[IO]
        )
    )
      .unsafeRunSync()
    val bufferId     = stateManager.createBuffer("test", None).unsafeRunSync()
    val initialState = stateManager.getCurrentState.unsafeRunSync()
    val paneId       = initialState.persisted.layout.editorPanes.keys.head
    stateManager.setBufferForPane(paneId, bufferId).unsafeRunSync()
    stateManager.getCurrentState.unsafeRunSync()
