package com.serenity

import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.keystroke.events.*
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.*
import com.serenity.testkit.{ArgbPixels, ReleasesStateManagers}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The selected find match in the rendered page: text and caret drawn over it in the page's colour, on the accent. */
class CurrentFindMatchRenderSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  private val content    = "needle one\nplain\nneedle two"
  private val onMatch    = CursorPosition(0, 0)
  private val insideIt   = CursorPosition(0, 3)
  private val atItsEnd   = CursorPosition(0, 6)
  private val offMatches = CursorPosition(1, 2)

  final private case class Palette(theme: String, page: Int, accent: Int, text: Int)

  private val palettes = List(
    Palette("dark", page = 0x0b0f14, accent = 0xf4d03f, text = 0xf5f7fa),
    Palette("light", page = 0xfdfdfd, accent = 0x0066cc, text = 0x102a43)
  )

  private def editing(at: CursorPosition)(state: AppState): AppState =
    val buffer = state.activeBuffer.getOrElse(fail("no active buffer"))
    val withoutStartPage = state.runtime.uiSurfaces.filterNot(_.content match
      case SurfaceContent.StartPage(_) => true
      case _                           => false)
    state.copy(
      persisted = state.persisted.copy(
        focus = Focus.EditorPane(state.persisted.layout.activeEditorPaneId.getOrElse(fail("no active pane"))),
        buffers = state.persisted.buffers.updated(
          buffer.id,
          buffer.copy(document = buffer.document.withContent(Rope(content)), editing = EditingState(List(at)))
        )
      ),
      runtime = state.runtime.copy(uiSurfaces = withoutStartPage)
    )

  /** The page with the first "needle" the selected match and the document, not Find's field, holding the caret. */
  private def frameWithCaretAt(palette: Palette, caret: CursorPosition): ArgbPixels =
    val environment = UiScenarioEnvironment(themeName = palette.theme)
    val driver      = acquire(UiScenarioDriver.create("current-find-match", environment)).unsafeRunSync()
    val finding     = OpenFind :: "needle".map(InsertChar(_)).toList
    (driver.updateState(editing(onMatch)) >> finding.traverse_(driver.dispatch) >>
      driver.stateManager.runtimeLifecycle.awaitEffects >>
      driver.updateState(state => movedTo(caret)(state))).unsafeRunSync()
    driver.renderFrame(s"${palette.theme}-${caret.line}-${caret.column}").unsafeRunSync().pixels

  private def movedTo(caret: CursorPosition)(state: AppState): AppState =
    val buffer = state.activeBuffer.getOrElse(fail("no active buffer"))
    FindHighlights.currentIn(state, buffer).map(_.start) shouldBe Some(onMatch)
    state.copy(persisted =
      state.persisted.copy(
        focus = Focus.EditorPane(state.persisted.layout.activeEditorPaneId.getOrElse(fail("no active pane"))),
        buffers = state.persisted.buffers.updated(buffer.id, buffer.copy(editing = EditingState(List(caret))))
      )
    )

  /** The rows of pixels the selected match's ground fills, and where it starts and ends across. */
  private def groundOf(pixels: ArgbPixels, accent: Int): (Range, Range) =
    val longRuns = (0 until pixels.heightPx).flatMap { y =>
      val at = (0 until pixels.widthPx).filter(x => pixels.rgbAt(x, y) == accent)
      Option.when(at.sizeIs > 20)((y, at.min, at.max))
    }
    val top  = longRuns.headOption.map(_._1).getOrElse(fail("no match is drawn on the accent"))
    val rows = longRuns.takeWhile((y, _, _) => y < top + 40)
    (rows.map(_._1).min to rows.map(_._1).max, rows.map(_._2).min to rows.map(_._3).max)

  /** Small letters are smoothed into their ground, so few or none of their pixels are exactly the text's colour. */
  private def near(colour: Int)(drawn: Int): Boolean =
    List(16, 8, 0).forall(shift => math.abs(((colour >> shift) & 0xff) - ((drawn >> shift) & 0xff)) <= 0x20)

  private def coloursWhereDifferent(shown: ArgbPixels, base: ArgbPixels, rows: Range, columns: Range): Set[Int] =
    (for
      y <- rows
      x <- columns if shown.rgbAt(x, y) != base.rgbAt(x, y)
    yield shown.rgbAt(x, y)).toSet

  palettes.foreach { palette =>
    lazy val withoutCaret    = frameWithCaretAt(palette, offMatches)
    lazy val (rows, columns) = groundOf(withoutCaret, palette.accent)

    s"The selected match in the ${palette.theme} theme" should "be the accent, with its text in the page's colour" in {
      val drawn = (for y <- rows; x <- columns yield withoutCaret.rgbAt(x, y)).toSet

      drawn should contain(palette.accent)
      drawn.exists(near(palette.page)) shouldBe true
      drawn.exists(near(palette.text)) shouldBe false
    }

    List("its start" -> onMatch, "its middle" -> insideIt).foreach { (place, caret) =>
      it should s"show a caret at $place, in the page's colour" in {
        coloursWhereDifferent(frameWithCaretAt(palette, caret), withoutCaret, rows, columns) shouldBe Set(palette.page)
      }
    }

    it should "leave a caret at its end, which stands on the page beside it, in the caret's own colour" in {
      val beside = (columns.last + 1) to (columns.last + 4)
      coloursWhereDifferent(frameWithCaretAt(palette, atItsEnd), withoutCaret, rows, beside) shouldBe Set(
        palette.accent
      )
    }
  }
