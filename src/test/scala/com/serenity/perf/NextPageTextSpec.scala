package com.serenity.perf

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}

import cats.effect.unsafe.IORuntime
import com.serenity.FramePixels
import com.serenity.app.NextPageText
import com.serenity.keystroke.events.{LspEvent, PageDown}
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.{SemanticToken, SemanticTokenData}
import com.serenity.perf.LaptopFrameBenchmarks.{LogicalHeightPx, LogicalWidthPx, PersistingFrames}
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManagerTestFacade.updateState
import com.serenity.state.manager.{DamageProducer, RenderCaches, SceneAhead}
import com.serenity.state.models.{AppState, BufferId, Damage, Modal}
import com.serenity.state.reducers.{ModalStateReducer, SystemEventReducer}
import com.serenity.testkit.{ReleasesStateManagers, TestMeasure}
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.skia.SkiaTextCaches
import com.serenity.ui.theme.{SyntaxElement, TextStyle, ThemeColor}
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The text of the page a PageDown would show, shaped ahead of it by the painter that will draw it, so the frame finds
  * every stretch it asks for, in whatever font and style each row takes.
  */
class NextPageTextSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private given IORuntime = IORuntime.global
  private given Balance   = Balance.default

  private val font =
    FontLoader.loadCodeSpec(FontConfig(fontSize = LaptopFrameBenchmarks.codeFont.sizePt)).unsafeRunSync()
  private val metrics = TestMeasure.cellMetrics(font)
  private val grid    = ViewportSize(LogicalWidthPx / metrics.charWidth, LogicalHeightPx / metrics.lineHeight)

  private val Lines = 260

  private def framesOver(caches: RenderCaches) = PersistingFrames(font, font, metrics, grid, caches = caches)

  /** A session that has drawn one page and is about to draw the next, whose text nothing has shaped yet. */
  final private class Paging(text: Int => String, prepare: (AppState, BufferId) => AppState = (state, _) => state):

    private val (manager, id) =
      LaptopFrameBenchmarks.stateManagerHolding(
        Vector.tabulate(Lines)(text).mkString("\n"),
        cursorLine = 60,
        grid = grid
      )

    val buffer: BufferId         = id
    val caches: RenderCaches     = manager.renderCaches
    val frames: PersistingFrames = framesOver(caches)
    manager.updateState(prepare(_, buffer)).unsafeRunSync()
    val before: AppState = manager.getCurrentState.unsafeRunSync()
    val _                = frames.render(before, Damage.Everything)
    manager.applyEvent(PageDown).unsafeRunSync()
    val after: AppState = manager.getCurrentState.unsafeRunSync()

    def ahead(state: AppState = after): SceneAhead =
      caches.authoritativeScene.prepareAhead(state).getOrElse(fail("no scene was laid out ahead"))

    def warm(current: () => Boolean = () => true): Unit = NextPageText.warmer(caches)(ahead(), current)

    def shapings: Long = SkiaTextCaches.of(caches.backendCaches).shapedText.shapings

    def lookups: Long = SkiaTextCaches.of(caches.backendCaches).shapedText.lookups

    def draw(): FramePixels = frames.render(after, DamageProducer.forTransition(before, after))

    /** What drawing the new page had to shape. */
    def shapedByFrame(): Long =
      val from = shapings
      val _    = draw()
      shapings - from

  private def fromScratch(state: AppState): FramePixels =
    framesOver(TestMeasure.renderCaches()).render(state, Damage.Everything)

  private def prose(line: Int): String =
    s"Paragraph $line says office, affluent and waffle -> => != ${line * 7919} times over"

  private def inLanguage(language: LanguageId)(state: AppState, id: BufferId): AppState =
    state.persisted.buffers.get(id).fold(state) { buffer =>
      val document = buffer.document.copy(language = Some(language))
      state.copy(persisted =
        state.persisted.copy(
          buffers = state.persisted.buffers.updated(id, buffer.copy(document = document)),
          config = state.persisted.config.withSyntaxHighlighting(true)
        )
      )
    }

  /** A theme that sets keywords bold and comments italic, so tokens cut a row into stretches of different fonts. */
  private def boldKeywords(state: AppState): AppState =
    val theme                    = state.persisted.theme
    def styled(style: TextStyle) = ThemeColor(theme.foreground, theme.background, style)
    val syntax = theme.syntaxColors ++
      Map(SyntaxElement.Keyword -> styled(TextStyle.bold), SyntaxElement.Comment -> styled(TextStyle.italic))
    state.copy(persisted = state.persisted.copy(theme = theme.copy(syntaxColors = syntax)))

  private def inScala(state: AppState, id: BufferId): AppState = boldKeywords(inLanguage(LanguageId.Scala)(state, id))

  private def withTokens(state: AppState, id: BufferId): AppState =
    val tokens = List
      .tabulate(Lines)(line =>
        List(
          SemanticToken(line, 0, 9, "keyword", Set.empty),
          SemanticToken(line, 12, 6, "comment", Set.empty),
          SemanticToken(line, 20, 8, "string", Set.empty)
        )
      )
      .flatten
    SystemEventReducer
      .reduce(
        LspEvent.LspSemanticTokensReceived(s"buffer:${id.value}", SemanticTokenData.from(tokens)),
        inScala(state, id)
      )
      .state

  private val sessions: List[(String, () => Paging)] = List(
    "plain prose" -> (() => Paging(prose)),
    "Markdown with headings and emphasis" -> (() =>
      Paging(
        line => if line % 4 == 0 then s"## Heading $line" else s"Some *slanted* and **heavy** words $line and `code`",
        inLanguage(LanguageId.Markdown)
      )
    ),
    "code with styled tokens"             -> (() => Paging(prose, withTokens)),
    "text needing other fonts and shapes" -> (() => Paging(line => s"$line 漢字かな → ─ e\u0301a\u0308 שלום $line"))
  )

  sessions.foreach { (name, session) =>
    s"A page of $name, shaped ahead" should "leave its frame nothing to shape" in {
      session().shapedByFrame() should be > 0L

      val warmed = session()
      warmed.warm()

      warmed.shapedByFrame() shouldBe 0L
    }

    it should "be drawn as a frame from scratch draws it" in {
      val warmed = session()
      warmed.warm()

      LaptopFrameBenchmarks.differingPixels(warmed.draw(), fromScratch(warmed.after)) shouldBe empty
    }
  }

  "The page behind an open find box" should "have its text shaped too" in {
    val alone = Paging(prose)
    val from  = alone.shapings
    alone.warm()
    val everything = alone.shapings - from

    val searching = Paging(prose)
    val before    = searching.shapings
    val found     = ModalStateReducer.show(Modal.Find(TextField.of("office"), Vector.empty, 0), searching.after).state
    NextPageText.warmer(searching.caches)(searching.ahead(found), () => true)

    everything should be > 0L
    searching.shapings - before shouldBe everything
  }

  "Shaping ahead" should "stop once a newer state has been committed" in {
    val whole = Paging(prose)
    whole.warm()
    val everything = whole.shapings

    val stopped = Paging(prose)
    val before  = stopped.shapings
    val asked   = AtomicInteger(0)
    // Asked before it starts and before each batch of rows: this lets one batch through.
    stopped.warm(() => asked.getAndIncrement() < 2)

    stopped.shapings should be > before
    stopped.shapings should be < everything
  }

  it should "draw only the rows it has not already shaped when asked for the same page again" in {
    val paging = Paging(prose)
    val warmer = NextPageText.warmer(paging.caches)
    val page   = paging.ahead()
    warmer(page, () => true)
    val looked = paging.lookups

    warmer(page, () => true)

    paging.lookups shouldBe looked
  }

  it should "shape a row again once its tokens style it differently" in {
    val paging = Paging(prose, inScala)
    val warmer = NextPageText.warmer(paging.caches)
    warmer(paging.ahead(), () => true)
    val plain = paging.shapings

    warmer(paging.ahead(withTokens(paging.after, paging.buffer)), () => true)

    paging.shapings should be > plain
  }

  it should "finish on the next call a page it was stopped in the middle of" in {
    val paging = Paging(prose)
    val warmer = NextPageText.warmer(paging.caches)
    val asked  = AtomicInteger(0)
    warmer(paging.ahead(), () => asked.getAndIncrement() < 2)

    warmer(paging.ahead(), () => true)

    paging.shapedByFrame() shouldBe 0L
  }

  it should "do nothing for a state already superseded" in {
    val paging = Paging(prose)
    val before = paging.shapings

    paging.warm(() => false)

    paging.shapings shouldBe before
  }

  it should "count no rows, and leave what the shown page is remembered by alone" in {
    val paging = Paging(prose)
    val page   = paging.ahead()

    val counted = paging.frames.counting {
      NextPageText.warmer(paging.caches)(page, () => true)
      val _ = paging.frames.render(paging.before, Damage.Nothing)
      paging.frames.lastFrame.values
    }

    counted.getOrElse(com.serenity.diagnostics.FrameCounter.RowsDrawn, 0L) shouldBe 0L
    LaptopFrameBenchmarks.differingPixels(
      paging.frames.render(paging.before, Damage.Nothing),
      fromScratch(paging.before)
    ) shouldBe empty
  }

  it should "make no Skia caches for an owner that never drew with Skia" in {
    val paging   = Paging(prose)
    val terminal = RenderCaches.create()

    NextPageText.warmer(terminal)(paging.ahead(), () => true)

    SkiaTextCaches.heldBy(terminal.backendCaches) shouldBe false
  }

  it should "leave the pixels of a frame drawn at the same time alone" in {
    given ExecutionContext = ExecutionContext.global
    sessions.foreach { (name, session) =>
      val expected = fromScratch(session().after)
      (1 to 5).foreach { _ =>
        val racing  = session()
        val page    = racing.ahead()
        val drawing = AtomicBoolean(true)
        val warming = Future.traverse(List(1, 2))(_ =>
          Future {
            NextPageText.warmer(racing.caches)(page, () => true)
            Iterator
              .continually(NextPageText.warmer(racing.caches)(page, () => drawing.get))
              .takeWhile(_ => drawing.get)
              .foreach(identity)
          }
        )
        val drawn = racing.draw()
        drawing.set(false)
        Await.result(warming, 60.seconds)
        withClue(name)(LaptopFrameBenchmarks.differingPixels(drawn, expected) shouldBe empty)
      }
    }
  }
