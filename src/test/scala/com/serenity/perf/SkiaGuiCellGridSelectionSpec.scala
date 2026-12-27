package com.serenity.perf

import java.awt.{Font, GraphicsEnvironment}
import java.nio.file.Paths
import java.util.concurrent.atomic.AtomicReference

import cats.data.NonEmptyList
import cats.effect.unsafe.implicits.global
import com.serenity.config.{AppConfig, AppMode}
import com.serenity.state.models.*
import com.serenity.testkit.{ArgbPixels, AwtFonts, ReleasesStateManagers, TestMeasure}
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.renderer.{FrameOutput, RendererFramePlanner, ScreenIdentity}
import com.serenity.ui.terminal.AwtColours.toAwt
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1866: a selection repaints the text it covers in the selection colours, and that text is drawn in the fonts its row
  * measured it in. The fallback is a test subset font whose 中 is a solid box, so a glyph drawn in the primary font's
  * `.notdef` instead shows far less ink than the same glyph unselected.
  */
class SkiaGuiCellGridSelectionSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val logicalW = 600
  private val logicalH = 200
  private val theme    = Theme.dark

  private val subset =
    Font.createFont(
      Font.TRUETYPE_FONT,
      Paths.get(getClass.getResource("/fonts/SerenityFallbackTest.ttf").toURI).toFile
    )

  private val _ = GraphicsEnvironment.getLocalGraphicsEnvironment.registerFont(subset)

  private val codeFont =
    Font
      .createFont(Font.TRUETYPE_FONT, Paths.get(getClass.getResource("/fonts/CourierPrime-Regular.ttf").toURI).toFile)
      .deriveFont(10.0f)

  private val uiFont      = Font(Font.SANS_SERIF, Font.PLAIN, 12)
  private val cellMetrics = TestMeasure.cellMetrics(codeFont)
  private val uiMetrics   = TestMeasure.cellMetrics(uiFont)
  private val viewport    = ViewportSize(logicalW / cellMetrics.charWidth, logicalH / cellMetrics.lineHeight)

  private def frame(selection: Option[(Int, Int)]): ArgbPixels =
    val config =
      AppConfig.conventional
        .withAppMode(AppMode.Code)
        .withFontConfig(FontConfig(fallbackFamilies = List(subset.getFamily)))
    val (manager, id) = LaptopFrameBenchmarks.stateManagerHolding("ab中cd", config, grid = viewport)
    val base          = manager.getCurrentState.unsafeRunSync()
    val cursor =
      selection.fold(Cursor(CursorPosition(0, 0))) { (from, until) =>
        Cursor(CursorPosition(0, until), selectionAnchor = Some(CursorPosition(0, from)))
      }
    val state =
      base.copy(persisted =
        base.persisted.copy(
          theme = theme,
          buffers = base.persisted.buffers.updatedWith(id)(
            _.map(buffer => buffer.copy(editing = EditingState(NonEmptyList.one(cursor))))
          )
        )
      )
    val skia    = SkiaFallbackFrame(cellMetrics, codeFont, logicalW, logicalH, 1.0)
    val caches  = skia.caches
    val screen  = ScreenIdentity(this)
    val surface = skia.surface(screen)
    val _ = RendererFramePlanner.renderFrame(
      state,
      cursorVisible = false,
      surface,
      viewport,
      caches.authoritativeScene.forState(state, viewport, AwtFonts.spec(codeFont), AwtFonts.spec(codeFont)),
      AwtFonts.spec(codeFont),
      AwtFonts.spec(codeFont),
      AwtFonts.spec(uiFont),
      cellMetrics,
      uiMetrics,
      None,
      Some(FrameOutput(screen, new AtomicReference(None))),
      Damage.Everything,
      caches = caches
    )
    skia.pixels

  private def pixels(image: ArgbPixels): IndexedSeq[(Int, Int, Int)] =
    for
      y <- 0 until image.heightPx
      x <- 0 until image.widthPx
    yield (x, y, image.rgbAt(x, y))

  private def rgb(color: com.serenity.ui.color.RenderColor): Int = color.toAwt.getRGB & 0xffffff

  "A cell grid in this font" should "be laid out on whole cells, wide characters two" in {
    val cell = cellMetrics.charWidth
    val rows = com.serenity.ui.layout.TextLayoutSnapshot.boundedVisualLinesForText(
      "ab中cd",
      0,
      10_000,
      AwtFonts.spec(codeFont),
      richText = com.serenity.ui.layout.RichTextContext.plain,
      wrapCache = TestMeasure.wrapCache()
    )
    rows.head.row.caretXs.toVector.map(_ / cell.toFloat) shouldBe Vector(0.0f, 1.0f, 2.0f, 4.0f, 5.0f, 6.0f)
  }

  "A wide fallback glyph under a selection on the cell grid" should "keep the ink it has unselected" in {
    val selected   = frame(Some(2 -> 3))
    val unselected = frame(None)
    val changed =
      pixels(selected).zip(pixels(unselected)).collect { case ((x, y, now), (_, _, before)) if now != before => (x, y) }
    changed should not be empty
    val (left, right) = (changed.map(_._1).min, changed.map(_._1).max)
    val (top, bottom) = (changed.map(_._2).min, changed.map(_._2).max)
    def inked(image: ArgbPixels, colour: Int): Int =
      pixels(image).count((x, y, now) => x >= left && x <= right && y >= top && y <= bottom && now == colour)
    val selectedInk   = inked(selected, rgb(theme.highlighted.foreground))
    val unselectedInk = inked(unselected, rgb(theme.foreground))
    info(s"selected=$selectedInk unselected=$unselectedInk box=($left,$top)-($right,$bottom)")
    unselectedInk should be > 20
    selectedInk should be > (unselectedInk * 0.8).toInt
  }
