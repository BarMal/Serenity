package com.serenity

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What #2660 item 2, step D3, removes from main: the AWT text stack that Skia's measurer and caches replaced. Each
  * test is one change of that step and names what must no longer be there. The last also holds the tests to it (#2660
  * step 3).
  */
final class AwtTextStackGoneSpec extends AnyFlatSpec with Matchers:

  private val Main  = Paths.get("src", "main", "scala")
  private val Tests = Paths.get("src", "test", "scala")

  private def mainFiles: List[Path] =
    Using.resource(Files.walk(Main))(stream =>
      stream.iterator().asScala.filter(path => path.toString.endsWith(".scala")).toList.sorted
    )

  private def filesMentioning(pattern: String): List[String] =
    val regex = pattern.r
    mainFiles
      .filter(path => regex.findFirstIn(Files.readString(path)).isDefined)
      .map(path => SourcePaths.relative(Main, path))

  "Main" should "hold no AWT shaping stack: no shaped-text cache, shaped stretch, glyph-advance table or font probes" in {
    filesMentioning("""\b(ShapedTextCache|ShapedStretch|GlyphAdvance|FontProbes)\b""") shouldBe Nil
  }

  it should "hold no label-sprite cache, which rasterised text through AWT and which nothing asked" in {
    filesMentioning("""\bLabelSprites\b""") shouldBe Nil
  }

  it should "ask AWT for no cell metrics: an owner with no measurer is on the cell grid" in {
    filesMentioning("""CellMetrics\.fromFont|def fromFont\(font: java\.awt\.Font\)|awtChAdvancePx""") shouldBe Nil
  }

  it should "read no AWT line metrics: the rules drawn with text come from the font's Skia metrics" in {
    filesMentioning("""getLineMetrics|AwtFontReconciliation""") shouldBe Nil
  }

  it should "hold no first-use settling of AWT fonts: nothing measures an AWT font" in {
    filesMentioning("""\bFontFirstUse\b""") shouldBe Nil
  }

  it should "name no FontRenderContext: nothing measures text through AWT's context" in {
    filesMentioning("""\bFontRenderContext\b|defaultFontRenderContext|fontRenderContext""") shouldBe Nil
  }

  it should "hold no Java2D code nothing calls: a Graphics2D font helper, a Path2D rounded outline, an AffineTransform label anchor" in {
    filesMentioning("""\bRoundedPath\b|\bdrawingIn\b|transform: AffineTransform""") shouldBe Nil
  }

  it should "ask AWT whether a font has a glyph nowhere: coverage is read from Skia typefaces, so layout and paint agree" in {
    filesMentioning("""\bAwtGlyphCoverage\b|\.canDisplay\(""") shouldBe Nil
  }

  it should "keep java.awt.Font out of layout: layout is handed a FontSpec, never an AWT font" in {
    filesMentioning("""import java\.awt\.Font\b|import java\.awt\.\{[^}]*\bFont\b|java\.awt\.Font\b""")
      .filter(_.startsWith("com/serenity/ui/layout/")) shouldBe Nil
  }

  it should "hold no image seam nothing draws through: no BufferedImage-backed RenderImage, drawImage, Skia image cache or half-block renderer" in {
    filesMentioning(
      """\bRenderImage\b|\bSkiaImageCache\b|\bHalfBlockImageRenderer\b|def drawImage\(image"""
    ) shouldBe Nil
  }

  it should "fill no shape with Java2D: Skia draws carets; only the chrome buttons set hints" in {
    filesMentioning("""\bPath2D\b""") shouldBe Nil
    filesMentioning("""\bRenderingHints\b""") shouldBe List("com/serenity/ui/terminal/ChromeControls.scala")
  }

  it should "keep java.awt.Font out of the files that only held or defaulted a font: they name families and specs" in {
    val files = Set(
      "app/RuntimeDisplayState.scala",
      "session/SessionCodecs.scala",
      "ui/benchmark/RenderBenchmarkRunner.scala",
      "ui/fonts/LogicalFontFamilies.scala",
      "ui/presets/BuiltInUiPresets.scala",
      "ui/renderer/RendererEntryPoints.scala",
      "ui/skia/FallbackAgreement.scala",
      "ui/skia/SkiaShapedText.scala",
      "ui/theme/MarkdownInlineStyling.scala",
      "ui/tui/TuiRuntime.scala"
    ).map(file => s"com/serenity/$file")
    filesMentioning("""import java\.awt\.Font\b|import java\.awt\.\{[^}]*\bFont\b|java\.awt\.Font\b""")
      .filter(files.contains) shouldBe Nil
  }

  it should "list installed families only through the catalogue the frontend publishes" in {
    val allowed =
      Set("com/serenity/ui/fonts/LogicalFontFamilies.scala", "com/serenity/ui/fonts/FontFamilyCatalog.scala")
    filesMentioning("""\b(latinFamilies|listedByFontconfig)\b""").filterNot(allowed.contains) shouldBe Nil
  }

  it should "confine java.awt.Font, named or through a wildcard import, to the Swing chrome" in {
    val namedImport    = """import java\.awt\.Font\b|import java\.awt\.\{[^}]*\bFont\b|java\.awt\.Font\b""".r
    val wildcardImport = """import java\.awt\.(\*|\{[^}]*\*[^}]*\})""".r
    val namesFont      = """\bFont\b""".r
    def holdsAwtFont(source: String): Boolean =
      namedImport.findFirstIn(source).isDefined ||
        (wildcardImport.findFirstIn(source).isDefined && namesFont.findFirstIn(source).isDefined)
    mainFiles
      .filter(path => holdsAwtFont(Files.readString(path)))
      .map(path => SourcePaths.relative(Main, path)) shouldBe List(
      // The Swing window chrome's title label: it goes with the Swing host when SDL3 replaces it (#2660 item 4).
      "com/serenity/ui/terminal/ChromeControls.scala",
      "com/serenity/ui/terminal/SwingWindowChromeSupport.scala"
    )
  }

  "The tests" should "name no AWT font, text attribute or font render context outside the Swing host" in {
    val awtText = """import java\.awt\.Font\b|import java\.awt\.\{[^}]*\bFont\b|java\.awt\.Font\b|java\.awt\.font\b""".r
    val wildcardImport = """import java\.awt\.(\*|\{[^}]*\*[^}]*\})""".r
    val namesFont      = """\bFont\b""".r
    def holdsAwtText(source: String): Boolean =
      awtText.findFirstIn(source).isDefined ||
        (wildcardImport.findFirstIn(source).isDefined && namesFont.findFirstIn(source).isDefined)
    val testFiles =
      Using.resource(Files.walk(Tests))(_.iterator().asScala.filter(_.toString.endsWith(".scala")).toList.sorted)
    testFiles
      .filterNot(_.getFileName.toString == "AwtTextStackGoneSpec.scala")
      .filter(path => holdsAwtText(Files.readString(path)))
      .map(path => SourcePaths.relative(Tests, path)) shouldBe List(
      // Each is the Swing host's own: its input method events and the Graphics2D its chrome draws through. They go with
      // the Swing host once SDL3 is the default host.
      "com/serenity/SwingInputHandlerImeDiagnosticsSpec.scala",
      "com/serenity/SwingInputHandlerImeQueueSpec.scala",
      "com/serenity/ui/terminal/AwtImeDiagnosticsSpec.scala",
      "com/serenity/ui/terminal/ImeEventTranslationSpec.scala",
      "com/serenity/ui/terminal/SkiaChromeTitleSpec.scala",
      "com/serenity/ui/terminal/TextCallRecordingGraphics.scala"
    )
  }
