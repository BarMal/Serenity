package com.serenity.testkit

import java.awt.Font
import java.awt.font.TextAttribute
import java.awt.image.BufferedImage
import java.util.concurrent.atomic.AtomicReferenceArray

import scala.jdk.CollectionConverters.*

import cats.effect.IO
import com.serenity.state.models.TypographyRole
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.fonts.{FontLoader, LogicalFontFamilies}
import com.serenity.ui.renderer.FontSpec
import org.typelevel.log4cats.Logger

/** How a test turns an AWT font into the spec the renderer and layout take, and back (#2660, the last AWT font
  * dependency): the specs themselves no longer know AWT, so the reading that `AwtFonts.spec` did lives here.
  *
  * [[spec]] reads a font's family, face name, size, style and the two text attributes a spec carries. A test that asks
  * [[font]] for the spec it read gets the font it read it from, as `toAwt` handed it back; a spec made from data gets a
  * font built from its family, which AWT resolves to `Dialog` for a family it does not list, so that font carries the
  * spec and [[spec]] gives it back.
  */
object AwtFonts:

  /** The spec of `font`. A font does not change and tests ask about the same few font instances over and over, so the
    * last few read are kept by identity: reading a font's attributes builds a map each time.
    */
  def spec(font: Font): FontSpec = font match
    case built: BuiltFromSpec => built.spec
    case _                    => read(font)

  /** The AWT font for `spec`: the one it was read from when it was read from one, else a font built from its data. */
  def font(spec: FontSpec): Font =
    synchronized(Option(readFrom.get(spec)).orElse(Option(built.get(spec))).getOrElse {
      val made = builtFrom(spec)
      built.put(spec, made)
      made
    })

  def ligaturesEnabled(font: Font): Boolean =
    Option(font.getAttributes.get(TextAttribute.LIGATURES)).contains(TextAttribute.LIGATURES_ON)

  /** The role fonts a configuration names, as AWT fonts: what the loader built before it built specs, for the tests
    * that measure or compare against AWT. The bundled code font is read from its file, as AWT reads a font file, and
    * registered with nothing.
    */
  def previewCodeFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledCodeFontSize
    val base =
      if config.codeFontFamily == FontLoader.BundledCodeFontFamily then
        bundledCodeBase.map(_.deriveFont(size)).getOrElse(defaultSystemMonospace(size, resolve))
      else Font(resolve(config.codeFontFamily), Font.PLAIN, size.toInt).deriveFont(size)
    withLigatures(base, config.enableLigatures)

  def previewTextFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledTextFontSize
    withLigatures(roleFont(config.textFontFamily, size, resolve), config.textLigatures)

  def previewUiFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledUiFontSize
    withLigatures(roleFont(config.uiFontFamily, size, resolve), config.uiLigatures)

  /** A prose or UI family the application bundles is read from its file, as the bundled code font is: AWT does not know
    * it, and a font it does not know answers to `Dialog`, so a spec read from it would name a face nothing draws.
    */
  private def roleFont(family: String, size: Float, resolve: String => String): Font =
    if family.equalsIgnoreCase(FontLoader.BundledProseFontFamily) then
      bundledProseBase.map(_.deriveFont(size)).getOrElse(Font(resolve(family), Font.PLAIN, size.toInt).deriveFont(size))
    else Font(resolve(family), Font.PLAIN, size.toInt).deriveFont(size)

  def previewFontForRole(config: FontConfig, role: TypographyRole): Font =
    role match
      case TypographyRole.Code            => previewCodeFont(config)
      case TypographyRole.Prose           => previewTextFont(config)
      case TypographyRole.MarkdownSource  => previewTextFont(config)
      case TypographyRole.MarkdownPreview => previewTextFont(config)
      case TypographyRole.Ui              => previewUiFont(config)
      case TypographyRole.Mixed           => previewTextFont(config)

  def loadCodeFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve)(using
    logger: Logger[IO]
  ): IO[Font] =
    IO.pure(previewCodeFont(config, resolve)).handleErrorWith { error =>
      logger.warn(s"Failed to load the code font, falling back to system fonts: ${error.getMessage}") *>
        IO.pure(defaultSystemMonospace(config.scaledCodeFontSize, resolve))
    }

  def loadTextFont(config: FontConfig): IO[Font] = IO.pure(previewTextFont(config))

  def loadUiFont(config: FontConfig): IO[Font] = IO.pure(previewUiFont(config))

  /** The bundled toolbar icon font at `size`, read from its file. */
  def toolbarIconFont(size: Float): Option[Font] =
    readBundled("/fonts/MaterialIconsRound-Regular.otf").map(_.deriveFont(size.max(1.0f)))

  /** Whether `i`, `m` and `W` advance alike in `font` by AWT's integer metrics. */
  def isMonospacedFont(font: Font): Boolean =
    try
      val graphics = new BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB).createGraphics()
      try
        val metrics = graphics.getFontMetrics(font)
        val widths  = List('i', 'm', 'W').map(metrics.charWidth)
        widths.distinct.sizeIs == 1
      finally graphics.dispose()
    catch case _: Exception => false

  private lazy val bundledCodeBase: Option[Font] =
    readBundled("/fonts/MonaspaceNeonVarVF[wght,wdth,slnt].ttf")
      .orElse(readBundled("/fonts/MonaspaceNeon-Regular.otf"))
      .orElse(readBundled("/fonts/MonaspaceNeon-Bold.otf"))

  private lazy val bundledProseBase: Option[Font] = readBundled("/fonts/NotoSans-Regular.ttf")

  private def readBundled(resource: String): Option[Font] =
    Option(getClass.getResourceAsStream(resource)).flatMap { stream =>
      try Some(Font.createFont(Font.TRUETYPE_FONT, stream))
      catch case _: Exception => None
      finally stream.close()
    }

  private def defaultSystemMonospace(size: Float, resolve: String => String): Font =
    FontLoader.availableMonospaceFamilies
      .find(_ != FontLoader.BundledCodeFontFamily)
      .map(family => Font(family, Font.PLAIN, size.toInt).deriveFont(size))
      .getOrElse(Font(resolve(Font.MONOSPACED), Font.PLAIN, size.toInt).deriveFont(size))

  private def withLigatures(font: Font, enabled: Boolean): Font =
    if enabled then
      font.deriveFont(java.util.Map.of[TextAttribute, Integer](TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON))
    else font

  private val RecentlyRead = new AtomicReferenceArray[(Font, FontSpec)](16)

  // Keyed by the spec's value, so two fonts that read to equal specs share the font read last.
  private val readFrom = new java.util.WeakHashMap[FontSpec, Font]()

  // Fonts made from data, one per spec value, so that asking twice for the same spec gives the same font.
  private val built = new java.util.WeakHashMap[FontSpec, Font]()

  private def read(font: Font): FontSpec =
    val slot = System.identityHashCode(font) & (RecentlyRead.length() - 1)
    Option(RecentlyRead.get(slot)).filter(_._1 eq font).map(_._2).getOrElse {
      val attributes = font.getAttributes
      val spec = FontSpec(
        font.getFamily,
        font.getFontName,
        font.getSize2D,
        font.isBold,
        font.isItalic,
        attributes.get(TextAttribute.LIGATURES) == TextAttribute.LIGATURES_ON,
        attributes.get(TextAttribute.STRIKETHROUGH) == TextAttribute.STRIKETHROUGH_ON
      )
      synchronized(readFrom.put(spec, font))
      RecentlyRead.set(slot, (font, spec))
      spec
    }

  private def builtFrom(spec: FontSpec): Font =
    val style = (if spec.bold then Font.BOLD else Font.PLAIN) | (if spec.italic then Font.ITALIC else Font.PLAIN)
    val base  = new Font(spec.family, style, math.round(spec.sizePt)).deriveFont(spec.sizePt)
    val attributes: Map[TextAttribute, AnyRef] =
      Map.from(
        Option.when(spec.ligatures)(TextAttribute.LIGATURES -> TextAttribute.LIGATURES_ON) ++
          Option.when(spec.strikethrough)(TextAttribute.STRIKETHROUGH -> TextAttribute.STRIKETHROUGH_ON)
      )
    new BuiltFromSpec(if attributes.isEmpty then base else base.deriveFont(attributes.asJava), spec)

  /** AWT answers `Dialog` for a family it does not list, which a bundled family never is to Skia: a font built from a
    * spec names the spec's family and face, as the font it stands for does.
    */
  final private class BuiltFromSpec(font: Font, val spec: FontSpec) extends Font(font):
    override def getFamily(): String   = spec.family
    override def getFontName(): String = spec.faceName
