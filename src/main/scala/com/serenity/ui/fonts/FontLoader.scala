package com.serenity.ui.fonts

import java.awt.image.BufferedImage
import java.awt.{Font, GraphicsEnvironment}

import cats.effect.IO
import com.serenity.state.models.TypographyRole
import com.serenity.ui.renderer.FontSpec
import com.serenity.ui.theme.HeadingScale
import org.typelevel.log4cats.Logger

object FontLoader:

  /** Whether `chars[from, until)` needs more than one glyph per character to be laid out: the JDK's own answer, kept
    * here so layout names no AWT font until a Skia-side rule replaces it.
    */
  def textRequiresLayout(chars: Array[Char], from: Int, until: Int): Boolean =
    Font.textRequiresLayout(chars, from, until)

  val BundledCodeFontFamily = "Monaspace Neon (Bundled)"
  val ToolbarIconFontFamily = "Material Icons Round"

  enum TextScaleMode(val configKey: String):
    case Auto   extends TextScaleMode("auto")
    case Manual extends TextScaleMode("manual")
    case Off    extends TextScaleMode("off")

  final case class FontConfig(
      codeFontFamily: String = BundledCodeFontFamily,
      textFontFamily: String = Font.SANS_SERIF,
      uiFontFamily: String = Font.SANS_SERIF,
      fontSize: Float = 12.0f,
      textFontSize: Float = 12.0f,
      uiFontSize: Float = 12.0f,
      textScaleMode: TextScaleMode = TextScaleMode.Auto,
      textScaleMultiplier: Double = 1.0,
      enableLigatures: Boolean = true,
      textLigatures: Boolean = true,
      uiLigatures: Boolean = false,
      fallbackFamilies: List[String] = Nil,
      previousSizes: Option[FontSizes] = None
  ):
    def sizes: FontSizes = FontSizes(prose = textFontSize, code = fontSize, ui = uiFontSize)

    def withSizes(sizes: FontSizes): FontConfig =
      copy(textFontSize = sizes.prose, fontSize = sizes.code, uiFontSize = sizes.ui)

    /** The fonts that draw what the code, prose or UI font has no glyph for: these families in order, the bundled emoji
      * face, then the system's own resolver.
      */
    def fallback: FontFallback = FontFallback(fallbackFamilies.toVector, emojiFontFamily)

    def codeFontSize: Float =
      fontSize

    def codeLigatures: Boolean =
      enableLigatures

    /** The prose size with only a manual text scale applied: what headings damp against, never the detected device
      * scale.
      */
    def logicalTextFontSize: Float =
      textScaleMode match
        case TextScaleMode.Manual =>
          HeadingScale.logicalBodyPt(textFontSize, FontConfig.clampTextScale(textScaleMultiplier).toFloat)
        case _ => textFontSize

    def scaledCodeFontSize: Float =
      scaledPointSize(fontSize)

    def scaledTextFontSize: Float =
      scaledPointSize(textFontSize)

    def scaledUiFontSize: Float =
      scaledPointSize(uiFontSize)

    /** The factor UI chrome (panel border thickness -- see `AppConfig.scaledUiOutlineThicknessPx`) is drawn at, so it
      * grows and shrinks with the same UI font size (and device scale) `scaledUiFontSize` does, rather than always
      * painting at its configured pixel value regardless of font size (issue #1542).
      */
    def uiChromeScale: Double =
      if uiFontSize > 0.0f then scaledUiFontSize.toDouble / FontConfig.BaselineUiFontSizePx else 1.0

    def resolveAutoTextScale(detectedDeviceScale: Double): FontConfig =
      textScaleMode match
        case TextScaleMode.Auto =>
          copy(textScaleMultiplier = FontConfig.clampTextScale(detectedDeviceScale.max(1.0)))
        case TextScaleMode.Manual =>
          copy(textScaleMultiplier = FontConfig.clampTextScale(textScaleMultiplier))
        case TextScaleMode.Off =>
          copy(textScaleMultiplier = 1.0)

    private def scaledPointSize(size: Float): Float =
      (size.toDouble * FontConfig.clampTextScale(textScaleMultiplier)).toFloat

  object FontConfig:
    val MinTextScale: Double = 0.5
    val MaxTextScale: Double = 4.0

    /** The UI font size `uiChromeScale` treats as 1x -- the default `uiFontSize`. */
    val BaselineUiFontSizePx: Float = 12.0f

    def clampTextScale(scale: Double): Double =
      scale.max(MinTextScale).min(MaxTextScale)

  lazy val availableMonospaceFamilies: List[String] =
    (BundledCodeFontFamily :: availableSystemFontFamilies.filter(f =>
      isMonospacedFamily(f) && canRenderBasicText(f)
    )).distinct

  lazy val availableTextFamilies: List[String] =
    (Font.SANS_SERIF :: availableSystemFontFamilies).filterNot(isMonospacedFamily).filter(canRenderBasicText).distinct

  lazy val availableUiFamilies: List[String] =
    availableTextFamilies

  /** The font families consulted when building the settings tree's font-family groups. `system` enumerates real fonts
    * installed on the running machine via
    * [[availableMonospaceFamilies]]/[[availableTextFamilies]]/[[availableUiFamilies]] -- tests that don't want their
    * assertions to depend on what happens to be installed on the machine running them (e.g. a CI runner shipping an
    * exotic font whose name collides with the search term under test) should build a [[FontFamilyCatalog]] of their own
    * instead and pass it to `CommandRunnerSettingsGroups.build` / `CommandRunner`.
    */
  final case class FontFamilyCatalog(monospace: List[String], text: List[String], ui: List[String])

  object FontFamilyCatalog:
    def system: FontFamilyCatalog =
      FontFamilyCatalog(availableMonospaceFamilies, availableTextFamilies, availableUiFamilies)

  /** Lists configured font roles whose requested families cannot be resolved by this runtime. */
  def missingFamilies(config: FontConfig): List[String] =
    List(
      ("code", config.codeFontFamily, availableMonospaceFamilies),
      ("text", config.textFontFamily, availableTextFamilies),
      ("UI", config.uiFontFamily, availableUiFamilies)
    ).collect {
      case (role, family, available) if !available.exists(_.equalsIgnoreCase(family)) =>
        s"$role font '$family'"
    }

  def isMonospacedFamily(family: String): Boolean =
    if family == BundledCodeFontFamily then true
    else isMonospaced(Font(family, Font.PLAIN, 12))

  def loadCodeFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve)(using
    logger: Logger[IO]
  ): IO[Font] =
    val size = config.scaledCodeFontSize
    val baseFontIO =
      if config.codeFontFamily == BundledCodeFontFamily then
        loadBundledMonospace(size, resolve).handleErrorWith { error =>
          logger.warn(s"Failed to load bundled code font, falling back to system fonts: ${error.getMessage}") *>
            IO.pure(defaultSystemMonospace(size, resolve))
        }
      else IO.pure(Font(resolve(config.codeFontFamily), Font.PLAIN, size.toInt).deriveFont(size))

    baseFontIO.map(applyFontFeatures(_, config.enableLigatures))

  def loadTextFont(config: FontConfig): IO[Font] =
    IO.pure(previewTextFont(config))

  def loadUiFont(config: FontConfig): IO[Font] =
    IO.pure(previewUiFont(config))

  /** The role fonts name one physical face for each of AWT's logical families (`resolve`), the face layout measures
    * with and a surface draws with; a bundled or user-named family passes through.
    */
  def previewCodeFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledCodeFontSize
    val base =
      if config.codeFontFamily == BundledCodeFontFamily then
        bundledMonospace(size).getOrElse(defaultSystemMonospace(size, resolve))
      else Font(resolve(config.codeFontFamily), Font.PLAIN, size.toInt).deriveFont(size)
    applyFontFeatures(base, config.enableLigatures)

  def previewTextFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledTextFontSize
    applyFontFeatures(
      Font(resolve(config.textFontFamily), Font.PLAIN, size.toInt).deriveFont(size),
      config.textLigatures
    )

  def previewUiFont(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): Font =
    val size = config.scaledUiFontSize
    applyFontFeatures(
      Font(resolve(config.uiFontFamily), Font.PLAIN, size.toInt).deriveFont(size),
      config.uiLigatures
    )

  def previewFontForRole(config: FontConfig, role: TypographyRole): Font =
    role match
      case TypographyRole.Code            => previewCodeFont(config)
      case TypographyRole.Prose           => previewTextFont(config)
      case TypographyRole.MarkdownSource  => previewTextFont(config)
      case TypographyRole.MarkdownPreview => previewTextFont(config)
      case TypographyRole.Ui              => previewUiFont(config)
      case TypographyRole.Mixed           => previewTextFont(config)

  /** Loads the bundled toolbar icon font at the requested point size. */
  def toolbarIconFont(size: Float): Option[Font] =
    toolbarIconFontBase.map(_.deriveFont(size.max(1.0f)))

  /** Provides the registered toolbar icon font family when its bundled asset is available. */
  def toolbarIconFontFamily: Option[String] =
    toolbarIconFontBase.map(_.getFamily)

  def isMonospacedFont(font: Font): Boolean =
    isMonospaced(font)

  /** A plain font of one of the JDK's generic families at `size`. */
  def logicalFont(family: String, size: Float): Font =
    new Font(family, Font.PLAIN, size.toInt).deriveFont(size)

  /** [[logicalFont]] read as a spec. */
  def logicalSpec(family: String, size: Float): FontSpec =
    listedRoleSpec(family, size, ligatures = false)

  def previewSpecForRole(config: FontConfig, role: TypographyRole): FontSpec =
    role match
      case TypographyRole.Code            => previewCodeSpec(config)
      case TypographyRole.Prose           => previewTextSpec(config)
      case TypographyRole.MarkdownSource  => previewTextSpec(config)
      case TypographyRole.MarkdownPreview => previewTextSpec(config)
      case TypographyRole.Ui              => previewUiSpec(config)
      case TypographyRole.Mixed           => previewTextSpec(config)

  /** [[previewCodeFont]] as a spec, built from the configuration's data. A family AWT does not list is `Dialog`, as the
    * AWT font it stood for was; the bundled code font keeps the family of the file it ships in.
    */
  def previewCodeSpec(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): FontSpec =
    val size = config.scaledCodeFontSize
    if config.codeFontFamily == BundledCodeFontFamily then
      bundledCodeFamily.fold(listedRoleSpec(defaultSystemMonospaceFamily(resolve), size, config.enableLigatures))(
        family => roleSpec(family, size, config.enableLigatures)
      )
    else listedRoleSpec(resolve(config.codeFontFamily), size, config.enableLigatures)

  /** [[previewTextFont]] as a spec. */
  def previewTextSpec(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): FontSpec =
    listedRoleSpec(resolve(config.textFontFamily), config.scaledTextFontSize, config.textLigatures)

  /** [[previewUiFont]] as a spec. */
  def previewUiSpec(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): FontSpec =
    listedRoleSpec(resolve(config.uiFontFamily), config.scaledUiFontSize, config.uiLigatures)

  def loadCodeSpec(config: FontConfig, resolve: String => String = LogicalFontFamilies.system.resolve): IO[FontSpec] =
    IO.pure(previewCodeSpec(config, resolve))

  def loadTextSpec(config: FontConfig): IO[FontSpec] = IO.pure(previewTextSpec(config))

  def loadUiSpec(config: FontConfig): IO[FontSpec] = IO.pure(previewUiSpec(config))

  /** A plain spec in `family` as given: `faceName` is the family, as for every spec made from data. */
  private def roleSpec(family: String, size: Float, ligatures: Boolean): FontSpec =
    FontSpec(family, family, size, bold = false, italic = false, ligatures, strikethrough = false)()

  private def listedRoleSpec(family: String, size: Float, ligatures: Boolean): FontSpec =
    roleSpec(FontDerivation.listedFamily(family), size, ligatures)

  private lazy val bundledCodeFamily: Option[String] = bundledFontBase.map(_.getFamily)

  private def defaultSystemMonospaceFamily(resolve: String => String): String =
    availableMonospaceFamilies.find(_ != BundledCodeFontFamily).getOrElse(resolve(Font.MONOSPACED))

  def ligaturesEnabled(font: Font): Boolean =
    Option(font.getAttributes.get(java.awt.font.TextAttribute.LIGATURES))
      .contains(java.awt.font.TextAttribute.LIGATURES_ON)

  /** Compatibility shim while the runtime moves to separate code/text fonts. */
  def loadMonaspaceNeon(config: FontConfig)(using logger: Logger[IO]): IO[List[Font]] =
    loadCodeFont(config).map(List(_))

  private lazy val availableSystemFontFamilies: List[String] =
    usableFamilyNames(GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames)

  /** The platform's family names, sorted. A platform may report a null name; sorting one throws, and a lazy val that
    * throws is evaluated again at the next use, so the failure would repeat rather than settle.
    */
  private[serenity] def usableFamilyNames(reported: Array[String]): List[String] =
    reported.toList.flatMap(Option(_)).sorted

  private def loadBundledMonospace(size: Float, resolve: String => String): IO[Font] =
    IO.pure(bundledMonospace(size).getOrElse(defaultSystemMonospace(size, resolve)))

  private def bundledMonospace(size: Float): Option[Font] =
    bundledFontBase.map(_.deriveFont(size))

  private lazy val bundledFontBase: Option[Font] =
    loadBundledFontBase("/fonts/MonaspaceNeonVarVF[wght,wdth,slnt].ttf")
      .orElse(loadBundledFontBase("/fonts/MonaspaceNeon-Regular.otf"))
      .orElse(loadBundledFontBase("/fonts/MonaspaceNeon-Bold.otf"))

  private lazy val toolbarIconFontBase: Option[Font] =
    loadBundledFontBase("/fonts/MaterialIconsRound-Regular.otf").filter(registerBundled)

  /** The family of the bundled monochrome emoji face, registered with a Regular and a Bold file so that a bold request
    * finds a face of its own: AWT cannot select a variable font's weight axis, and its synthetic bold would widen the
    * advance.
    */
  lazy val emojiFontFamily: Option[String] =
    val faces = List("/fonts/NotoEmoji-Regular.ttf", "/fonts/NotoEmoji-Bold.ttf").flatMap(loadBundledFontBase)
    faces match
      case regular :: _ :: Nil if faces.forall(registerBundled) => Some(regular.getFamily)
      case _                                                    => None

  private def registerBundled(font: Font): Boolean =
    try
      val environment = GraphicsEnvironment.getLocalGraphicsEnvironment
      environment.registerFont(font) || environment.getAvailableFontFamilyNames.contains(font.getFamily)
    catch case _: Exception => false

  private def loadBundledFontBase(resourcePath: String): Option[Font] =
    Option(getClass.getResourceAsStream(resourcePath)).flatMap { stream =>
      try Some(Font.createFont(Font.TRUETYPE_FONT, stream))
      catch case _: Exception => None
      finally stream.close()
    }

  private def defaultSystemMonospace(size: Float, resolve: String => String): Font =
    availableMonospaceFamilies
      .find(_ != BundledCodeFontFamily)
      .map(family => Font(family, Font.PLAIN, size.toInt).deriveFont(size))
      .getOrElse(Font(resolve(Font.MONOSPACED), Font.PLAIN, size.toInt).deriveFont(size))

  private def canRenderBasicText(family: String): Boolean =
    try
      val font = Font(family, Font.PLAIN, 12)
      font.canDisplayUpTo("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789") == -1
      && hasUsableMetrics(font.deriveFont(12.0f))
    catch case _: Exception => false

  private def hasUsableMetrics(font: Font): Boolean =
    val graphics = new BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB).createGraphics()
    try
      val metrics = graphics.getFontMetrics(font)
      metrics.charWidth('M') > 0 && metrics.getHeight > 0 && metrics.getAscent > 0
    finally graphics.dispose()

  private def isMonospaced(font: Font): Boolean =
    try
      val probeImage = new BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB)
      val graphics   = probeImage.createGraphics()
      try
        val metrics = graphics.getFontMetrics(font)
        val iWidth  = metrics.charWidth('i')
        val mWidth  = metrics.charWidth('m')
        val wWidth  = metrics.charWidth('W')
        iWidth == mWidth && mWidth == wWidth
      finally graphics.dispose()
    catch case _: Exception => false

  private def applyFontFeatures(font: Font, enableLigatures: Boolean): Font =
    if enableLigatures then font.deriveFont(createLigatureAttributes())
    else font

  private def createLigatureAttributes(): java.util.Map[java.awt.font.TextAttribute, Any] =
    val attributes = new java.util.HashMap[java.awt.font.TextAttribute, Any]()
    attributes.put(java.awt.font.TextAttribute.LIGATURES, java.awt.font.TextAttribute.LIGATURES_ON)
    attributes
