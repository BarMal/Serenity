package com.serenity.ui.theme.config

import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.*

object ConfigurableThemeManager:

  def configToTheme(config: ThemeConfig): Either[String, Theme] =
    for
      foreground        <- ColorParser.parseColor(ThemeFieldSchema.uiForegroundField.select(config.ui))
      background        <- ColorParser.parseColor(ThemeFieldSchema.uiBackgroundField.select(config.ui))
      cursor            <- ColorParser.parseColor(ThemeFieldSchema.uiCursorField.select(config.ui))
      highlighted       <- convertUiToken(ThemeFieldSchema.uiHighlightedField.select(config.ui))
      menuItem          <- convertUiToken(ThemeFieldSchema.uiMenuItemField.select(config.ui))
      panel             <- convertUiToken(ThemeFieldSchema.uiPanelField.select(config.ui))
      error             <- convertUiToken(ThemeFieldSchema.uiErrorField.select(config.ui))
      warning           <- convertUiToken(config.ui.warning.getOrElse(ThemeFieldSchema.warningDefault))
      info              <- convertUiToken(config.ui.info.getOrElse(ThemeFieldSchema.infoDefault))
      border            <- ColorParser.parseColor(ThemeFieldSchema.uiBorderField.select(config.ui))
      panelBorder       <- parseOptionalColor(config.ui.panelBorder, border)
      ownAccent         <- config.ui.accent.traverse(ColorParser.parseColor)
      ownActivePane     <- config.ui.activePane.traverse(ColorParser.parseColor)
      ownTextSelection  <- config.ui.textSelection.traverse(convertUiToken)
      ownFocus          <- config.ui.focus.traverse(ColorParser.parseColor)
      ownAdded          <- config.ui.added.traverse(convertUiToken)
      margin            <- parseOptionalColor(config.ui.margin, background)
      muted             <- ColorParser.parseColor(ThemeFieldSchema.uiMutedField.select(config.ui))
      placeholder       <- ColorParser.parseColor(ThemeFieldSchema.uiPlaceholderField.select(config.ui))
      syntaxColors      <- convertSyntaxColors(config.syntax, background)
      interactionStates <- convertInteractionStates(config.interactionStates, InteractionStates.derive(menuItem))
    yield Theme(
      name = config.name,
      foreground = foreground,
      background = background,
      cursor = cursor,
      highlighted = highlighted,
      menuItem = menuItem,
      panel = panel,
      error = error,
      warning = warning,
      info = info,
      ownAccent = ownAccent,
      ownActivePane = ownActivePane,
      ownTextSelection = ownTextSelection,
      ownFocus = ownFocus,
      ownAdded = ownAdded,
      border = border,
      panelBorder = panelBorder,
      margin = margin,
      muted = muted,
      placeholder = placeholder,
      textStyle = TextStyle.normal,
      syntaxColors = syntaxColors,
      interactionStates = interactionStates
    )

  private def parseOptionalColor(value: Option[String], default: RenderColor): Either[String, RenderColor] =
    value match
      case Some(colorStr) => ColorParser.parseColor(colorStr)
      case None           => Right(default)

  private def convertUiToken(config: UiTokenConfig): Either[String, ThemeColor] =
    for
      foreground <- ColorParser.parseColor(config.foreground)
      background <- ColorParser.parseColor(config.background)
    yield ThemeColor(
      foreground = foreground,
      background = background,
      style = TextStyle(
        isBold = config.style.bold,
        isItalic = config.style.italic,
        isUnderlined = config.style.underline
      )
    )

  private def convertSyntaxColors(
    syntax: SyntaxColors,
    defaultBackground: RenderColor
  ): Either[String, Map[SyntaxElement, ThemeColor]] =
    val mandatory = ThemeFieldSchema.mandatorySyntaxFields.map(field => (field.element, field.select(syntax)))
    val optional =
      ThemeFieldSchema.syntaxFields.map(field => (field.element, field.select(syntax).getOrElse(field.default)))
    val inherited =
      ThemeFieldSchema.inheritingSyntaxFields.flatMap(field => field.select(syntax).map(field.element -> _))
    val conversions = mandatory ++ optional ++ inherited

    val results = conversions.map {
      case (element, config) =>
        convertSyntaxElementConfig(config, defaultBackground).map(element -> _)
    }

    results.foldLeft(Right(Map.empty[SyntaxElement, ThemeColor]): Either[String, Map[SyntaxElement, ThemeColor]]) {
      case (Right(acc), Right((element, color))) => Right(acc + (element -> color))
      case (Left(error), _)                      => Left(error)
      case (_, Left(error))                      => Left(error)
    }

  private def convertInteractionStates(
    configOpt: Option[InteractionStatesConfig],
    default: InteractionStates
  ): Either[String, InteractionStates] =
    val fields = configOpt.getOrElse(InteractionStatesConfig())

    def resolve(overrideConfig: Option[UiTokenConfig], fallback: ThemeColor): Either[String, ThemeColor] =
      overrideConfig match
        case Some(tokenConfig) => convertUiToken(tokenConfig)
        case None              => Right(fallback)

    for
      hover    <- resolve(fields.hover, default.hover)
      pressed  <- resolve(fields.pressed, default.pressed)
      disabled <- resolve(fields.disabled, default.disabled)
    yield InteractionStates(hover, pressed, disabled)

  private def convertSyntaxElementConfig(
    config: SyntaxElementConfig,
    defaultBackground: RenderColor
  ): Either[String, ThemeColor] =
    for
      foreground <- ColorParser.parseColor(config.foreground)
      background <- config.background match
        case None           => Right(defaultBackground)
        case Some(colorStr) => ColorParser.parseColor(colorStr)
    yield ThemeColor(
      foreground = foreground,
      background = background,
      style = TextStyle(
        isBold = config.style.bold,
        isItalic = config.style.italic,
        isUnderlined = config.style.underline
      )
    )

class ConfigurableThemeManager(loader: ThemeConfigLoader):

  /** Load and convert theme from file */
  def loadThemeFromFile(path: Path): IO[Theme] =
    for
      config <- loader.loadThemeFromFile(path)
      theme  <- IO.fromEither(ConfigurableThemeManager.configToTheme(config).left.map(new RuntimeException(_)))
    yield theme

  /** Load and convert theme from resource */
  def loadThemeFromResource(resourcePath: String): IO[Theme] =
    for
      config <- loader.loadThemeFromResource(resourcePath)
      theme  <- IO.fromEither(ConfigurableThemeManager.configToTheme(config).left.map(new RuntimeException(_)))
    yield theme

  /** Load theme by name, checking internal themes first, then user directory, then resources */
  def loadThemeByName(themeName: String): IO[Theme] =
    // Check internal themes first
    com.serenity.ui.theme.DefaultThemes.allInternal.get(themeName) match
      case Some(theme) => IO.pure(theme)
      case None =>
        val userFile     = loader.getUserThemesDirectory.resolve(s"$themeName.conf")
        val resourcePath = s"${loader.getDefaultThemesResourcePath}/$themeName.conf"

        val bundled =
          com.serenity.ui.theme.DefaultThemes.bundled(themeName).fold(loadThemeFromResource(resourcePath))(IO.pure)

        // A theme file of the same name in the user's folder wins over the bundled one; one that cannot be read does not.
        IO.blocking(Files.exists(userFile))
          .flatMap(exists => if exists then loadThemeFromFile(userFile).handleErrorWith(_ => bundled) else bundled)
          .handleErrorWith(error =>
            IO.raiseError(
              new RuntimeException(s"Theme '$themeName' not found in internal, user directory, or resources", error)
            )
          )

  /** Whether the theme [[loadThemeByName]] would load is light or dark, or `None` for one it would not. A bundled theme
    * is told by its name, which `ThemeToneSpec` holds to its page: reading every file as the picker opens would hold up
    * typing by a quarter of a second.
    */
  def toneOf(themeName: String): IO[Option[ThemeTone]] =
    DefaultThemes.allInternal.get(themeName) match
      case Some(theme) => IO.pure(Some(theme.tone))
      case None =>
        val userFile = loader.getUserThemesDirectory.resolve(s"$themeName.conf")
        IO.blocking(Files.exists(userFile))
          .ifM(loadThemeFromFile(userFile).map(theme => Some(theme.tone)).handleError(_ => None), IO.pure(None))
          .flatMap(_.fold(bundledTone(themeName))(tone => IO.pure(Some(tone))))

  private def bundledTone(themeName: String): IO[Option[ThemeTone]] =
    val isLight = themeName == "light" || themeName.endsWith("-light")
    IO.blocking(Option(getClass.getResource(s"/${loader.getDefaultThemesResourcePath}/$themeName.conf")))
      .map(_.as(if isLight then ThemeTone.Light else ThemeTone.Dark))

  /** List all available themes (internal + user + bundled) */
  def listAvailableThemes: IO[List[String]] =
    for
      userThemes <- loader
        .listAvailableThemes(loader.getUserThemesDirectory)
        .map(_.map(_.getFileName.toString.stripSuffix(".conf")))
      bundledThemes <- loader.listBundledThemes
      internalThemes = com.serenity.ui.theme.DefaultThemes.allInternal.keys.toList
    yield (internalThemes ++ userThemes ++ bundledThemes).distinct.sorted
