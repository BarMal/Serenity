package com.serenity.ui.theme

import scala.util.Failure

import com.serenity.ui.theme.config.{ConfigurableThemeManager, ThemeConfig}

object DefaultThemes:

  /** Bundled theme configs (ThemeConfig.defaultDark/defaultLight) are fixed source, not user input -- an invalid one
    * here is a genuine programming error, so this fails fast at class-init time, the outermost boundary for this
    * module. Failure(...).get raises instead of a literal `throw`.
    */
  private def load(config: ThemeConfig): Theme =
    ConfigurableThemeManager.configToTheme(config) match
      case Right(theme) => theme
      case Left(error)  => Failure[Theme](new IllegalStateException(s"Invalid bundled theme config: $error")).get

  /** Internal default dark theme - always available, no external config files required */
  val defaultDark: Theme = load(ThemeConfig.defaultDark)

  /** Internal default light theme - always available, no external config files required */
  val defaultLight: Theme = load(ThemeConfig.defaultLight)

  /** Get all internal themes */
  val allInternal: Map[String, Theme] = Map(
    "default-dark"  -> defaultDark,
    "default-light" -> defaultLight
  )

  private lazy val bundledDark: Theme  = load(ThemeConfig.defaultDark.copy(name = "dark"))
  private lazy val bundledLight: Theme = load(ThemeConfig.defaultLight.copy(name = "light"))

  private lazy val bundledHarbour: Theme = load(ThemeConfig.harbourDark)

  /** The bundled `themes/harbour-dark.conf`, `themes/dark.conf` and `themes/light.conf` as they parse, which
    * `ThemeResourceSyncSpec` holds to the built-in palettes: loading the default theme parses no file (#2422).
    */
  def bundled(name: String): Option[Theme] = name match
    case DefaultThemeName.Current => Some(bundledHarbour)
    case "dark"                   => Some(bundledDark)
    case "light"                  => Some(bundledLight)
    case _                        => None

  /** Built-in themes that no longer exist; a session that still selects one falls back to [[default]] with a warning.
    */
  val removedInternal: Set[String] = Set("transparent")

  /** Get default theme (fallback) */
  def default: Theme = bundledHarbour
