package com.serenity.ui.theme.config

import com.serenity.ui.theme.DefaultThemeName
import pureconfig.*

/** Configuration representation of a theme that can be loaded from config files */
final case class ThemeConfig(
    name: String,
    ui: UiColors,
    syntax: SyntaxColors,
    interactionStates: Option[InteractionStatesConfig] = None
) derives ConfigReader

/** Semantic UI colors for the theme */
final case class UiColors(
    foreground: String,
    background: String,
    cursor: String,
    highlighted: UiTokenConfig,
    menuItem: UiTokenConfig,
    panel: UiTokenConfig,
    error: UiTokenConfig,
    warning: Option[UiTokenConfig] = None,
    border: String,
    panelBorder: Option[String] = None,
    margin: Option[String] = None,
    muted: String,
    placeholder: String,
    info: Option[UiTokenConfig] = None,
    accent: Option[String] = None,
    activePane: Option[String] = None,
    textSelection: Option[UiTokenConfig] = None,
    focus: Option[String] = None,
    added: Option[UiTokenConfig] = None
) derives ConfigReader

final case class UiTokenConfig(
    foreground: String,
    background: String,
    style: StyleConfig = StyleConfig()
) derives ConfigReader

/** Syntax highlighting colors for different code elements */
final case class SyntaxColors(
    keyword: SyntaxElementConfig,
    string: SyntaxElementConfig,
    comment: SyntaxElementConfig,
    number: SyntaxElementConfig,
    operator: SyntaxElementConfig,
    identifier: SyntaxElementConfig,
    typ: Option[SyntaxElementConfig] = None,
    delimiter: Option[SyntaxElementConfig] = None,
    whitespace: Option[SyntaxElementConfig] = None,
    error: Option[SyntaxElementConfig] = None,
    normal: Option[SyntaxElementConfig] = None,
    heading: Option[SyntaxElementConfig] = None,
    headingMarker: Option[SyntaxElementConfig] = None
) derives ConfigReader

/** Configuration for a specific syntax element (color + style) */
final case class SyntaxElementConfig(
    foreground: String,
    background: Option[String] = None,
    style: StyleConfig = StyleConfig()
) derives ConfigReader

/** Text styling configuration (bold, italic, underline) */
final case class StyleConfig(
    bold: Boolean = false,
    italic: Boolean = false,
    underline: Boolean = false
) derives ConfigReader

/** Optional overrides for a theme's derived hover/pressed/disabled row treatments (issues #1093, #1612). Each state is
  * independently optional, falling back to `InteractionStates.derive` field-by-field when absent.
  */
final case class InteractionStatesConfig(
    hover: Option[UiTokenConfig] = None,
    pressed: Option[UiTokenConfig] = None,
    disabled: Option[UiTokenConfig] = None
) derives ConfigReader

object ThemeConfig:

  val defaultDark: ThemeConfig =
    ThemeConfig(
      name = "default-dark",
      ui = UiColors(
        foreground = "#F5F7FA",
        background = "#0B0F14",
        cursor = "#F4D03F",
        highlighted = UiTokenConfig(foreground = "#F5F7FA", background = "#24556D"),
        menuItem = UiTokenConfig(foreground = "#F5F7FA", background = "#182734"),
        panel = UiTokenConfig(foreground = "#F5F7FA", background = "#111821"),
        error = UiTokenConfig(foreground = "#FF6B6B", background = "#2B1215"),
        warning = Some(UiTokenConfig(foreground = "#F0B429", background = "#2B2000")),
        info = Some(UiTokenConfig(foreground = "#5DADE2", background = "#10253A")),
        focus = Some("#4FA9D6"),
        added = Some(UiTokenConfig(foreground = "#7FD1A0", background = "#12291E")),
        border = "#37566A",
        panelBorder = Some("#5C8498"),
        margin = Some("#0B0F14"),
        muted = "#7B8794",
        placeholder = "#9AA5B1"
      ),
      syntax = SyntaxColors(
        keyword = SyntaxElementConfig("#5DADE2", Some("#0B0F14"), StyleConfig(bold = true)),
        string = SyntaxElementConfig("#58D68D", Some("#0B0F14")),
        comment = SyntaxElementConfig("#808B96", Some("#0B0F14"), StyleConfig(italic = true)),
        number = SyntaxElementConfig("#F5B041", Some("#0B0F14")),
        operator = SyntaxElementConfig("#EC7063", Some("#0B0F14")),
        identifier = SyntaxElementConfig("#F5F7FA", Some("#0B0F14")),
        typ = Some(SyntaxElementConfig("#AF7AC5", Some("#0B0F14"), StyleConfig(bold = true))),
        delimiter = Some(SyntaxElementConfig("#D5D8DC", Some("#0B0F14"))),
        whitespace = Some(SyntaxElementConfig("#0B0F14", Some("#0B0F14"))),
        error = Some(SyntaxElementConfig("#FF6B6B", Some("#2B1215"), StyleConfig(bold = true, underline = true))),
        normal = Some(SyntaxElementConfig("#F5F7FA", Some("#0B0F14")))
      )
    )

  val defaultLight: ThemeConfig =
    ThemeConfig(
      name = "default-light",
      ui = UiColors(
        foreground = "#102A43",
        background = "#FDFDFD",
        cursor = "#0066CC",
        highlighted = UiTokenConfig(foreground = "#FDFDFD", background = "#365F78"),
        menuItem = UiTokenConfig(foreground = "#102A43", background = "#E7EDF3"),
        panel = UiTokenConfig(foreground = "#102A43", background = "#EFF3F8"),
        error = UiTokenConfig(foreground = "#B00020", background = "#FDECEC"),
        warning = Some(UiTokenConfig(foreground = "#945802", background = "#FFFAEC")),
        info = Some(UiTokenConfig(foreground = "#0B5FA5", background = "#EAF4FF")),
        focus = Some("#1F7FB8"),
        added = Some(UiTokenConfig(foreground = "#2F6540", background = "#E4F0D8")),
        border = "#B0C4D0",
        panelBorder = Some("#7995A8"),
        margin = Some("#FDFDFD"),
        muted = "#61758A",
        placeholder = "#486581"
      ),
      syntax = SyntaxColors(
        keyword = SyntaxElementConfig("#0033CC", Some("#FDFDFD"), StyleConfig(bold = true)),
        string = SyntaxElementConfig("#00875A", Some("#FDFDFD")),
        comment = SyntaxElementConfig("#66788A", Some("#FDFDFD"), StyleConfig(italic = true)),
        number = SyntaxElementConfig("#CC6600", Some("#FDFDFD")),
        operator = SyntaxElementConfig("#CC0000", Some("#FDFDFD")),
        identifier = SyntaxElementConfig("#102A43", Some("#FDFDFD")),
        typ = Some(SyntaxElementConfig("#7A0099", Some("#FDFDFD"), StyleConfig(bold = true))),
        delimiter = Some(SyntaxElementConfig("#334E68", Some("#FDFDFD"))),
        whitespace = Some(SyntaxElementConfig("#FDFDFD", Some("#FDFDFD"))),
        error = Some(SyntaxElementConfig("#B00020", Some("#FDECEC"), StyleConfig(bold = true, underline = true))),
        normal = Some(SyntaxElementConfig("#102A43", Some("#FDFDFD")))
      )
    )

  /** The default theme, `themes/harbour-dark.conf`: held here so a launch parses no file for it (#2422). */
  val harbourDark: ThemeConfig =
    ThemeConfig(
      name = DefaultThemeName.Current,
      ui = UiColors(
        foreground = "#E6ECF2",
        background = "#0C1218",
        cursor = "#F2C94C",
        highlighted = UiTokenConfig(foreground = "#FFFFFF", background = "#1C394A"),
        menuItem = UiTokenConfig(foreground = "#C9D5E0", background = "#152029"),
        panel = UiTokenConfig(foreground = "#E6ECF2", background = "#101821"),
        error = UiTokenConfig(foreground = "#FF7B7B", background = "#2B1215"),
        warning = Some(UiTokenConfig(foreground = "#F0B429", background = "#2B2000")),
        info = Some(UiTokenConfig(foreground = "#7CC4E0", background = "#10253A")),
        focus = Some("#4FB3CF"),
        added = Some(UiTokenConfig(foreground = "#7DD2A5", background = "#082C24")),
        border = "#2F4759",
        panelBorder = Some("#22313E"),
        activePane = Some("#F2C94C"),
        margin = Some("#0C1218"),
        muted = "#8FA1B3",
        placeholder = "#8FA1B3",
        textSelection = Some(UiTokenConfig(foreground = "#FFFFFF", background = "#2A546D"))
      ),
      syntax = SyntaxColors(
        keyword = SyntaxElementConfig("#7CC4E0", Some("#0C1218"), StyleConfig(bold = true)),
        string = SyntaxElementConfig("#7FD1A0", Some("#0C1218")),
        comment = SyntaxElementConfig("#8FA1B3", Some("#0C1218"), StyleConfig(italic = true)),
        number = SyntaxElementConfig("#F2C94C", Some("#0C1218")),
        operator = SyntaxElementConfig("#B4C6D6", Some("#0C1218")),
        identifier = SyntaxElementConfig("#E6ECF2", Some("#0C1218")),
        typ = Some(SyntaxElementConfig("#C4A3E0", Some("#0C1218"))),
        delimiter = Some(SyntaxElementConfig("#8FA1B3", Some("#0C1218"))),
        whitespace = Some(SyntaxElementConfig("#0C1218", Some("#0C1218"))),
        error = Some(SyntaxElementConfig("#FF7B7B", Some("#2B1215"), StyleConfig(bold = true, underline = true))),
        normal = Some(SyntaxElementConfig("#E6ECF2", Some("#0C1218"))),
        heading = Some(SyntaxElementConfig("#7CC4E0", Some("#0C1218"), StyleConfig(bold = true)))
      )
    )
