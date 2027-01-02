package com.serenity.ui.theme

import com.serenity.ui.color.RenderColor

final case class Theme(
    name: String,
    foreground: RenderColor,
    background: RenderColor,
    cursor: RenderColor,
    highlighted: ThemeColor,
    menuItem: ThemeColor,
    panel: ThemeColor,
    error: ThemeColor,
    warning: ThemeColor,
    border: RenderColor,
    panelBorder: RenderColor,
    margin: RenderColor,
    muted: RenderColor,
    placeholder: RenderColor,
    textStyle: TextStyle,
    syntaxColors: Map[SyntaxElement, ThemeColor],
    // Unconditionally present, like every other field above -- a theme file that doesn't declare it gets a value
    // derived from colors the theme already has (`InteractionStates.derive`, applied by
    // `ConfigurableThemeManager.configToTheme`); the optionality lives only in `ThemeConfig`, the same split
    // `warning` already uses.
    interactionStates: InteractionStates,
    // The info level's colours (the notice strip, #2570): a theme that does not name them gets a blue of its own
    // rather than borrowing the accent, which reads as the warning's amber.
    info: ThemeColor = Theme.DefaultInfo,
    ownAccent: Option[RenderColor] = None,
    ownActivePane: Option[RenderColor] = None,
    ownTextSelection: Option[ThemeColor] = None,
    ownFocus: Option[RenderColor] = None,
    ownAdded: Option[ThemeColor] = None
):
  /** Accent for interactive affordances such as primary controls: the caret's colour unless the theme names one. */
  def accent: RenderColor = ownAccent.getOrElse(cursor)

  /** Quiet selected-row treatment; selection remains distinguishable from focus outlines. */
  def selection: ThemeColor = highlighted

  /** Text selected in a document: a row's treatment unless the theme names one, as a tint quiet enough for a row can be
    * too faint to find in a page of text.
    */
  def textSelection: ThemeColor = ownTextSelection.getOrElse(selection)

  /** Focus outline colour: the border's unless the theme names one, as a border quiet enough for a panel can be too
    * faint to mark focus. Focused controls also retain their border/outline treatment.
    */
  def focus: RenderColor = ownFocus.getOrElse(border)

  /** Text that was added, as in a comparison; what was removed is drawn in [[error]]. */
  def added: ThemeColor = ownAdded.getOrElse(Theme.addedFor(background))

  /** Behind the field typing goes to on a panel: between the panel and a picked row, so the two are told apart. */
  def fieldFill: RenderColor = selection.background.mixOver(panel.background, 0.5)

  /** Non-colour focus cue used for selected actions and controls. */
  def focusStyle: TextStyle = TextStyle.bold

  /** Active-pane indication, separate from the general focus outline and row selection. */
  def activePane: RenderColor = ownActivePane.getOrElse(panelBorder)

  /** Raised surface colour pair used by panels, overlays, and chrome. */
  def surface: ThemeColor = panel

  /** Judged by the page, not the name. */
  def tone: ThemeTone =
    if Theme.luminance(background) < Theme.EqualContrastLuminanceThreshold then ThemeTone.Dark else ThemeTone.Light

  /** Scrollbar thumb colours, derived from the theme's own background and foreground. */
  def scrollbar: ScrollbarColors = ScrollbarColors.derive(this)

  /** Status treatments for error and warning feedback. */
  def status: ThemeStatus = ThemeStatus(error, warning)

  /** WCAG relative contrast of normal readable text against the application background. */
  def normalTextContrast: Double = Theme.contrastRatio(foreground, background)

  /** WCAG relative contrast of control labels against their quiet menu surface. */
  def controlLabelContrast: Double = Theme.contrastRatio(menuItem.foreground, menuItem.background)

  /** WCAG relative contrast of text against a raised panel or overlay surface. */
  def surfaceTextContrast: Double = Theme.contrastRatio(surface.foreground, surface.background)

  /** WCAG relative contrast of placeholder text against the application background. */
  def placeholderTextContrast: Double = Theme.contrastRatio(placeholder, background)

  /** WCAG relative contrast of selected text against its selection surface. */
  def selectionTextContrast: Double = Theme.contrastRatio(selection.foreground, selection.background)

  def colorFor(element: SyntaxElement): ThemeColor =
    syntaxColors
      .get(element)
      .orElse(SyntaxElement.fallback(element).map(colorFor))
      .getOrElse(ThemeColor(foreground, background, TextStyle.normal))

  def foregroundColor: RenderColor = foreground
  def backgroundColor: RenderColor = background
  def cursorColor: RenderColor     = cursor

final case class ThemeColor(
    foreground: RenderColor,
    background: RenderColor,
    style: TextStyle = TextStyle.normal
)

/** Semantic status treatments kept distinct from selection, focus, and regular text roles. */
final case class ThemeStatus(error: ThemeColor, warning: ThemeColor)

object Theme:

  val DefaultInfo: ThemeColor = ThemeColor(RenderColor.fromArgb(0xff5dade2), RenderColor.fromArgb(0xff10253a))

  val AddedOnDark: ThemeColor  = ThemeColor(RenderColor.fromArgb(0xff7fd1a0), RenderColor.fromArgb(0xff12291e))
  val AddedOnLight: ThemeColor = ThemeColor(RenderColor.fromArgb(0xff2f6540), RenderColor.fromArgb(0xffe4f0d8))

  /** The added pair for a theme that names none, by how bright its page is. */
  def addedFor(page: RenderColor): ThemeColor =
    if luminance(page) < EqualContrastLuminanceThreshold then AddedOnDark else AddedOnLight

  /** Relative luminance contrast ratio defined by WCAG 2.x.
    *
    * A fully transparent color (alpha 0) is the "use the terminal/desktop's own backdrop" sentinel (#1240): its nominal
    * RGB is never what actually ends up on screen, so computing a WCAG ratio against it would just be a meaningless
    * number compared to an unknown real backdrop. Short-circuit to `Double.PositiveInfinity` -- "trivially satisfies
    * any contrast requirement" -- instead of silently reporting a number that only pretends to mean something.
    */
  def contrastRatio(foreground: RenderColor, background: RenderColor): Double =
    if foreground.alpha == 0 || background.alpha == 0 then Double.PositiveInfinity
    else
      val foregroundLuminance = luminance(foreground)
      val backgroundLuminance = luminance(background)
      (foregroundLuminance.max(backgroundLuminance) + 0.05) / (foregroundLuminance.min(backgroundLuminance) + 0.05)

  /** WCAG 2.x relative luminance in `[0, 1]` -- sRGB gamma-linearized, Rec.709-weighted. This is the one canonical
    * luminance formula for the app (#1054): anywhere that needs to compare colors by perceived brightness -- contrast
    * ratios here, or light/dark chrome decisions elsewhere -- should call this rather than approximate it locally,
    * since differently-shaped approximations can disagree on whether the same color reads as light or dark.
    */
  def luminance(color: RenderColor): Double =
    def linear(channel: Int): Double =
      val normalized = channel / 255.0
      if normalized <= 0.04045 then normalized / 12.92 else math.pow((normalized + 0.055) / 1.055, 2.4)

    (0.2126 * linear(color.red)) + (0.7152 * linear(color.green)) + (0.0722 * linear(color.blue))

  /** The luminance at which a color's WCAG contrast ratio to black equals its contrast ratio to white -- the standard
    * threshold for picking a black-or-white (or dark-mode-or-light-mode) foreground against a background of that
    * luminance. Solves `(L + 0.05) / 0.05 == 1.05 / (L + 0.05)` for `L`.
    */
  val EqualContrastLuminanceThreshold: Double = math.sqrt(1.05 * 0.05) - 0.05

  def dark: Theme = DefaultThemes.defaultDark.copy(name = "dark")

  def light: Theme = DefaultThemes.defaultLight.copy(name = "light")

  def default: Theme = DefaultThemes.default
