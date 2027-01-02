package com.serenity.config

enum RenderFpsTarget(val configKey: String, val framesPerSecond: Int):
  case Fps30    extends RenderFpsTarget("30", 30)
  case Fps60    extends RenderFpsTarget("60", 60)
  case Fps90    extends RenderFpsTarget("90", 90)
  case Fps120   extends RenderFpsTarget("120", 120)
  case Uncapped extends RenderFpsTarget("uncapped", 300)

object RenderFpsTarget:

  def fromConfigKey(value: String): Option[RenderFpsTarget] =
    value.trim.toLowerCase match
      case "30" | "30fps" | "fps30"       => Some(Fps30)
      case "60" | "60fps" | "fps60"       => Some(Fps60)
      case "90" | "90fps" | "fps90"       => Some(Fps90)
      case "120" | "120fps" | "fps120"    => Some(Fps120)
      case "uncapped" | "max" | "maximum" => Some(Uncapped)
      case _                              => None

/** How much of the damage a reducer reports the renderer honours. `Rows` coarsens cell-level damage to whole rows,
  * matching today's paint path. `Cells` honours column ranges where it is safe -- monospaced buffers only, see
  * `Damage`'s doc comment -- and falls back to row granularity for proportional or ligature-shaped text.
  */
enum RenderDamageGranularity(val configKey: String):
  case Rows  extends RenderDamageGranularity("rows")
  case Cells extends RenderDamageGranularity("cells")

object RenderDamageGranularity:

  def fromConfigKey(value: String): Option[RenderDamageGranularity] =
    value.trim.toLowerCase match
      case "rows" | "row"   => Some(Rows)
      case "cells" | "cell" => Some(Cells)
      case _                => None

/** Which renderer paints the window. `Auto` lets startup pick Skia's GPU layer where the native library loads;
  * `SkiaRaster` paints Skia on the CPU into an image the Swing canvas presents, on any display and toolkit.
  */
enum RenderBackendSetting(val configKey: String):
  case Auto       extends RenderBackendSetting("auto")
  case Skia       extends RenderBackendSetting("skia")
  case SkiaRaster extends RenderBackendSetting("skia-raster")

object RenderBackendSetting:

  def fromConfigKey(value: String): Option[RenderBackendSetting] =
    value.trim.toLowerCase match
      case "auto"                                   => Some(Auto)
      case "skia" | "skiko"                         => Some(Skia)
      case "skia-raster" | "skia_raster" | "raster" => Some(SkiaRaster)
      case _                                        => None

/** What a Wayland session does when the window would otherwise be painted by Skia. `SkiaRaster` keeps the native
  * Wayland toolkit and paints Skia on the CPU into an image the Swing canvas presents; `XWayland` swaps to the X11
  * toolkit so that Skia's GLX layer can run.
  */
enum WaylandRender(val configKey: String):
  case SkiaRaster extends WaylandRender("skia-raster")
  case XWayland   extends WaylandRender("xwayland")

object WaylandRender:

  def fromConfigKey(value: String): Option[WaylandRender] =
    value.trim.toLowerCase match
      case "skia-raster" | "skia_raster" | "raster" => Some(SkiaRaster)
      case "xwayland" | "x11"                       => Some(XWayland)
      case _                                        => None

/** What Skia's GPU layer is handed for each frame. `Image` paints the frame on a CPU surface that keeps its pixels
  * between frames, so a typing frame repaints only what changed, and the layer draws the result; `Picture` records the
  * frame's ops and has the layer replay them on the event thread.
  */
enum SkiaFrames(val configKey: String):
  case Image   extends SkiaFrames("image")
  case Picture extends SkiaFrames("picture")

object SkiaFrames:

  def fromConfigKey(value: String): Option[SkiaFrames] =
    value.trim.toLowerCase match
      case "image"   => Some(Image)
      case "picture" => Some(Picture)
      case _         => None

enum CursorMode(val configKey: String):
  case Blink  extends CursorMode("blink")
  case Steady extends CursorMode("steady")

object CursorMode:

  /** `breathe`/`breathing` name a mode that no longer exists; configs and sessions still carrying it load as blink. */
  def fromConfigKey(value: String): Option[CursorMode] =
    value.trim.toLowerCase match
      case "blink" | "breathe" | "breathing" => Some(CursorMode.Blink)
      case "steady" | "solid"                => Some(CursorMode.Steady)
      case _                                 => None

/** Selects how a buffer's `DocumentComment`s become visible (#1222).
  *
  * `Floating`: comments stay hidden until a highlighted range is clicked, opening the existing above-cursor lens
  * read-only first (a further click on its body enters edit) -- fully implemented.
  *
  * `Margin`: every comment for the visible buffer would render persistently in a side margin, with click-to-navigate
  * vs. click-in-body-to-edit routing. Reserved for a follow-up (see #1222) -- the margin layout/rendering does not
  * exist yet, so selecting it currently only turns off the `Floating` click-to-open behaviour without replacing it.
  *
  * `Off`: comments are hidden outright -- no floating lens (same as `Margin` today) and, per #1551, the pin-to-side
  * `PinCommentsPanel`/`SetPanelPin(Comments, _)` commands stop short of pinning a live panel too, so the panel-pin
  * command and this setting can no longer disagree about whether comments are visible.
  */
enum CommentDisplayMode:
  case Floating
  case Margin
  case Off

  def configKey: String =
    this match
      case Floating => "floating"
      case Margin   => "margin"
      case Off      => "off"

object CommentDisplayMode:

  def fromConfigKey(value: String): Option[CommentDisplayMode] =
    value.trim.toLowerCase match
      case "floating"                  => Some(CommentDisplayMode.Floating)
      case "margin"                    => Some(CommentDisplayMode.Margin)
      case "off" | "none" | "disabled" => Some(CommentDisplayMode.Off)
      case _                           => None

enum WindowChromeMode(val configKey: String):
  case Auto         extends WindowChromeMode("auto")
  case Native       extends WindowChromeMode("native")
  case NativeThemed extends WindowChromeMode("native-themed")
  case Custom       extends WindowChromeMode("custom")

object WindowChromeMode:

  def fromConfigKey(value: String): Option[WindowChromeMode] =
    value.trim.toLowerCase match
      case "auto" | "default"                                  => Some(WindowChromeMode.Auto)
      case "custom" | "themed" | "serenity"                    => Some(WindowChromeMode.Custom)
      case "native-themed" | "native_themed" | "system-themed" => Some(WindowChromeMode.NativeThemed)
      case "native" | "os" | "system"                          => Some(WindowChromeMode.Native)
      case _                                                   => None

/** Whether the desktop window shows a menu bar. Every command a menu holds stays reachable from the command runner, so
  * `Hidden` loses none of them.
  */
enum MenuBarMode(val configKey: String):
  case Hidden  extends MenuBarMode("hidden")
  case Alt     extends MenuBarMode("alt")
  case Visible extends MenuBarMode("visible")

object MenuBarMode:

  def fromConfigKey(value: String): Option[MenuBarMode] =
    MenuBarMode.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** When the letters that open the menu bar's menus are underlined: only once Alt is in play (held, or the bar shown by
  * it or a menu open), or whenever the bar shows.
  */
enum MenuLetterUnderline(val configKey: String):
  case OnAlt  extends MenuLetterUnderline("on-alt")
  case Always extends MenuLetterUnderline("always")

object MenuLetterUnderline:

  def fromConfigKey(value: String): Option[MenuLetterUnderline] =
    MenuLetterUnderline.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** What the editor's context menu lists: what is most wanted with the rest in submenus, or everything at once. */
enum ContextMenuContents(val configKey: String):
  case Short extends ContextMenuContents("short")
  case Full  extends ContextMenuContents("full")

object ContextMenuContents:

  def fromConfigKey(value: String): Option[ContextMenuContents] =
    ContextMenuContents.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** Which chrome the window starts from. A layout is a base the config file is read over: `Minimal` begins with line
  * numbers, pane headers, the status bar, the tab strip and the scrollbar all off, `Conventional` with all of them on,
  * and a key the user writes still wins over either.
  */
enum UiLayout(val configKey: String):
  case Minimal      extends UiLayout("minimal")
  case Conventional extends UiLayout("conventional")

  def toggled: UiLayout = this match
    case Minimal      => Conventional
    case Conventional => Minimal

  def label: String = configKey.capitalize

object UiLayout:

  def fromConfigKey(value: String): Option[UiLayout] =
    UiLayout.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** Whether the tab strip is shown: `Auto` once two or more buffers are open, `Off` never. */
enum TabStripMode(val configKey: String):
  case Auto extends TabStripMode("auto")
  case Off  extends TabStripMode("off")

object TabStripMode:

  def fromConfigKey(value: String): Option[TabStripMode] =
    TabStripMode.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** How docked panels, the status bar and the tab strip meet the window: `Floating` insets them from the window edges
  * and from each other by the UI element gap, so every corner rounds; `Flush` keeps today's layout and rounds only the
  * corners that face the workspace (#2389).
  */
enum DockedCornerStyle(val configKey: String):
  case Floating extends DockedCornerStyle("floating")
  case Flush    extends DockedCornerStyle("flush")

object DockedCornerStyle:

  def fromConfigKey(value: String): Option[DockedCornerStyle] =
    DockedCornerStyle.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** Whether the top corners of an editor pane's header band are rounded or square (#2389). */
/** How an editor pane's header stands out: `Quiet` has no fill of its own and marks the active pane with bold text and
  * a line; `Filled` paints the active pane's header in the selection colour and the others' in the panel's.
  */
enum PaneHeaderStyle(val configKey: String):
  case Quiet  extends PaneHeaderStyle("quiet")
  case Filled extends PaneHeaderStyle("filled")

object PaneHeaderStyle:

  def fromConfigKey(value: String): Option[PaneHeaderStyle] =
    PaneHeaderStyle.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

enum PaneHeaderCorners(val configKey: String):
  case Rounded extends PaneHeaderCorners("rounded")
  case Square  extends PaneHeaderCorners("square")

object PaneHeaderCorners:

  def fromConfigKey(value: String): Option[PaneHeaderCorners] =
    PaneHeaderCorners.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** Whether palette and settings rows put their description beneath the title or beside it; auto follows density. */
enum ListRows(val configKey: String):
  case Auto    extends ListRows("auto")
  case TwoLine extends ListRows("two-line")
  case OneLine extends ListRows("one-line")

object ListRows:

  def fromConfigKey(value: String): Option[ListRows] =
    ListRows.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** Whether the palette lists its results under its query, or is its query row alone, completing what Enter runs. */
enum PaletteStyle(val configKey: String):
  case List extends PaletteStyle("list")
  case Bar  extends PaletteStyle("bar")

object PaletteStyle:

  def fromConfigKey(value: String): Option[PaletteStyle] =
    PaletteStyle.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

enum FileDialogMode(val configKey: String):
  case Auto   extends FileDialogMode("auto")
  case Native extends FileDialogMode("native")
  case Swing  extends FileDialogMode("swing")

object FileDialogMode:

  def fromConfigKey(value: String): Option[FileDialogMode] =
    value.trim.toLowerCase match
      case "auto"   => Some(FileDialogMode.Auto)
      case "native" => Some(FileDialogMode.Native)
      case "swing"  => Some(FileDialogMode.Swing)
      case _        => None

enum MarkdownViewMode(val configKey: String):
  case Source       extends MarkdownViewMode("source")
  case SplitPreview extends MarkdownViewMode("split-preview")
  case LivePreview  extends MarkdownViewMode("live-preview")
  case Read         extends MarkdownViewMode("read")

object MarkdownViewMode:

  /** The retired inline lens spellings (`inline-lens`, `lens`, session `InlineLens`) decode as [[LivePreview]], its
    * nearest successor: rendered text with the active block's raw source editable in place.
    */
  def fromConfigKey(value: String): Option[MarkdownViewMode] =
    value.trim.toLowerCase match
      case "source"                                                => Some(MarkdownViewMode.Source)
      case "split-preview" | "split_preview" | "split" | "preview" => Some(MarkdownViewMode.SplitPreview)
      case "live-preview" | "live_preview" | "live"                => Some(MarkdownViewMode.LivePreview)
      case "inline-lens" | "inline_lens" | "lens" | "inlinelens"   => Some(MarkdownViewMode.LivePreview)
      case "read" | "reading"                                      => Some(MarkdownViewMode.Read)
      case _                                                       => None

enum ToolbarDisplayMode:
  case IconOnly
  case TextOnly
  case IconAndText

  def configKey: String =
    this match
      case IconOnly    => "icon-only"
      case TextOnly    => "text-only"
      case IconAndText => "icon-and-text"

object ToolbarDisplayMode:

  def fromConfigKey(value: String): Option[ToolbarDisplayMode] =
    value.trim.toLowerCase match
      case "icon" | "icon-only" | "icons-only" =>
        Some(IconOnly)
      case "text" | "text-only" =>
        Some(TextOnly)
      case "icon-and-text" | "icons-and-text" | "both" =>
        Some(IconAndText)
      case _ =>
        None

/** Default document mode for newly-created empty buffers. */
enum DefaultDocumentMode(val configKey: String):
  case PlainText extends DefaultDocumentMode("plain-text")
  case Markdown  extends DefaultDocumentMode("markdown")
  case RichText  extends DefaultDocumentMode("rich-text")

object DefaultDocumentMode:

  def fromConfigKey(value: String): Option[DefaultDocumentMode] =
    value.trim.toLowerCase match
      case "plain-text" | "plaintext" | "plain" | "text" => Some(DefaultDocumentMode.PlainText)
      case "markdown" | "md"                             => Some(DefaultDocumentMode.Markdown)
      case "rich-text" | "richtext" | "rich" | "rtf"     => Some(DefaultDocumentMode.RichText)
      case _                                             => None

/** Whether the workspace is primarily code or prose. Gates code-only tooling (LSP connections, project
  * build/run/test/debug) and filters which settings are shown by default.
  */
enum AppMode(val configKey: String):
  case Code  extends AppMode("code")
  case Prose extends AppMode("prose")

object AppMode:

  def fromConfigKey(value: String): Option[AppMode] =
    value.trim.toLowerCase match
      case "code"              => Some(AppMode.Code)
      case "prose" | "writing" => Some(AppMode.Prose)
      case _                   => None

/** A window corner a corner-anchored overlay stack can be addressed to (issue #1307). */
enum CornerPosition(val configKey: String):
  case TopLeft     extends CornerPosition("top-left")
  case TopRight    extends CornerPosition("top-right")
  case BottomLeft  extends CornerPosition("bottom-left")
  case BottomRight extends CornerPosition("bottom-right")

object CornerPosition:

  def fromConfigKey(value: String): Option[CornerPosition] =
    value.trim.toLowerCase match
      case "top-left"     => Some(CornerPosition.TopLeft)
      case "top-right"    => Some(CornerPosition.TopRight)
      case "bottom-left"  => Some(CornerPosition.BottomLeft)
      case "bottom-right" => Some(CornerPosition.BottomRight)
      case _              => None

/** The weight a docked panel's title is drawn in. */
enum PanelTitleStyle(val configKey: String):
  case Bold  extends PanelTitleStyle("bold")
  case Plain extends PanelTitleStyle("plain")

object PanelTitleStyle:

  def fromConfigKey(value: String): Option[PanelTitleStyle] =
    PanelTitleStyle.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))

/** How the start page is laid out: in groups under headings, with a row's folder or key at the column's right edge,
  * beside its name, or with the whole row centred; or as the single centred list it was.
  */
enum StartPageStyle(val configKey: String):
  case Justified extends StartPageStyle("justified")
  case Left      extends StartPageStyle("left")
  case Centred   extends StartPageStyle("centred")
  case Plain     extends StartPageStyle("list")

object StartPageStyle:

  val Default: StartPageStyle = Justified

  def fromConfigKey(value: String): Option[StartPageStyle] =
    StartPageStyle.values.find(_.configKey == value.trim.toLowerCase(java.util.Locale.ROOT))
