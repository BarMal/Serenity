package com.serenity.config

import java.nio.file.{Files, Path}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import cats.effect.IO
import com.typesafe.config.Config

/** The render settings that decide the toolkit and the renderer before any window exists. */
final case class RenderStartupSettings(
    backend: RenderBackendSetting,
    wayland: WaylandRender,
    skiaVsync: Boolean = false,
    skiaFrames: SkiaFrames = SkiaFrames.Image
)

/** Reads the render startup settings alone, because they are needed before the full config is loaded: they can decide
  * the toolkit, which is fixed before AWT starts. It logs nothing, so it can run ahead of log routing.
  */
object RenderBackendPeek:

  private val SettingKeys =
    Set("ui.render.backend", "ui.render.wayland", "ui.render.skia_vsync", "ui.render.skia_frames")

  val Defaults: RenderStartupSettings = RenderStartupSettings(RenderBackendSetting.Auto, WaylandRender.SkiaRaster)

  def read(path: Path = ConfigLocation.default): IO[RenderStartupSettings] =
    IO.blocking {
      if Files.exists(path) then
        try settingsIn(path)
        catch case NonFatal(_) => Defaults
      else Defaults
    }

  private def settingsIn(path: Path): RenderStartupSettings = settingsFrom(ConfigManager.parseHoconFile(path))

  private[config] def settingsFrom(file: Config): RenderStartupSettings =
    settingsOf(
      file
        .entrySet()
        .asScala
        .foldLeft(AppConfig.default) { (config, entry) =>
          renderField(entry.getKey.stripPrefix("\"").stripSuffix("\""))
            .flatMap(_.readValue(config, entry.getValue))
            .getOrElse(config)
        }
    )

  /** The render settings of a file in the flat format the app writes, read without the config library, or `None` to
    * leave the file to [[settingsFrom]] over a parse.
    *
    * It answers only where the answer is the parse's by construction: the file is one [[LegacyConfigLines]] accepts,
    * which is what makes the parser read it entry by entry too; it holds no substitution; each render value is a bare
    * word or a quoted one with nothing to unescape, whose text is what the parse would hand the field; and no setting
    * is written under two spellings, whose order the parse does not keep. The last of a key written twice wins, as in
    * the parse.
    */
  private[config] def scan(content: String): Option[RenderStartupSettings] =
    LegacyConfigLines.entries(content).filterNot(_ => content.contains("${")).flatMap { entries =>
      val render = entries.flatMap(entry => renderField(entry.key).map(_ -> entry))
      val plain  = render.forall((_, entry) => PlainValue.matches(entry.value) && !Keywords(entry.value))
      val oneSpelling =
        render.groupBy((field, _) => field.key).values.forall(_.map((_, entry) => entry.key).distinct.size == 1)
      Option.when(plain && oneSpelling)(
        settingsOf(render.reverse.distinctBy((_, entry) => entry.key).foldLeft(AppConfig.default) {
          case (config, (field, entry)) =>
            field.read(config, entry.value.stripPrefix("\"").stripSuffix("\"")).getOrElse(config)
        })
      )
    }

  // A bare word the config library reads as a word, or a quoted one with no escapes; `null` and `include` mean more.
  private val PlainValue = """[A-Za-z][A-Za-z0-9_-]*|"[A-Za-z0-9_-]*"""".r
  private val Keywords   = Set("null", "include")

  private def renderField(key: String): Option[ConfigField[?]] =
    ConfigRegistry.find(key.toLowerCase(Locale.ROOT)).filter(field => SettingKeys.contains(field.key))

  private def settingsOf(applied: AppConfig): RenderStartupSettings =
    RenderStartupSettings(
      applied.surfaceConfig.renderBackend,
      applied.surfaceConfig.renderWayland,
      applied.surfaceConfig.renderSkiaVsync,
      applied.surfaceConfig.renderSkiaFrames
    )
