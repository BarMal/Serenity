package com.serenity.config

/** How a setting that takes one of a few names says which names, for the messages about a value that is not one. */
object SettingChoices:

  val RenderBackendKeys: List[String]           = RenderBackendSetting.values.toList.map(_.configKey)
  val WaylandRenderKeys: List[String]           = WaylandRender.values.toList.map(_.configKey)
  val ExplorerOpenModeKeys: List[String]        = ExplorerOpenMode.values.toList.map(_.configKey)
  val OffscreenCursorSurfacesKeys: List[String] = OffscreenCursorSurfaces.values.toList.map(_.configKey)
  val NoticePlacementKeys: List[String]         = NoticePlacement.values.toList.map(_.configKey)
  val NoticeTintKeys: List[String]              = NoticeTint.values.toList.map(_.configKey)
  val MotionKeys: List[String]                  = MotionSetting.values.toList.map(_.configKey)

  /** "a, b or c". */
  def phrase(choices: List[String]): String =
    choices.reverse match
      case Nil           => ""
      case single :: Nil => single
      case last :: rest  => s"${rest.reverse.mkString(", ")} or $last"

  /** What the loader says about a rejected value of `key`, which is then replaced by `default`. */
  def rejection(key: String, default: String): String =
    val why = key match
      case "ui.render.backend"                                => s"expected ${phrase(RenderBackendKeys)}"
      case "ui.render.wayland"                                => s"expected ${phrase(WaylandRenderKeys)}"
      case "explorer.open_mode"                               => s"expected ${phrase(ExplorerOpenModeKeys)}"
      case "editor.cursor.offscreen_surfaces"                 => s"expected ${phrase(OffscreenCursorSurfacesKeys)}"
      case "notices.placement"                                => s"expected ${phrase(NoticePlacementKeys)}"
      case "notices.tint"                                     => s"expected ${phrase(NoticeTintKeys)}"
      case "ui.transitions.level"                             => s"expected ${phrase(MotionKeys)}"
      case "editor.text_area.left" | "editor.text_area.right" => s"expected ${Gutter.Accepted}"
      case "editor.text_area.top" | "editor.text_area.bottom" =>
        s"expected ${Gutter.AcceptedAboveAndBelow}"
      case _ => "not a value this setting accepts"
    s"$why, using its default ($default)"
