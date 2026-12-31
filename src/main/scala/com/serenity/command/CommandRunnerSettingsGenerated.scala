package com.serenity.command

import com.serenity.config.{AppConfig, ConfigField, ConfigFileFormat, ConfigRegistry, FieldCodec, SettingKind}

/** Makes the rows [[GeneratedSettings]] lists: the kind of value a setting takes picks the control, and the config
  * file's own explanation is its hint.
  */
private[command] object CommandRunnerSettingsGenerated:

  private val Auto = "Auto"

  /** What an input shows and takes for "not set", whichever word the config file has for it. */
  private val AutoText = "auto"

  private lazy val fields: List[(GeneratedSetting, ConfigField[?])] =
    GeneratedSettings.all.flatMap(setting => ConfigRegistry.find(setting.key).map(setting -> _))

  private lazy val explanations: Map[String, String] =
    fields.flatMap((setting, _) => ConfigFileFormat.docFor(setting.key).map(setting.key -> _)).toMap

  private val RowIdPrefix = "setting-"

  def rowId(key: String): String = s"$RowIdPrefix$key"

  def isRowId(id: String): Boolean = id.startsWith(RowIdPrefix)

  private def text(field: ConfigField[?], config: AppConfig): String =
    FieldCodec.flatten(field.setting(config)._2.config)

  private def intent(key: String, value: String): CommandIntent =
    CommandIntent.Settings(SettingsIntent.Registered(key, value))

  /** The values an option row offers, as the config file spells them, or none for a setting that is typed. */
  private def choices(kind: SettingKind): Option[List[(String, String)]] =
    val absent = kind.absentMarker.map(Auto -> _).toList
    kind.present match
      case SettingKind.Toggle         => Some(absent ++ List("On" -> "true", "Off" -> "false"))
      case SettingKind.Choice(values) => Some(absent ++ values.map(value => valueLabel(value) -> value))
      case _                          => None

  private def valueLabel(value: String): String =
    GeneratedSettings.valueLabels.getOrElse(value, value.split('-').map(_.capitalize).mkString(" "))

  /** The current choice of every generated option row, by row id. */
  def selections(config: AppConfig): Map[String, Int] =
    fields.flatMap { (setting, field) =>
      choices(field.codec.kind).map(options =>
        rowId(setting.key) -> options.indexWhere(_._2 == text(field, config)).max(0)
      )
    }.toMap

  def inputItems(config: AppConfig): List[CommandSurfaceItem.InputItem] =
    fields
      .filter((_, field) => choices(field.codec.kind).isEmpty)
      .map((setting, field) => inputItem(setting, field, config))

  private def inputItem(
    setting: GeneratedSetting,
    field: ConfigField[?],
    config: AppConfig
  ): CommandSurfaceItem.InputItem =
    val kind = field.codec.kind
    CommandSurfaceItem.InputItem(
      id = rowId(setting.key),
      label = setting.label,
      hint = (explanations.get(setting.key).toList ++ accepted(kind)).mkString(". "),
      currentValue = shown(kind, text(field, config)),
      kind = kind.present match
        case SettingKind.Number(_, _, whole) => CommandSurfaceItem.InputKind.Numeric(decimal = !whole)
        case _                               => CommandSurfaceItem.InputKind.FreeText
      ,
      parse = typed => written(kind, typed).filter(takes(field, _)).map(intent(setting.key, _)),
      category = CommandCategory.Settings,
      defaultValue = Some(shown(kind, text(field, AppConfig.default))),
      stepFromAuto = kind.present match
        case SettingKind.Number(Some(min), _, _) => Some(min.toInt)
        case _                                   => None
    )

  private def shown(kind: SettingKind, value: String): String =
    if kind.absentMarker.contains(value) then AutoText else value

  /** What the config file has for what was typed; an empty or `auto` input leaves an optional setting unset. */
  private def written(kind: SettingKind, typed: String): Option[String] =
    val trimmed = typed.trim
    kind.absentMarker match
      case Some(marker) if trimmed.isEmpty || trimmed.equalsIgnoreCase(AutoText) => Some(marker)
      case _ => Option.when(trimmed.nonEmpty)(trimmed)

  /** Refuses a number the setting would only pull back to its nearest bound, which would not be what was typed. */
  private def takes(field: ConfigField[?], value: String): Boolean =
    val within = field.codec.kind.present match
      case SettingKind.Number(min, max, _) =>
        value.toDoubleOption.map(BigDecimal(_)).forall(number => min.forall(_ <= number) && max.forall(number <= _))
      case _ => true
    within && field.codec.parse(value).isDefined

  private def accepted(kind: SettingKind): Option[String] =
    val form = kind.present match
      case SettingKind.Number(Some(min), Some(max), _) => Some(s"$min to $max")
      case SettingKind.Number(Some(min), None, _)      => Some(s"$min or more")
      case SettingKind.Colour(names)                   => Some((names :+ "#RRGGBB").mkString(", "))
      case SettingKind.Text(accepts)                   => accepts
      case SettingKind.TextList                        => Some("separated by commas")
      case _                                           => None
    form.map(described => if kind.absentMarker.isDefined then s"$described, or auto" else described)

  /** The settings tree with the generated rows after each group's own, and the generated groups after their parent's.
    */
  def addedTo(
    groups: List[CommandSurfaceItem.GroupItem],
    optionSelections: Map[String, Int],
    inputItems: List[CommandSurfaceItem.InputItem],
    onFrontend: SettingsFrontendFilter
  ): List[CommandSurfaceItem.GroupItem] =
    val inputs = inputItems.map(item => item.id -> item).toMap

    def rows(settings: List[GeneratedSetting]): List[CommandSurfaceItem] =
      settings.flatMap { setting =>
        optionItem(setting, optionSelections)
          .flatMap(onFrontend.row(setting.frontend, _))
          .orElse(inputs.get(rowId(setting.key)).flatMap(onFrontend.row(setting.frontend, _)))
      }

    def added(group: CommandSurfaceItem.GroupItem): CommandSurfaceItem.GroupItem =
      val own = group.children.map {
        case child: CommandSurfaceItem.GroupItem => added(child)
        case child                               => child
      }
      val generated = GeneratedSettings.groups
        .filter(_.parentId == group.id)
        .map(made =>
          CommandSurfaceItem
            .GroupItem(made.id, made.label, rows(made.settings), CommandCategory.Settings, Some(made.hint))
        )
      group.copy(children = own ++ rows(GeneratedSettings.appended.getOrElse(group.id, Nil)) ++ generated)

    groups.map(added)

  private def optionItem(
    setting: GeneratedSetting,
    optionSelections: Map[String, Int]
  ): Option[CommandSurfaceItem.OptionItem] =
    for
      field   <- ConfigRegistry.find(setting.key)
      options <- choices(field.codec.kind)
      made = options.map((label, value) => CommandOption(label, intent(setting.key, value)))
      id   = rowId(setting.key)
    yield CommandSurfaceItem.OptionItem(
      id = id,
      label = setting.label,
      options = made,
      selectedIndex =
        CommandRunnerSettingsOptionItemHelpers.boundedOptionIndex(optionSelections.getOrElse(id, 0), made),
      category = CommandCategory.Settings,
      hint = explanations.get(setting.key)
    )
