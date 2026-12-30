package com.serenity.config

/** A trigger two settings both claimed: [[keptBy]] holds it, and it was taken away from [[droppedFrom]]. */
final case class HotkeyConflict(trigger: String, keptBy: String, droppedFrom: List[String])

object HotkeyConflict:

  /** The config with every shared trigger left to its first holder -- actions before commands, each in key order -- and
    * the conflicts that were settled that way. One clashing pair in a hand-edited file would otherwise cost the user
    * every hotkey they had set.
    */
  def settle(config: HotkeyConfig): (HotkeyConfig, List[HotkeyConflict]) =
    val targets = HotkeyConfig.actionTargets(config.bindings).sortBy(_._1) ++
      config.commandBindings.toList.sortBy(_._1).map((commandId, triggers) => s"command.$commandId" -> triggers)
    val conflicts = targets
      .flatMap((target, triggers) => triggers.distinct.map(_ -> target))
      .groupMap(_._1)(_._2)
      .collect { case (trigger, keeper :: others) if others.nonEmpty => HotkeyConflict(trigger.render, keeper, others) }
      .toList
      .sortBy(_.trigger)
    val lostBy = conflicts
      .flatMap(conflict => conflict.droppedFrom.map(_ -> conflict.trigger))
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toSet)
      .toMap
    def settled(target: String, triggers: List[HotkeyTrigger]): List[HotkeyTrigger] =
      triggers.filterNot(trigger => lostBy.getOrElse(target, Set.empty).contains(trigger.render))
    val resolved = config.copy(
      bindings = config.bindings.map((action, triggers) => action -> settled(action.configKey, triggers)),
      commandBindings =
        config.commandBindings.map((commandId, triggers) => commandId -> settled(s"command.$commandId", triggers))
    )
    (resolved, conflicts)

/** One thing worth telling the user about the config file they loaded.
  *
  * Typed rather than pre-formatted so that whatever surfaces them -- the start page notice today, a corner notice later
  * -- can choose its own wording and decide which are worth interrupting for ([[needsAttention]]).
  */
enum ConfigDiagnostic:
  case InvalidValue(key: String, value: String, reason: String)
  case ConflictingHotkey(conflict: HotkeyConflict)
  case NewerFileVersion(found: ConfigVersion, supported: ConfigVersion)
  case Migrated(from: ConfigVersion, to: ConfigVersion)
  case MigrationWarning(from: ConfigVersion, note: String)
  case DeprecatedKey(key: String, replacement: String)
  case RemovedKey(key: String)
  case UnknownKey(key: String)

  /** Whether the user lost something they asked for, as opposed to housekeeping the log is enough for. */
  def needsAttention: Boolean = this match
    case _: InvalidValue | _: ConflictingHotkey | _: NewerFileVersion | _: MigrationWarning => true
    case _                                                                                  => false

  def message: String = this match
    case InvalidValue(key, value, reason) => s"$key = $value: $reason"
    case ConflictingHotkey(conflict) =>
      s"hotkey ${conflict.trigger} is bound to ${conflict.keptBy} and ${conflict.droppedFrom.mkString(", ")}; " +
        s"${conflict.keptBy} keeps it"
    case NewerFileVersion(found, supported) =>
      s"config.version = ${found.value} is from a newer Serenity (this one understands up to ${supported.value}); " +
        "settings this version does not know are kept but ignored"
    case MigrationWarning(from, note)    => s"upgrading config from version ${from.value}: $note"
    case Migrated(from, to)              => s"config upgraded from version ${from.value} to ${to.value}"
    case DeprecatedKey(key, replacement) => s"$key is deprecated, use $replacement"
    case RemovedKey(key)                 => s"$key is no longer a setting and is ignored"
    case UnknownKey(key)                 => s"$key is not a setting Serenity recognises"

object ConfigNotice:

  private val listed = 3

  /** What the start page says about a load, if anything in it cost the user a setting. */
  def forLoad(path: java.nio.file.Path, report: ConfigMigrationReport): Option[String] =
    val attention = report.diagnostics.filter(_.needsAttention)
    Option.when(attention.nonEmpty) {
      val shown = attention.take(listed).map(_.message).mkString("; ")
      val more  = Option.when(attention.size > listed)(s"; and ${attention.size - listed} more").getOrElse("")
      s"${path.getFileName}: ${attention.size} problem(s), the rest of your settings were kept. $shown$more. " +
        "Your file is untouched; Serenity makes a timestamped backup before it next saves."
    }

  /** What the start page says once the file was upgraded on disk, if the upgrade changed how something behaves. The
    * upgraded file no longer shows what changed, so this is the only place it is said.
    */
  def forUpgrade(
    path: java.nio.file.Path,
    backup: java.nio.file.Path,
    notes: List[MigrationNote]
  ): Option[String] =
    Option.when(notes.nonEmpty)(
      s"${path.getFileName} was upgraded: ${notes.map(_.message.stripSuffix(".")).mkString("; ")}. " +
        s"The file as it was is kept at $backup."
    )

  /** The load to run the session on, and the notice to show for it: defaults when the file could not be parsed. */
  def forOutcome(
    path: java.nio.file.Path,
    outcome: Either[ConfigError, ConfigLoadResult]
  ): (ConfigLoadResult, Option[String]) =
    outcome.fold(
      error => (ConfigLoadResult(AppConfig.default, ConfigMigrationReport.empty), Some(unparseable(path, error))),
      load => (load, forLoad(path, load.report))
    )

  /** What a reload says about a file that cannot be parsed: unlike at startup, the settings in use are kept. */
  def unparseableOnReload(path: java.nio.file.Path, error: ConfigError): String =
    s"${path.getFileName} could not be parsed (${error.cause.map(_.getMessage).getOrElse(error.message)}), so the " +
      "settings already in use were kept. Your file is untouched and settings changes will not be saved until it is " +
      "fixed."

  /** What the start page says when the first-launch layout review could not read the file it was to review. */
  def unreadableForReview(path: java.nio.file.Path, error: ConfigError): String =
    s"Couldn't read ${path.getFileName} to review the layout: ${reason(error)}. " +
      "Your file is untouched, and the review will be tried again at the next launch."

  /** What a layout switch says when it cannot read the file whose settings it must leave alone. */
  def unreadableForLayoutSwitch(path: java.nio.file.Path, error: ConfigError): String =
    s"Couldn't read ${path.getFileName} to switch the layout: ${reason(error)}. " +
      "The layout and your file are unchanged."

  private def reason(error: ConfigError): String = error.cause.map(_.getMessage).getOrElse(error.message)

  private def unparseable(path: java.nio.file.Path, error: ConfigError): String =
    s"${path.getFileName} could not be parsed (${error.cause.map(_.getMessage).getOrElse(error.message)}), so this " +
      "session is using defaults. Your file is untouched and settings changes will not be saved until it is fixed."
