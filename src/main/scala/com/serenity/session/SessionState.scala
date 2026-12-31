package com.serenity.session

import java.nio.file.Path

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.{CommandId, CommandRegistry, CommandUsageHistory}
import com.serenity.config.*
import com.serenity.io.FileManager
import com.serenity.state.models.*
import com.serenity.ui.theme.{DefaultThemeName, Theme}

/** The persisted session file's own schema version -- distinct from [[com.serenity.config.ConfigVersion]], which
  * versions the separate config file format.
  */
opaque type SchemaVersion = Int

object SchemaVersion:
  def apply(value: Int): SchemaVersion = value

  extension (version: SchemaVersion)
    def value: Int                        = version
    def <=(other: SchemaVersion): Boolean = version <= other

/** Represents the persistent session state that survives application restarts. This is a subset of AppState containing
  * only the information needed to restore the user's workspace.
  */
final case class SessionState(
    buffers: List[SessionBuffer],
    layout: SessionLayout,
    focus: Option[SessionFocus],
    bufferOrder: List[Int], // Use Int IDs instead of BufferId for serialization
    config: AppConfig,
    themeName: String, // Store theme name instead of full theme object
    recentFiles: List[String] = Nil,
    // Keyed by `AppMode.configKey` rather than the enum itself: circe's semi-automatic derivation needs an explicit
    // KeyEncoder/KeyDecoder for a non-string map key, and this reuses the string form the config file already has.
    recentFilesByMode: Map[String, List[String]] = Map.empty,
    recentFolders: List[String] = Nil,
    commandUsage: Map[String, Int] = Map.empty,
    // Keyed by `ChromeElement.configKey`. Added without a schema bump: an older build ignores it, losing only the lock.
    lockedChrome: List[String] = Nil,
    // Today's tally of words written (#3225). Added without a schema bump: an older build ignores it, losing only the
    // day's count.
    writingDays: Map[String, SessionDayTally] = Map.empty,
    schemaVersion: SchemaVersion = SessionState.CurrentSchemaVersion
):

  /** Whether this names the old default theme and was saved while it was the default. */
  def movesToDefaultTheme: Boolean =
    schemaVersion.value < SessionState.DefaultThemeSchema.value && themeName == DefaultThemeName.Previous

  /** The theme to restore this in. */
  def restoredThemeName: String = if movesToDefaultTheme then DefaultThemeName.Current else themeName

/** A [[DayTally]] as the session file holds it, its date in ISO form. */
final case class SessionDayTally(date: String, startWords: Int, lastSeen: Int, added: Int, lastSeenAtMillis: Long):

  def restored: Option[DayTally] =
    Either
      .catchOnly[java.time.format.DateTimeParseException](java.time.LocalDate.parse(date))
      .toOption
      .map(DayTally(_, startWords, lastSeen, added, lastSeenAtMillis))

object SessionDayTally:

  def of(tally: DayTally): SessionDayTally =
    SessionDayTally(tally.date.toString, tally.startWords, tally.lastSeen, tally.added, tally.lastSeenAtMillis)

/** A [[SessionState]] whose buffers' unsaved text is left out, keyed by buffer id, for the content store to take. */
final private[session] case class SessionSnapshot(state: SessionState, unsavedText: Map[Int, UnsavedText])

object SessionState:

  /** Schema version 2 adds workspace trees, docked panel snapshots, and maximised-node identity. A version-1 session's
    * `editorPanes` array order (or, if present, its legacy `paneOrder` key -- see `SessionJsonCodecs`) seeds a simple
    * left-to-right split tree at restore time. Invalid version-2 trees fall back to that same seed while preserving
    * buffers and supported panel content.
    *
    * Schema version 3 adds hidden buffers and the chapter and keyword notes that point at them. Both decode with
    * defaults, so an older session still restores; the bump is so an older build refuses a newer session rather than
    * silently dropping its notes.
    *
    * Schema version 4 moves a buffer's unsaved text out of the session file into a content file it names by
    * `contentRef` (#1912); an older build would restore those buffers empty, so it refuses the session instead.
    *
    * Schema version 5 gives comments an id, an author, times, replies and a resolved flag (#1903). Every one decodes
    * with a default, and a comment without an id is given one on restore; the bump is so an older build refuses the
    * session rather than silently dropping its threads the next time it saves.
    *
    * Schema version 6 adds the recent folders (`recentFolders`, beside `recentFiles`). A session without them restores
    * with none; the bump is so an older build refuses a newer session rather than dropping its folders when it saves.
    *
    * Schema version 7 marks a session saved since the prose and UI default became the bundled Noto Sans (#2788): an
    * older one spells the old default, `SansSerif`, out and is restored with it moved to the new one, while a newer
    * one's `SansSerif` is a choice.
    *
    * Schema version 8 marks a session saved since the minimal layout keeps a margin beside the text: an older one's
    * zero margins are the old default and are restored as the new one, while a newer one's are a choice.
    *
    * Schema version 9 marks a session saved since the default theme became Harbour: every session names its theme,
    * chosen or not, so an older one naming the old default is restored in the new one, while a newer one's is a choice.
    */
  val CurrentSchemaVersion: SchemaVersion = SchemaVersion(9)

  /** The first schema version whose `SansSerif` prose or UI family is a choice rather than the old default. */
  val BundledProseFontSchema: SchemaVersion = SchemaVersion(7)

  /** The first schema version whose zero text margin is a choice rather than the old default. */
  val TextMarginSchema: SchemaVersion = SchemaVersion(8)

  /** The first schema version whose `dark` theme is a choice rather than the old default. */
  val DefaultThemeSchema: SchemaVersion = SchemaVersion(9)

  def fromAppState(appState: AppState, persistUnsaved: Boolean = true): SessionState =
    assemble(appState, orderedBuffers(appState).map(SessionBuffer.fromBuffer(_, persistUnsaved)))

  private[session] def snapshot(appState: AppState, persistUnsaved: Boolean): SessionSnapshot =
    val snapshots = orderedBuffers(appState).map(SessionBuffer.snapshot(_, persistUnsaved))
    SessionSnapshot(
      assemble(appState, snapshots.map(_._1)),
      snapshots.flatMap((buffer, unsaved) => unsaved.map(buffer.id -> _)).toMap
    )

  private def assemble(appState: AppState, buffers: List[SessionBuffer]): SessionState =
    SessionState(
      buffers = buffers,
      layout = SessionLayout.fromAppState(appState),
      focus = SessionFocus.fromFocus(appState.persisted.focus),
      bufferOrder = appState.persisted.bufferOrder.map(_.value),
      config = appState.committedConfig,
      themeName = appState.committedTheme.name,
      recentFiles = appState.persisted.recentFiles.map(_.toString),
      recentFilesByMode =
        appState.persisted.recentFilesByMode.map { case (mode, paths) => mode.configKey -> paths.map(_.toString) },
      recentFolders = appState.persisted.recentFolders.map(_.toString),
      // `commandUsage` is keyed by `CommandId` in `Persisted` (issue #1693); the session file itself stays plain
      // `String`-keyed JSON, the same convention `recentFilesByMode` above uses for `AppMode`.
      commandUsage = appState.persisted.commandUsage.map { case (id, generation) => id.value -> generation },
      lockedChrome = appState.runtime.summons.locked.toList.sortBy(_.ordinal).map(_.configKey),
      writingDays = appState.persisted.writingDays.view.mapValues(SessionDayTally.of).toMap
    )

  private def orderedBuffers(appState: AppState): List[Buffer] =
    val orderedIds = appState.persisted.bufferOrder.filter(appState.persisted.buffers.contains)
    val missingIds = appState.persisted.buffers.keys.toList
      .filterNot(orderedIds.toSet)
      .sortBy(_.value)

    (orderedIds ++ missingIds).flatMap(appState.persisted.buffers.get)

  def toAppState(sessionState: SessionState, theme: Theme)(using balance: com.serenity.rope.Balance): AppState =
    val bufferMap = sessionState.buffers.map { sessionBuffer =>
      val buffer = SessionBuffer.toBuffer(sessionBuffer)
      BufferId(sessionBuffer.id) -> buffer
    }.toMap

    toAppStateWithBuffers(sessionState, theme, bufferMap)

  /** Convert SessionState back to AppState for restoration, reading file-backed buffers from disk when older or
    * size-conscious session files do not contain persisted text.
    */
  def toAppStateIO(sessionState: SessionState, theme: Theme, files: FileManager)(using
    balance: com.serenity.rope.Balance
  ): IO[AppState] =
    for buffers <- sessionState.buffers.traverse { sessionBuffer =>
          SessionBuffer.toBufferIO(sessionBuffer, files).map(buffer => BufferId(sessionBuffer.id) -> buffer)
        }
    yield toAppStateWithBuffers(sessionState, theme, buffers.toMap)

  /** The saved order, then any other visible buffer by id. `hiddenById` holds every restored buffer. */
  private[session] def restoredBufferOrder(
    sessionState: SessionState,
    hiddenById: Map[BufferId, Boolean]
  ): List[BufferId] =
    val requested = sessionState.bufferOrder.map(BufferId.apply).filter(hiddenById.contains).distinct
    requested ++ hiddenById
      .collect { case (id, hidden) if !hidden && !requested.contains(id) => id }
      .toList
      .sortBy(_.value)

  private def toAppStateWithBuffers(
    sessionState: SessionState,
    theme: Theme,
    bufferMap: Map[BufferId, Buffer]
  ): AppState =
    val restoredLayout = SessionLayout.restore(sessionState.layout, Some(bufferMap.keySet))
    val layout         = restoredLayout.layout
    val focus = sessionState.focus
      .map(SessionFocus.toFocus)
      .filter {
        case Focus.EditorPane(paneId) => layout.editorPanes.contains(paneId)
        case Focus.Surface(surfaceId) => restoredLayout.surfaces.exists(_.id == surfaceId)
        // Unreachable in practice: SessionFocus.toFocus never produces Focus.Modal (modal dialogs aren't persisted,
        // see SessionFocus.fromFocus), but no modal is ever open immediately after a session restore regardless.
        case Focus.Modal => false
      }
      .getOrElse(
        layout.activeEditorPaneId.map(Focus.EditorPane.apply).getOrElse(Focus.EditorPane(PaneId(0)))
      )
    val bufferOrder = restoredBufferOrder(sessionState, bufferMap.view.mapValues(_.hidden).toMap)

    AppState(
      persisted = Persisted(
        layout = layout,
        buffers = bufferMap,
        bufferOrder = bufferOrder,
        focus = focus,
        theme = theme,
        config = sessionState.config,
        recentFiles = sessionState.recentFiles.map(Path.of(_)),
        recentFilesByMode = sessionState.recentFilesByMode.flatMap {
          case (key, paths) => AppMode.fromConfigKey(key).map(mode => mode -> paths.map(Path.of(_)))
        },
        recentFolders = sessionState.recentFolders.map(Path.of(_)),
        commandUsage = CommandUsageHistory.restored(
          sessionState.commandUsage.map { case (name, generation) => CommandId(name) -> generation },
          CommandRegistry.withToggleUI.isRegistered
        ),
        writingDays = sessionState.writingDays.flatMap((key, tally) => tally.restored.map(key -> _))
      ),
      runtime = Runtime(
        uiSurfaces = restoredLayout.surfaces,
        nextBufferId = BufferId(bufferMap.keys.map(_.value).maxOption.getOrElse(-1) + 1),
        nextPaneId = PaneId(layout.editorPanes.keys.map(_.value).maxOption.getOrElse(-1) + 1),
        nextSurfaceId = restoredLayout.nextSurfaceId,
        chapterGhostsVisible = sessionState.config.documentConfig.chapterGhosts,
        summons = ChromeSummons(locked = sessionState.lockedChrome.flatMap(ChromeElement.fromConfigKey).toSet)
      )
    )
