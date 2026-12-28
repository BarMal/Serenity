package com.serenity.state.manager

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDate, ZoneId}
import java.util.Locale

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.DiscardedTextCommands
import com.serenity.io.FileManager
import com.serenity.lsp.config.LanguageId
import com.serenity.session.{DiscardedCopies, DiscardedCopy}
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalStateReducer
import com.serenity.ui.layout.LayoutEngine
import com.serenity.ui.widget.Loadable
import org.typelevel.log4cats.Logger

/** "Recover Discarded Text": a picker of the copies kept behind choices that threw text away, newest first, and the
  * chosen one opened as a new untitled buffer. Untitled, so the file it came from is never touched until the user saves
  * it somewhere. Shaped to become the discarded-copies half of the revision history's "get it back" view (#1208).
  */
final private[manager] class DiscardedTextRecovery(
    currentState: IO[AppState],
    commitState: (AppState, AppState) => IO[Unit],
    copies: DiscardedCopies,
    fileManager: FileManager,
    showNotice: Notice => IO[Unit],
    logger: Logger[IO],
    zone: IO[ZoneId] = IO(ZoneId.systemDefault())
):

  def recover(copyId: Option[String]): IO[Unit] =
    copyId.fold(openPicker)(open)

  private def openPicker: IO[Unit] =
    (copies.list.attempt, IO.realTimeInstant, zone).flatMapN { (listed, now, zoneId) =>
      currentState.flatMap(state => commitState(DiscardedTextRecovery.withPicker(state, listed, now, zoneId), state))
    }

  private def open(copyId: String): IO[Unit] =
    copies.list.map(_.find(_.id == copyId)).flatMap {
      case None => showNotice(DiscardedTextRecovery.gone)
      case Some(copy) =>
        fileManager
          .loadFile(copies.pathOf(copy), BufferId(-1))
          .attempt
          .flatMap {
            case Right(loaded) =>
              currentState.flatMap(state => commitState(DiscardedTextRecovery.withOpened(state, copy, loaded), state))
            case Left(error) =>
              logger.error(error)(s"[DISCARDED] Could not open the copy ${copy.contentFile}") >>
                showNotice(FileFailureNotice.openFailed(copies.pathOf(copy), error))
          }
    }

private[manager] object DiscardedTextRecovery:

  val PickerTitle: String = DiscardedTextCommands.Label
  val NothingKept: String = "No discarded text"

  private[manager] val gone: Notice =
    Notice(NoticeLevel.Info, "That copy is no longer kept", hint = Some(FileFailureNotice.Dismiss))

  def withPicker(
    state: AppState,
    listed: Either[Throwable, List[DiscardedCopy]],
    now: Instant,
    zone: ZoneId
  ): AppState =
    val picker = listed.fold(
      error => ListPicker.loading(PickerTitle).copy(items = Loadable.Failed(FileFailureNotice.cause(error))),
      kept => ListPicker.of(PickerTitle, kept.map(choiceFor(_, now, zone)), NothingKept)
    )
    ModalStateReducer.show(Modal.ListPicker(picker), state).state

  def choiceFor(copy: DiscardedCopy, now: Instant, zone: ZoneId): ListChoice =
    ListChoice(
      copy.label,
      Some(s"${copy.reason.description} · ${when(copy.keptAtEpochMillis, now, zone)}"),
      DiscardedTextCommands.open(copy.id, copy.label)
    )

  /** "Today 14:32", "Yesterday 09:05", or "22 Dec 14:32", in the user's zone. */
  def when(epochMillis: Long, now: Instant, zone: ZoneId): String =
    val at    = Instant.ofEpochMilli(epochMillis).atZone(zone)
    val today = LocalDate.ofInstant(now, zone)
    val time  = at.format(DateTimeFormatter.ofPattern("HH:mm", Locale.ROOT))
    if at.toLocalDate == today then s"Today $time"
    else if at.toLocalDate == today.minusDays(1) then s"Yesterday $time"
    else s"${at.format(DateTimeFormatter.ofPattern("d MMM", Locale.ENGLISH))} $time"

  /** `loaded` as a new untitled buffer, focused: it has no file, so closing it asks before throwing it away again. */
  def withOpened(state: AppState, copy: DiscardedCopy, loaded: Buffer): AppState =
    val bufferId =
      Iterator
        .iterate(state.runtime.nextBufferId)(id => BufferId(id.value + 1))
        .dropWhile(state.persisted.buffers.contains)
        .next()
    val document = loaded.document.copy(
      filePath = None,
      revision = None,
      language = loaded.document.language.orElse(languageOf(copy))
    )
    val withBuffer = state.copy(
      persisted = state.persisted
        .copy(buffers = state.persisted.buffers + (bufferId -> loaded.copy(id = bufferId, document = document))),
      runtime = state.runtime.copy(nextBufferId = BufferId(bufferId.value + 1))
    )
    val focused = EditorState.focusBuffer(
      EditorState.rebalancePanes(EditorState.insertBufferInOrder(withBuffer, bufferId), Some(bufferId)),
      bufferId
    )
    focused.runtime.viewportSize.fold(focused)(LayoutEngine.syncViewportDimensions(focused, _))

  /** Text kept from a Markdown buffer reads as Markdown again. */
  private def languageOf(copy: DiscardedCopy): Option[LanguageId] =
    Option.when(
      copy.fileBytesExtension.isEmpty && copy.originalPath.exists(_.toLowerCase(Locale.ROOT).endsWith(".md"))
    )(LanguageId.Markdown)
