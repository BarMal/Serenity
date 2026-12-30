package com.serenity.state.manager

import java.nio.file.Path
import java.time.{Instant, ZoneId}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.command.{VersionHistoryCommands, VersionsIntent}
import com.serenity.io.FileManager
import com.serenity.session.{Version, VersionKeeper, VersionReason}
import com.serenity.state.models.*
import com.serenity.state.reducers.{Focused, ModalStateReducer}
import com.serenity.ui.layout.WordCountLabel
import com.serenity.ui.widget.Loadable
import org.typelevel.log4cats.Logger

/** Version History (#1208): the kept versions of the document being edited, newest first, each with how much longer or
  * shorter it was than the text now; one highlighted shows beside the picker, read-only, and one picked is restored.
  *
  * Reading versions waits for the ones still being written and decodes files, so it runs on the document's file lane,
  * never on the dispatcher. A restore first keeps the buffer's text as a version of its own, unsaved edits and all, and
  * goes no further when that cannot be kept: what it replaces must always be there to get back.
  */
final private[manager] class VersionHistoryBrowser(
    currentState: IO[AppState],
    lanes: EffectLanePort,
    commitTransition: (AppState => AppState) => IO[Unit],
    keeper: VersionKeeper,
    fileManager: FileManager,
    showNotice: Notice => IO[Unit],
    logger: Logger[IO],
    zone: IO[ZoneId] = IO(ZoneId.systemDefault())
):

  def handle(intent: VersionsIntent): IO[Unit] =
    intent match
      case VersionsIntent.Browse                       => browse
      case VersionsIntent.Preview(bufferId, versionId) => preview(bufferId, versionId)
      case VersionsIntent.Restore(bufferId, versionId) =>
        commitTransition(VersionPreview.closed) >> restore(bufferId, versionId)
      case VersionsIntent.ClosePreview              => commitTransition(VersionPreview.closed)
      case VersionsIntent.Name                      => askForName
      case VersionsIntent.KeepNamed(bufferId, name) => keepNamed(bufferId, name)

  private def browse: IO[Unit] =
    currentState.flatMap(state =>
      Focused.bufferOf(state).flatMap(buffer => buffer.document.filePath.map(buffer.id -> _)) match
        case None => showNotice(VersionHistoryBrowser.notSaved)
        case Some((bufferId, path)) =>
          onLane(path)(
            (keeper.versions(path, wordsOf(path)).attempt, IO.realTimeInstant, zone).flatMapN { (listed, now, zoneId) =>
              lanes.ensureOnDispatcher(
                commitTransition(VersionHistoryBrowser.withPicker(_, bufferId, listed, now, zoneId))
              )
            }
          )
    )

  private def askForName: IO[Unit] =
    currentState.flatMap(state =>
      Focused.bufferOf(state).filter(_.document.filePath.isDefined) match
        case None => showNotice(VersionHistoryBrowser.notSaved)
        case Some(buffer) =>
          commitTransition(ModalStateReducer.show(Modal.TextPrompt(TextPrompt.versionName(buffer.id)), _).state)
    )

  /** The buffer's text as it is now, unsaved edits and all, kept as a version called `name`. */
  private def keepNamed(bufferId: BufferId, name: String): IO[Unit] =
    currentState.flatMap(state =>
      state.persisted.buffers.get(bufferId).flatMap(buffer => buffer.document.filePath.map(buffer -> _)) match
        case None => IO.unit
        case Some((buffer, path)) =>
          onLane(path)(
            fileManager
              .bytesFor(buffer, path)
              .flatMap(bytes =>
                keeper.keep(path, bytes, VersionReason.Named, Some(name), Some(buffer.document.content.wordCount))
              )
              .attempt
              .flatMap {
                case Right(_) => showNotice(VersionHistoryBrowser.keptAs(name))
                case Left(error) =>
                  logger.warn(error)(s"[HISTORY] Could not keep a named version of $path") >>
                    showNotice(VersionHistoryBrowser.notNamed)
              }
          )
    )

  private def preview(bufferId: BufferId, versionId: String): IO[Unit] =
    withVersion(bufferId, versionId) { (path, version) =>
      readVersion(path, version).flatMap {
        case Right(read) =>
          lanes.ensureOnDispatcher(commitTransition(VersionPreview.shown(_, bufferId, read)))
        case Left(error) => logger.warn(error)(s"[HISTORY] Could not read a version of $path for its preview")
      }
    }

  private def restore(bufferId: BufferId, versionId: String): IO[Unit] =
    withVersion(bufferId, versionId) { (path, version) =>
      readVersion(path, version).flatMap {
        case Left(error) =>
          logger.warn(error)(s"[HISTORY] Could not read a version of $path") >>
            showNotice(VersionHistoryBrowser.unreadable)
        case Right(read) =>
          keptBeforeRestore(bufferId, path).flatMap {
            case Left(error) =>
              logger.warn(error)(s"[HISTORY] Could not keep $path before a restore") >>
                showNotice(VersionHistoryBrowser.notKept)
            case Right(()) =>
              lanes.dispatchEffectResult(EffectResult.VersionRestored(bufferId, read), _ => IO.unit)
          }
      }
    }

  /** The buffer's text now, kept as a version and written before the restore goes ahead. */
  private def keptBeforeRestore(bufferId: BufferId, path: Path): IO[Either[Throwable, Unit]] =
    currentState
      .flatMap(state =>
        IO.fromOption(state.persisted.buffers.get(bufferId))(new NoSuchElementException(s"No buffer $bufferId"))
      )
      .flatMap(buffer =>
        fileManager
          .bytesFor(buffer, path)
          .flatMap(bytes =>
            keeper.keep(path, bytes, VersionReason.BeforeRestore, None, Some(buffer.document.content.wordCount))
          )
      )
      .void
      .attempt

  /** Runs `use` on the file lane of the buffer's file with the version named `versionId`, once the versions queued
    * before are written; a version no longer kept is said so.
    */
  private def withVersion(bufferId: BufferId, versionId: String)(use: (Path, Version) => IO[Unit]): IO[Unit] =
    currentState.flatMap(state =>
      state.persisted.buffers.get(bufferId).flatMap(_.document.filePath) match
        case None => IO.unit
        case Some(path) =>
          onLane(path)(
            keeper
              .versions(path, wordsOf(path))
              .map(_.find(VersionHistoryBrowser.idOf(_) == versionId))
              .flatMap(_.fold(showNotice(VersionHistoryBrowser.gone))(use(path, _)))
          )
    )

  private def readVersion(path: Path, version: Version): IO[Either[Throwable, Buffer]] =
    keeper.read(path, version).flatMap(fileManager.bufferFromBytes(path, _, BufferId(-1), None)).attempt

  private def wordsOf(path: Path)(bytes: Array[Byte]): IO[Option[Int]] =
    fileManager.bufferFromBytes(path, bytes, BufferId(-1), None).map(read => Some(read.document.content.wordCount))

  private def onLane(path: Path)(job: IO[Unit]): IO[Unit] =
    lanes.submitEffect(StateManagerFilePersistence.fileLane(path), job)

private[manager] object VersionHistoryBrowser:

  val PickerTitle: String = VersionHistoryCommands.Label
  val NothingKept: String = "No versions yet"

  private def notice(text: String): Notice =
    Notice(NoticeLevel.Info, text, hint = Some(FileFailureNotice.Dismiss))

  private[manager] val notSaved: Notice   = notice("No versions yet: this document has not been saved")
  private[manager] val gone: Notice       = notice("That version is no longer kept")
  private[manager] val unreadable: Notice = notice("That version could not be read")

  private[manager] val notKept: Notice =
    Notice(
      NoticeLevel.Error,
      "Not restored: the current text could not be kept first",
      hint = Some(FileFailureNotice.Dismiss)
    )

  private[manager] def keptAs(name: String): Notice = notice(s"Kept this version as \u201c$name\u201d")
  private[manager] val notNamed: Notice =
    Notice(NoticeLevel.Error, "This version could not be kept", hint = Some(FileFailureNotice.Dismiss))

  def idOf(version: Version): String = s"${version.keptAtEpochMillis}-${version.digest}"

  def withPicker(
    state: AppState,
    bufferId: BufferId,
    listed: Either[Throwable, List[Version]],
    now: Instant,
    zone: ZoneId
  ): AppState =
    val currentWords = state.persisted.buffers.get(bufferId).map(_.document.content.wordCount)
    val picker = listed.fold(
      error => ListPicker.loading(PickerTitle).copy(items = Loadable.Failed(FileFailureNotice.cause(error))),
      versions =>
        ListPicker
          .of(PickerTitle, versions.map(choiceFor(_, bufferId, currentWords, now, zone)), NothingKept)
          .copy(onDismiss = Some(VersionPreview.closeCommand))
    )
    ModalStateReducer.show(Modal.ListPicker(picker), state).state

  def choiceFor(
    version: Version,
    bufferId: BufferId,
    currentWords: Option[Int],
    now: Instant,
    zone: ZoneId
  ): ListChoice =
    val id    = idOf(version)
    val label = version.name.getOrElse(DiscardedTextRecovery.when(version.keptAtEpochMillis, now, zone))
    ListChoice(
      label,
      Some((reasonLabel(version.reason) :: delta(version.words, currentWords).toList).mkString(" · ")),
      VersionHistoryCommands.restore(bufferId, id, label),
      preview = Some(VersionHistoryCommands.preview(bufferId, id))
    )

  def reasonLabel(reason: VersionReason): String =
    reason match
      case VersionReason.Saved         => "Saved"
      case VersionReason.Draft         => "Draft"
      case VersionReason.BeforeRestore => "Before a restore"
      case VersionReason.Named         => "Named"
      case VersionReason.Recovered     => "Recovered"

  /** How much longer or shorter the version was than the text now: "+120 words", "−35 words", "same length". */
  def delta(versionWords: Option[Int], currentWords: Option[Int]): Option[String] =
    (versionWords, currentWords).mapN { (kept, now) =>
      val difference = kept - now
      if difference == 0 then "same length"
      else
        val sign = if difference > 0 then "+" else "\u2212"
        s"$sign${WordCountLabel.described(math.abs(difference))}"
    }
