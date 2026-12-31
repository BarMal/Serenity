package com.serenity.state.manager

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.document.BookOutlineReader
import com.serenity.manuscript.ManuscriptProject
import com.serenity.rope.Balance
import com.serenity.state.effects.{Lane, LaneKey, LanePolicy}
import com.serenity.state.models.*

/** Keeps `runtime.bookOutline` the book beside the focused document (#3225). It is read again on moving to a document
  * in another folder, on saving that folder's `manuscript.conf`, and on opening Go to Heading -- the picker shows what
  * was last read, and the read it starts brings any source changed on disk up to date for the next look.
  */
private[manager] object ManuscriptProjectSync:

  val ReadLane: Lane.Keyed = Lane.Keyed(LaneKey.Manuscript, LanePolicy.SwitchLatest)

  private given Balance = Balance.default

  /** The folder whose book is due to be read after the commit from `previous` to `committed`, if any. */
  def loadDue(committed: AppState, previous: AppState): Option[Path] =
    focusedFolder(committed).filter(folder =>
      !focusedFolder(previous).contains(folder) || confSaved(committed, previous, folder) ||
        sourceSaved(committed, previous) || (HeadingPicker.isOpen(committed) && !HeadingPicker.isOpen(previous))
    )

  /** Submits the read [[loadDue]] calls for after the commit from `previous` to `committed`, handing its result to
    * `post`.
    */
  def scheduleRead(
    committed: AppState,
    previous: AppState,
    submit: (Lane.Scheduled, IO[Unit]) => IO[Unit],
    post: EffectResult => IO[Unit]
  ): IO[Unit] =
    loadDue(committed, previous).traverse_(folder =>
      submit(ReadLane, read(folder, committed.runtime.bookOutline).flatMap(post))
    )

  /** The book `folder`'s `manuscript.conf` lists, or `None` when it has none, lists no source or does not decode. */
  def read(folder: Path, previous: Option[BookOutline]): IO[EffectResult] =
    val conf = ManuscriptProject.confIn(folder)
    IO.blocking(Option.when(Files.isRegularFile(conf))(Files.readString(conf, StandardCharsets.UTF_8)))
      .map(_.flatMap(ManuscriptProject.fromConf(folder, _).toOption.flatten))
      .handleError(_ => None)
      .flatMap(_.traverse(BookOutlineReader.read(_, previous)))
      .map(EffectResult.BookOutlineRead(folder, _))

  /** `state` holding `book`, unless the focused document has since moved to another folder. */
  def withBook(state: AppState, folder: Path, book: Option[BookOutline]): AppState =
    if focusedFolder(state).contains(folder) then state.copy(runtime = state.runtime.copy(bookOutline = book))
    else state

  def focusedFolder(state: AppState): Option[Path] =
    focusedPath(state).flatMap(path => Option(path.getParent))

  def focusedPath(state: AppState): Option[Path] =
    state.currentEditorBufferId
      .flatMap(state.persisted.buffers.get)
      .flatMap(_.document.filePath)
      .map(_.toAbsolutePath.normalize)

  private def confSaved(committed: AppState, previous: AppState, folder: Path): Boolean =
    val conf = ManuscriptProject.confIn(folder)
    savedSince(committed, previous)(_ == conf)

  // A saved source is read again so that, once it closes, the book counts what was saved rather than what was read.
  private def sourceSaved(committed: AppState, previous: AppState): Boolean =
    committed.runtime.bookOutline.exists(book => savedSince(committed, previous)(book.contains))

  private def savedSince(committed: AppState, previous: AppState)(isWatched: Path => Boolean): Boolean =
    committed.persisted.buffers.exists((id, buffer) =>
      buffer.document.filePath.exists(path => isWatched(path.toAbsolutePath.normalize)) &&
        previous.persisted.buffers.get(id).exists(_.document.savedGeneration < buffer.document.savedGeneration)
    )
