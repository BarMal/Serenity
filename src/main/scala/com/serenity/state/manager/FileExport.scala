package com.serenity.state.manager

import java.nio.file.Path

import cats.effect.IO
import com.serenity.io.FileDialog
import com.serenity.state.models.{FileFailureNotice, Notice}
import org.typelevel.log4cats.Logger

/** Asks where to save an export through the native save dialog, then writes it there. An export that writes no file for
  * any reason but the person cancelling says so in a notice.
  */
final private[manager] class FileExport(
    fileDialog: Option[FileDialog],
    logger: Logger[IO],
    showNotice: Notice => IO[Unit]
):

  /** `label` names the export in the log. `submit` puts the dialog and the write on the caller's effect lane. */
  def run(label: String, submit: IO[Unit] => IO[Unit], directory: IO[Path], suggestedFileName: String)(
    write: Path => IO[Unit]
  ): IO[Unit] =
    fileDialog match
      case None =>
        logger.warn(s"$label needs a native save dialog, and none is available") >>
          showNotice(FileFailureNotice.exportUnavailable)
      case Some(dialog) =>
        submit(
          directory
            .flatMap(from => dialog.chooseSaveFile(Some(from), Some(suggestedFileName)))
            .attempt
            .flatMap {
              case Right(Some(target)) => written(label, target, write)
              case Right(None)         => IO.unit
              case Left(error) =>
                logger.error(error)(s"$label: the save dialog failed") >>
                  showNotice(FileFailureNotice.dialogFailed(error))
            }
        )

  private def written(label: String, target: Path, write: Path => IO[Unit]): IO[Unit] =
    (write(target) >> logger.info(s"$label written to $target")).handleErrorWith(error =>
      logger.error(error)(s"$label failed: ${error.getMessage}") >>
        showNotice(FileFailureNotice.exportFailed(target, error))
    )
