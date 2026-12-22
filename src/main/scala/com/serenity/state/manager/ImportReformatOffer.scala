package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.command.{Command, CommandCategory, CommandIntent, RichTextIntent}
import com.serenity.io.FileType
import com.serenity.state.models.{AppState, BufferId, NoticeLevel}
import com.serenity.state.reducers.NoticeReducer

/** After a document in a word processor's format is opened from disk, offers once to reformat the headings that keep
  * the formatting they were imported with, which the heading styles cannot change (#2628). Only an opening asks:
  * session restore and reloads go other ways, and nothing is remembered between openings.
  */
private[manager] object ImportReformatOffer:

  private val ImportedFormats: Set[FileType] =
    Set(FileType.RichText, FileType.WordOpenXmlDocument, FileType.OpenDocumentText)

  /** `current` with the offer asked, when opening `path` took `previous` to `current` and the opened document has
    * headings a reformat would change; otherwise `current` itself.
    */
  def afterOpening(previous: AppState, current: AppState, path: Path, nowNanos: Long): AppState =
    val offer =
      for
        _        <- Option.when(ImportedFormats.contains(FileType.fromPath(path)))(())
        _        <- Option.when(openBufferFor(previous, path).isEmpty)(())
        bufferId <- openBufferFor(current, path)
        buffer   <- current.persisted.buffers.get(bufferId)
        document <- buffer.richText.richTextDocument
        headings = document.reformatHeadings().report.headings
        if headings > 0
      yield NoticeReducer.asked(
        current,
        NoticeLevel.Info,
        message(headings, Option(path.getFileName).fold(path.toString)(_.toString)),
        List("Reformat Headings" -> Some(reformat(bufferId)), "Keep Formatting" -> None),
        nowNanos
      )
    offer.getOrElse(current)

  private def openBufferFor(state: AppState, path: Path): Option[BufferId] =
    val wanted = path.normalize
    state.persisted.bufferOrder.find(id =>
      state.persisted.buffers.get(id).exists(_.document.filePath.exists(_.normalize == wanted))
    )

  private def message(headings: Int, fileName: String): String =
    if headings == 1 then
      s"1 heading in $fileName keeps the formatting it was imported with, so heading styles don't change it."
    else
      s"$headings headings in $fileName keep the formatting they were imported with, so heading styles don't change them."

  private def reformat(bufferId: BufferId): Command =
    Command.typed(
      "reformat-imported-headings",
      "Reformat the imported document's headings to the current styles",
      CommandIntent.RichText(RichTextIntent.ReformatHeadingsIn(bufferId)),
      CommandCategory.Edit,
      label = "Reformat Headings"
    )
