package com.serenity.document

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.io.FileType
import com.serenity.manuscript.ManuscriptProject
import com.serenity.richtext.{DocxDocumentCodec, OdtDocumentCodec, RichTextDocument, RtfDocumentCodec}
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{BookOutline, BookSource}
import com.serenity.ui.layout.Symbol

/** Reads the headings of a book's sources from disk (#3225), each with its section word count. Sources are read as
  * export reads them: DOCX, ODT and RTF through their codecs, anything else as Markdown.
  */
object BookOutlineReader:

  /** Larger than any one chapter file; a source past it is marked rather than read. */
  val MaxSourceBytes: Long = 8L * 1024 * 1024

  /** The book `project` lists, keeping each of `previous`'s sources whose file is unchanged since it was read. */
  def read(project: ManuscriptProject, previous: Option[BookOutline], maxBytes: Long = MaxSourceBytes)(using
    Balance
  ): IO[BookOutline] =
    val kept =
      previous.filter(_.confDir == project.dir).fold(Map.empty[Path, BookSource])(_.sources.map(s => s.path -> s).toMap)
    project.sources.toVector
      .traverse(path => sourceAt(path, kept.get(path), maxBytes))
      .map(BookOutline(project.dir, _, project.goal))

  private def sourceAt(path: Path, before: Option[BookSource], maxBytes: Long)(using Balance): IO[BookSource] =
    stampOf(path).flatMap {
      case None => IO.pure(BookSource(path, None, Left(BookSource.Unreadable)))
      case Some(stamp) =>
        before.filter(_.stamp.contains(stamp)) match
          case Some(unchanged)               => IO.pure(unchanged)
          case None if stamp.size > maxBytes => IO.pure(BookSource(path, Some(stamp), Left(BookSource.TooLarge)))
          case None =>
            contentsOf(path).attempt.map {
              case Right((headings, words)) => BookSource(path, Some(stamp), Right(headings), Some(words))
              case Left(_)                  => BookSource(path, Some(stamp), Left(BookSource.Unreadable))
            }
    }

  private def stampOf(path: Path): IO[Option[BookSource.Stamp]] =
    IO.blocking(BookSource.Stamp(Files.size(path), Files.getLastModifiedTime(path).toMillis)).attempt.map(_.toOption)

  /** A source's headings, and its whole word count: headings and any text before the first heading are the writer's
    * words too, so the book's count takes every one, unlike a section's.
    */
  private def contentsOf(path: Path)(using Balance): IO[(List[Symbol], Int)] =
    FileType.fromPath(path) match
      case FileType.WordOpenXmlDocument => DocxDocumentCodec.read(path).map(richContents)
      case FileType.OpenDocumentText    => OdtDocumentCodec.read(path).map(richContents)
      case FileType.RichText            => RtfDocumentCodec.read(path).map(richContents)
      case _ =>
        IO.blocking(Files.readString(path, StandardCharsets.UTF_8)).map { text =>
          val content = Rope(text)
          (SectionWordCounts.attach(content, MarkdownHeadingIndex.build(content).headings.toList), content.wordCount)
        }

  private def richContents(document: RichTextDocument)(using Balance): (List[Symbol], Int) =
    val content = Rope(document.plainText)
    (SectionWordCounts.attach(content, DocumentOutline.headingsOf(document)), content.wordCount)
