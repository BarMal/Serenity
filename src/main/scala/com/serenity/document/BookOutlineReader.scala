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
      .map(BookOutline(project.dir, _))

  private def sourceAt(path: Path, before: Option[BookSource], maxBytes: Long)(using Balance): IO[BookSource] =
    stampOf(path).flatMap {
      case None => IO.pure(BookSource(path, None, Left(BookSource.Unreadable)))
      case Some(stamp) =>
        before.filter(_.stamp.contains(stamp)) match
          case Some(unchanged)               => IO.pure(unchanged)
          case None if stamp.size > maxBytes => IO.pure(BookSource(path, Some(stamp), Left(BookSource.TooLarge)))
          case None =>
            headingsOf(path).attempt.map(read =>
              BookSource(path, Some(stamp), read.leftMap(_ => BookSource.Unreadable))
            )
    }

  private def stampOf(path: Path): IO[Option[BookSource.Stamp]] =
    IO.blocking(BookSource.Stamp(Files.size(path), Files.getLastModifiedTime(path).toMillis)).attempt.map(_.toOption)

  private def headingsOf(path: Path)(using Balance): IO[List[Symbol]] =
    FileType.fromPath(path) match
      case FileType.WordOpenXmlDocument => DocxDocumentCodec.read(path).map(richHeadings)
      case FileType.OpenDocumentText    => OdtDocumentCodec.read(path).map(richHeadings)
      case FileType.RichText            => RtfDocumentCodec.read(path).map(richHeadings)
      case _ =>
        IO.blocking(Files.readString(path, StandardCharsets.UTF_8)).map { text =>
          val content = Rope(text)
          SectionWordCounts.attach(content, MarkdownHeadingIndex.build(content).headings.toList)
        }

  private def richHeadings(document: RichTextDocument)(using Balance): List[Symbol] =
    SectionWordCounts.attach(Rope(document.plainText), DocumentOutline.headingsOf(document))
