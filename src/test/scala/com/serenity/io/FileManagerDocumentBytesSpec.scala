package com.serenity.io

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.richtext.{DocxDocumentCodec, OdtDocumentCodec, RichTextDocument, RtfDocumentCodec}
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{Buffer, BufferId, CursorPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A kept version is the bytes a save wrote, and showing one is reading those bytes the way opening the file would. So
  * the bytes a buffer would be saved as, and the buffer a file's bytes open as, each have exactly one definition,
  * shared with save and open.
  */
class FileManagerDocumentBytesSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val manager = FileManager()

  private def fileWith(name: String, bytes: Array[Byte]): Path =
    Files.write(TestTemp.directory("file-manager-document-bytes").resolve(name), bytes)

  private def richBytes(name: String, text: String): Array[Byte] =
    val document = RichTextDocument.fromPlainText(text)
    name.substring(name.lastIndexOf('.') + 1) match
      case "docx" => DocxDocumentCodec.writeBytes(document)
      case "odt"  => OdtDocumentCodec.writeBytes(document)
      case _      => RtfDocumentCodec.writeBytes(document)

  private val formats: List[(String, Array[Byte])] = List(
    "notes.txt"  -> "first line\r\nsecond line\r\n".getBytes("UTF-8"),
    "chapter.md" -> "# Title\n\nSome *words* here.\n".getBytes("UTF-8"),
    "story.rtf"  -> richBytes("story.rtf", "Once upon a time"),
    "story.odt"  -> richBytes("story.odt", "Once upon a time"),
    "story.docx" -> richBytes("story.docx", "Once upon a time")
  )

  private def edited(buffer: Buffer): Buffer =
    val text = buffer.document.content.collect() + "more"
    buffer.withEditedContent(Rope(text), List(CursorPosition(0, 0)), richTextDocument = None)

  formats.foreach { (name, original) =>
    s"The bytes for a $name buffer" should "be exactly what saving it writes" in {
      val path   = fileWith(name, original)
      val buffer = edited(manager.loadFile(path, BufferId(1)).unsafeRunSync())

      val expected = manager.bytesFor(buffer, path).unsafeRunSync()
      val _        = manager.saveBuffer(buffer).unsafeRunSync()

      Files.readAllBytes(path) shouldBe expected
    }

    s"Opening a $name file's bytes" should "give the buffer opening the file gives" in {
      val path   = fileWith(name, original)
      val opened = manager.loadFile(path, BufferId(1)).unsafeRunSync()

      val fromBytes = manager.bufferFromBytes(path, original, BufferId(1), opened.document.revision).unsafeRunSync()

      fromBytes.document.content.collect() shouldBe opened.document.content.collect()
      fromBytes.richText.richTextDocument shouldBe opened.richText.richTextDocument
    }

    it should "read back the text the bytes for an edited buffer were written from" in {
      val path   = fileWith(name, original)
      val buffer = edited(manager.loadFile(path, BufferId(1)).unsafeRunSync())

      val bytes = manager.bytesFor(buffer, path).unsafeRunSync()

      manager.bufferFromBytes(path, bytes, BufferId(2), None).unsafeRunSync().document.content.collect() shouldBe
        buffer.document.content.collect()
    }
  }

end FileManagerDocumentBytesSpec
