package com.serenity.richtext

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.atomic.AtomicInteger
import java.util.zip.{ZipEntry, ZipInputStream, ZipOutputStream}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.sun.net.httpserver.HttpServer
import org.scalatest.EitherValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DocxDocumentCodecSpec extends AnyFlatSpec with Matchers with EitherValues:

  "DocxDocumentCodec" should "read inline marks and paragraph alignment from DOCX" in {
    val documentXml =
      """<?xml version="1.0" encoding="UTF-8"?>
        |<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
        |  <w:body>
        |    <w:p>
        |      <w:pPr><w:jc w:val="center"/></w:pPr>
        |      <w:r><w:t>plain </w:t></w:r>
        |      <w:r><w:rPr><w:b/></w:rPr><w:t>bold</w:t></w:r>
        |      <w:r><w:t> </w:t></w:r>
        |      <w:r><w:rPr><w:i/></w:rPr><w:t>italic</w:t></w:r>
        |      <w:r><w:t> </w:t></w:r>
        |      <w:r><w:rPr><w:u w:val="single"/></w:rPr><w:t>under</w:t></w:r>
        |    </w:p>
        |  </w:body>
        |</w:document>""".stripMargin

    val document  = DocxDocumentCodec.readBytes(docxBytes(documentXml)).value
    val paragraph = singleParagraph(document)

    paragraph.alignment shouldBe Some(ParagraphAlignment.Center)
    paragraph.plainText shouldBe "plain bold italic under"
    marksForText(paragraph, "bold") should contain(InlineMark.Bold)
    marksForText(paragraph, "italic") should contain(InlineMark.Italic)
    marksForText(paragraph, "under") should contain(InlineMark.Underline)
  }

  it should "write native rich text documents as readable DOCX" in {
    val source = RichTextDocument(
      List(
        RichTextParagraph(
          runs = List(
            RichTextRun("Hello ", RichTextStyle.empty),
            RichTextRun("world", RichTextStyle(marks = Set(InlineMark.Bold, InlineMark.Underline)))
          ),
          alignment = Some(ParagraphAlignment.Right)
        )
      )
    )

    val decoded   = DocxDocumentCodec.readBytes(DocxDocumentCodec.writeBytes(source)).value
    val paragraph = singleParagraph(decoded)

    paragraph.alignment shouldBe Some(ParagraphAlignment.Right)
    paragraph.plainText shouldBe "Hello world"
    marksForText(paragraph, "world") should contain allOf (InlineMark.Bold, InlineMark.Underline)
  }

  it should "read text runs nested inside DOCX hyperlinks" in {
    val documentXml =
      """<?xml version="1.0" encoding="UTF-8"?>
        |<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
        |  <w:body>
        |    <w:p>
        |      <w:r><w:t>Read </w:t></w:r>
        |      <w:hyperlink w:anchor="guide"><w:r><w:rPr><w:b/></w:rPr><w:t>the guide</w:t></w:r></w:hyperlink>
        |      <w:r><w:t>.</w:t></w:r>
        |    </w:p>
        |  </w:body>
        |</w:document>""".stripMargin

    val paragraph = singleParagraph(DocxDocumentCodec.readBytes(docxBytes(documentXml)).value)

    paragraph.plainText shouldBe "Read the guide."
    marksForText(paragraph, "the guide") should contain(InlineMark.Bold)
  }

  it should "preserve heading roles and font metadata" in {
    val source = RichTextDocument(
      List(
        RichTextParagraph(
          List(
            RichTextRun(
              "Chapter One",
              RichTextStyle(fontFamily = Some("Serif"), fontSize = Some(18.0f), color = Some("#336699"))
            )
          ),
          role = ParagraphRole.Heading(2)
        )
      )
    )

    val decoded   = DocxDocumentCodec.readBytes(DocxDocumentCodec.writeBytes(source)).value
    val paragraph = singleParagraph(decoded)
    val style     = paragraph.runs.head.style

    paragraph.role shouldBe ParagraphRole.Heading(2)
    style.fontFamily shouldBe Some("Serif")
    style.fontSize.map(_.round) shouldBe Some(18)
    style.color shouldBe Some("#336699")
  }

  it should "preserve a drop cap paragraph role and its line span" in {
    val source = RichTextDocument(
      List(RichTextParagraph.plain("Chapter One", role = ParagraphRole.DropCap(4)))
    )

    val decoded   = DocxDocumentCodec.readBytes(DocxDocumentCodec.writeBytes(source)).value
    val paragraph = singleParagraph(decoded)

    paragraph.role shouldBe ParagraphRole.DropCap(4)
    paragraph.plainText shouldBe "Chapter One"
  }

  it should "write drop cap paragraphs using the native w:framePr representation" in {
    val source = RichTextDocument(
      List(RichTextParagraph.plain("Chapter One", role = ParagraphRole.DropCap(3)))
    )

    val documentXml = RichTextArchive
      .zipEntry(DocxDocumentCodec.writeBytes(source), "word/document.xml", "DOCX")
      .value
      .map(new String(_, java.nio.charset.StandardCharsets.UTF_8))
      .getOrElse(fail("word/document.xml missing from written DOCX archive"))

    documentXml should include("""w:dropCap="drop"""")
    documentXml should include("""w:lines="3"""")
  }

  it should "write tabs and line breaks as native DOCX run elements" in {
    val source = RichTextDocument(
      List(RichTextParagraph(List(RichTextRun("alpha\tbeta"), RichTextRun.softBreak(), RichTextRun("gamma"))))
    )

    val bytes       = DocxDocumentCodec.writeBytes(source)
    val documentXml = zipEntryText(bytes, "word/document.xml")
    val decoded     = DocxDocumentCodec.readBytes(bytes).value

    documentXml should include("<w:tab/>")
    documentXml should include("<w:br/>")
    singleParagraph(decoded).runs shouldBe
      List(RichTextRun("alpha\tbeta"), RichTextRun.softBreak(), RichTextRun("gamma"))
    decoded.exportText shouldBe "alpha\tbeta\ngamma"
  }

  it should "keep a table as a read-only line and report it as preserved" in {
    val xml = fixture("docx-unsupported-table.xml")

    val imported = DocxDocumentCodec.readBytesWithFidelity(docxBytes(xml)).value

    imported.document.exportText shouldBe "kept text\n"
    imported.document.paragraphAt(1).exists(_.isOpaqueBlock) shouldBe true
    imported.fidelity.wouldDrop shouldBe empty
    imported.fidelity.summary shouldBe "1 table preserved read-only"
  }

  it should "read and write DOCX files through IO" in {
    val path   = TestTemp.file("serenity-rich-text", ".docx")
    val source = RichTextDocument.oneParagraph("Saved text")

    try
      DocxDocumentCodec.write(source, path).unsafeRunSync()

      val loaded = DocxDocumentCodec.read(path).unsafeRunSync()

      loaded.plainText shouldBe "Saved text"
    finally Files.deleteIfExists(path)
  }

  it should "fail safely when the DOCX document entry is missing" in {
    val error = DocxDocumentCodec.readBytes(emptyZipBytes()).left.value

    error.getMessage should include("missing word/document.xml")
  }

  it should "fail safely when the DOCX document entry is oversized" in {
    val bytes = docxRawBytes("word/document.xml", Array.fill(RichTextArchive.MaxXmlEntryBytes + 1)(0.toByte))

    val error = DocxDocumentCodec.readBytes(bytes).left.value

    error.getMessage should include("word/document.xml is too large")
  }

  it should "wrap malformed DOCX XML in a codec exception" in {
    val error = DocxDocumentCodec.readBytes(docxBytes("<w:document>")).left.value

    error.getMessage should include("DOCX document could not be decoded")
  }

  it should "reject DOCX XML with external entities" in
    withHttpRequestCounter { (resourceUrl, requests) =>
      val xml =
        s"""<?xml version="1.0" encoding="UTF-8"?>
           |<!DOCTYPE w:document [<!ENTITY external SYSTEM "$resourceUrl">]>
           |<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
           |  <w:body><w:p><w:r><w:t>&external;</w:t></w:r></w:p></w:body>
           |</w:document>""".stripMargin

      val error = DocxDocumentCodec.readBytes(docxBytes(xml)).left.value

      error.getMessage should include("DOCX document could not be decoded")
      requests.get() shouldBe 0
    }

  it should "reject DOCX XML with an external DTD without requesting it" in
    withHttpRequestCounter { (resourceUrl, requests) =>
      val xml =
        s"""<?xml version="1.0" encoding="UTF-8"?>
           |<!DOCTYPE w:document SYSTEM "$resourceUrl">
           |<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
           |  <w:body><w:p><w:r><w:t>safe</w:t></w:r></w:p></w:body>
           |</w:document>""".stripMargin

      val error = DocxDocumentCodec.readBytes(docxBytes(xml)).left.value

      error.getMessage should include("DOCX document could not be decoded")
      requests.get() shouldBe 0
    }

  it should "not request an external DOCX schema hint" in
    withHttpRequestCounter { (resourceUrl, requests) =>
      val xml =
        s"""<?xml version="1.0" encoding="UTF-8"?>
           |<w:document
           |    xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"
           |    xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"
           |    xsi:schemaLocation="http://schemas.openxmlformats.org/wordprocessingml/2006/main $resourceUrl">
           |  <w:body><w:p><w:r><w:t>safe</w:t></w:r></w:p></w:body>
           |</w:document>""".stripMargin

      DocxDocumentCodec.readBytes(docxBytes(xml)).value.plainText shouldBe "safe"
      requests.get() shouldBe 0
    }

  it should "reject DOCX XML with entity expansion payloads" in {
    val xml =
      """<?xml version="1.0" encoding="UTF-8"?>
        |<!DOCTYPE w:document [
        |  <!ENTITY a "0123456789">
        |  <!ENTITY b "&a;&a;&a;&a;&a;&a;&a;&a;&a;&a;">
        |  <!ENTITY c "&b;&b;&b;&b;&b;&b;&b;&b;&b;&b;">
        |]>
        |<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
        |  <w:body><w:p><w:r><w:t>&c;</w:t></w:r></w:p></w:body>
        |</w:document>""".stripMargin

    val error = DocxDocumentCodec.readBytes(docxBytes(xml)).left.value

    error.getMessage should include("DOCX document could not be decoded")
  }

  private def docxBytes(documentXml: String): Array[Byte] =
    docxRawBytes("word/document.xml", documentXml.getBytes(StandardCharsets.UTF_8))

  private def fixture(name: String): String =
    scala.io.Source.fromResource(s"richtext/$name").mkString

  private def emptyZipBytes(): Array[Byte] =
    val output = java.io.ByteArrayOutputStream()
    ZipOutputStream(output).close()
    output.toByteArray

  private def docxRawBytes(entryName: String, content: Array[Byte]): Array[Byte] =
    val output = java.io.ByteArrayOutputStream()
    val zip    = ZipOutputStream(output)
    try
      zip.putNextEntry(ZipEntry(entryName))
      zip.write(content)
      zip.closeEntry()
    finally zip.close()
    output.toByteArray

  private def withHttpRequestCounter(test: (String, AtomicInteger) => Unit): Unit =
    val requests = AtomicInteger(0)
    val server   = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext(
      "/resource",
      exchange =>
        requests.incrementAndGet()
        val body = "<!ELEMENT document ANY>".getBytes(StandardCharsets.UTF_8)
        exchange.sendResponseHeaders(200, body.length.toLong)
        try exchange.getResponseBody.write(body)
        finally exchange.close()
    )
    server.start()
    try test(s"http://127.0.0.1:${server.getAddress.getPort}/resource", requests)
    finally server.stop(0)

  it should "round-trip hyperlink targets through document relationships and anchors" in {
    val link   = RichTextStyle.empty.withLink("https://example.com/a?x=1&y=2")
    val anchor = RichTextStyle.empty.withLink("#chapter-1")
    val source = RichTextDocument(
      List(
        RichTextParagraph(List(RichTextRun("see "), RichTextRun("the guide", link), RichTextRun(" and "))),
        RichTextParagraph(List(RichTextRun("again", link), RichTextRun("up", anchor)))
      )
    )

    val bytes   = DocxDocumentCodec.writeBytes(source)
    val decoded = DocxDocumentCodec.readBytesWithFidelity(bytes).value

    decoded.document shouldBe source
    decoded.fidelity.wouldDrop shouldBe empty
    val relationships = zipEntryText(bytes, "word/_rels/document.xml.rels")
    relationships.split("<Relationship ").count(_.contains("TargetMode=\"External\"")) shouldBe 1
    zipEntryText(bytes, "word/document.xml") should include("""w:anchor="chapter-1"""")
  }

  private def zipEntryText(bytes: Array[Byte], name: String): String =
    val input = ZipInputStream(java.io.ByteArrayInputStream(bytes))
    try
      Iterator
        .continually(input.getNextEntry)
        .takeWhile(_ != null)
        .find(_.getName == name)
        .map { _ =>
          val output = java.io.ByteArrayOutputStream()
          input.transferTo(output)
          output.toString(StandardCharsets.UTF_8)
        }
        .getOrElse(fail(s"Missing zip entry: $name"))
    finally input.close()

  private def marksForText(paragraph: RichTextParagraph, text: String): Set[InlineMark] =
    paragraph.runs
      .find(_.text.contains(text))
      .map(_.style.marks)
      .getOrElse(Set.empty)

  private def singleParagraph(document: RichTextDocument): RichTextParagraph =
    document.paragraphs match
      case paragraph :: Nil => paragraph
      case other            => fail(s"Expected one paragraph, got ${other.size}")
