package com.serenity.ui.skia

import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.atomic.AtomicReference

import scala.jdk.CollectionConverters.*
import scala.util.Using

import org.jetbrains.skia.Typeface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The bundled fonts are read one file at a time, when a face of that file is first asked for: reading all fourteen
  * cost a launch 50 ms before its first frame, which needs two or three of them (#2422).
  */
class BundledFacesSpec extends AnyFlatSpec with Matchers:

  private val styles = List((false, false), (true, false), (false, true), (true, true))

  /** A loader that reads the real files, records each read, and hands back one face per file however often asked. */
  final private class RecordingLoader(failing: Set[String] = Set.empty):
    private val readLog = new AtomicReference(List.empty[String])
    private val cache = BundledFaces.Fonts.map(font => font.resource -> BundledFaces.readResource(font.resource)).toMap

    val load: String => Option[Typeface] = resource =>
      readLog.updateAndGet(resource :: _)
      if failing.contains(resource) then None else cache.getOrElse(resource, None)

    def reads: List[String] = readLog.get.reverse

  private def bundledFiles: Set[String] =
    Using.resource(Files.list(Paths.get("src", "main", "resources", "fonts"))) { stream =>
      stream.iterator.asScala
        .map((path: Path) => path.getFileName.toString)
        .filter(name => name.endsWith(".ttf") || name.endsWith(".otf"))
        .map("/fonts/" + _)
        .toSet
    }

  /** The choice made when every file was read first: the family's face in the exact style, else its first face. */
  private def chosenFromEveryFile(faces: List[Typeface], family: String, bold: Boolean, italic: Boolean) =
    val nameInFile = BundledFaces.Fonts.find(_.family.equalsIgnoreCase(family)).fold(family)(_.nameInFile)
    val sameFamily = faces.filter(_.getFamilyName.equalsIgnoreCase(nameInFile))
    sameFamily.find(face => face.isBold == bold && face.isItalic == italic).orElse(sameFamily.headOption)

  "The bundled font table" should "name every bundled file" in {
    BundledFaces.Fonts.map(_.resource).toSet shouldBe bundledFiles
  }

  it should "describe each file as the face it holds" in
    BundledFaces.Fonts.foreach { font =>
      val face = BundledFaces.readResource(font.resource)
      withClue(s"${font.resource}: ") {
        face.map(_.getFamilyName.toLowerCase) shouldBe Some(font.nameInFile.toLowerCase)
        face.map(_.isBold) shouldBe Some(font.bold)
        face.map(FaceSlant.of) shouldBe Some(font.italic)
      }
    }

  "Bundled faces" should "read only the file of the face asked for" in {
    val loader = RecordingLoader()
    val faces  = BundledFaces(BundledFaces.Fonts, loader.load)

    faces.faceOf("Noto Sans", bold = false, italic = false) shouldBe defined
    loader.reads shouldBe List("/fonts/NotoSans-Regular.ttf")

    faces.faceOf("noto sans", bold = true, italic = false) shouldBe defined
    faces.faceOf("Noto Sans", bold = false, italic = false) shouldBe defined
    loader.reads shouldBe List("/fonts/NotoSans-Regular.ttf", "/fonts/NotoSans-Bold.ttf")
  }

  it should "read nothing to answer whether a family is bundled, beyond one file of it" in {
    val loader = RecordingLoader()
    val faces  = BundledFaces(BundledFaces.Fonts, loader.load)

    faces.carries("Courier Prime") shouldBe true
    faces.carries("Not A Bundled Family") shouldBe false
    loader.reads shouldBe List("/fonts/CourierPrime-Regular.ttf")
  }

  it should "choose the face that reading every file would have chosen, for every family and style" in {
    val loader   = RecordingLoader()
    val faces    = BundledFaces(BundledFaces.Fonts, loader.load)
    val families = BundledFaces.Fonts.map(_.family).distinct :+ "Not A Bundled Family"
    for
      family         <- families
      (bold, italic) <- styles
    do
      withClue(s"$family bold=$bold italic=$italic: ") {
        val chosen   = faces.faceOf(family, bold, italic)
        val expected = chosenFromEveryFile(faces.all, family, bold, italic)
        chosen.isDefined shouldBe expected.isDefined
        chosen.zip(expected).foreach((face, reference) => face should be theSameInstanceAs reference)
      }
  }

  it should "skip a file that cannot be read, as reading every file did" in {
    val loader = RecordingLoader(failing = Set("/fonts/NotoSans-Bold.ttf"))
    val faces  = BundledFaces(BundledFaces.Fonts, loader.load)

    val chosen = faces.faceOf("Noto Sans", bold = true, italic = false)
    chosen shouldBe chosenFromEveryFile(faces.all, "Noto Sans", bold = true, italic = false)
    chosen.map(_.isBold) shouldBe Some(false)
    faces.all.size shouldBe BundledFaces.Fonts.size - 1
  }
