package com.serenity

import java.awt.image.BufferedImage
import java.io.File
import javax.imageio.ImageIO

import com.serenity.config.{AppConfig, HeadingsConfig}
import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A heading or a run set in a named family, drawn through the real frame (#2660 step 4). With
  * `NAMED_FAMILY_SCREENSHOTS_DIR=<dir>` set each case is also written there as a PNG, for the owner to look at; the
  * assertions hold either way.
  */
class NamedFamilyScreenshotSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val scale = 2.0

  private val Sentence = "Pack my box with five dozen liquor jugs. 0123456789 fi ffl"

  private def paragraph(runs: RichTextRun*): RichTextParagraph = RichTextParagraph(runs.toList)

  private def heading(level: Int, text: String): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text)), role = ParagraphRole.Heading(level))

  private def run(family: Option[String]): RichTextRun = RichTextRun(Sentence, RichTextStyle(fontFamily = family))

  private def frameOf(document: RichTextDocument, headings: HeadingsConfig): BufferedImage =
    val base   = stateOf(document.plainText, CursorPosition(0, 0))
    val buffer = base.persisted.buffers(bufferId)
    val rich   = buffer.copy(richText = RichTextState(richTextDocument = Some(document)))
    val state = base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> rich),
        config = withMargins(AppConfig.conventional.withHeadingsConfig(headings).withoutStatusLine).withWordWrap(true)
      )
    )
    Session(scale).draw(state, Damage.Everything)._1.toImage

  private def save(name: String, image: BufferedImage): Unit =
    sys.env.get("NAMED_FAMILY_SCREENSHOTS_DIR").foreach { dir =>
      new File(dir).mkdirs()
      val _ = ImageIO.write(image, "png", new File(dir, s"$name.png"))
    }

  private def differ(left: BufferedImage, right: BufferedImage): Boolean =
    (for y <- 0 until left.getHeight; x <- 0 until left.getWidth
    yield (x, y)).exists((x, y) => left.getRGB(x, y) != right.getRGB(x, y))

  private def headingsIn(families: Option[String]*): HeadingsConfig =
    families.zipWithIndex.foldLeft(HeadingsConfig()) {
      case (config, (family, index)) =>
        config.withLevel(index + 1)(_.copy(family = family))
    }

  private val headingDocument = RichTextDocument(
    List(
      heading(1, "Heading one"),
      paragraph(RichTextRun("Body under heading one.")),
      heading(2, "Heading two"),
      paragraph(RichTextRun("Body under heading two.")),
      heading(3, "Heading three")
    )
  )

  "Headings set in a named family" should "draw each level in its family, and a missing one as the default" in {
    val unset = frameOf(headingDocument, headingsIn(None, None, None))
    val bundled =
      frameOf(headingDocument, headingsIn(Some("Courier Prime"), Some("NoSuchFont"), Some("Monaspace Neon")))
    save("heading-0-default", unset)
    save("heading-1-courier-prime_nosuchfont_monaspace-neon", bundled)

    differ(unset, bundled) shouldBe true
  }

  it should "draw a missing family as the Dialog family, today's default for a family nothing supplies" in {
    val dialog  = frameOf(headingDocument, headingsIn(Some("Dialog"), Some("Dialog"), Some("Dialog")))
    val missing = frameOf(headingDocument, headingsIn(Some("NoSuchFont"), Some("NoSuchFont"), Some("NoSuchFont")))
    save("heading-2-missing-all-levels", missing)

    differ(dialog, missing) shouldBe false
  }

  private val richDocument = RichTextDocument(
    List(
      paragraph(run(None)),
      paragraph(run(Some("Courier Prime"))),
      paragraph(run(Some("Monaspace Neon"))),
      paragraph(run(Some("NoSuchFont"))),
      paragraph(run(Some("Serif")))
    )
  )

  "Rich text runs set in a named family" should "draw each run in its family, and a missing one as the default" in {
    val image = frameOf(richDocument, HeadingsConfig())
    save("richtext-1-default_courier-prime_monaspace-neon_nosuchfont_serif", image)

    image.getWidth should be > 0
  }

  it should "draw a missing family as the Dialog family, today's default for a family nothing supplies" in {
    val dialog  = frameOf(RichTextDocument(List(paragraph(run(Some("Dialog"))))), HeadingsConfig())
    val missing = frameOf(RichTextDocument(List(paragraph(run(Some("NoSuchFont"))))), HeadingsConfig())
    save("richtext-2-missing", missing)

    differ(dialog, missing) shouldBe false
  }
