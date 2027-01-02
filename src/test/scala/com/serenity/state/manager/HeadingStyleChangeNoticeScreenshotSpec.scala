package com.serenity.state.manager

import java.io.File

import com.serenity.PersistedFrameFixture
import com.serenity.config.{AppConfig, HeadingsConfig}
import com.serenity.richtext.{
  HeadingProperty,
  ParagraphRole,
  RichTextDocument,
  RichTextParagraph,
  RichTextRun,
  RichTextStyle
}
import com.serenity.state.models.*
import com.serenity.state.reducers.NoticeReducer
import com.serenity.testkit.{ArgbPixels, PngEvidence}
import com.serenity.ui.theme.HeadingColour
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The heading style change offer drawn through the real frame. With `HEADING_OFFER_SCREENSHOTS_DIR=<dir>` set the
  * frame is also written there as a PNG, for the owner to look at; the assertions hold either way.
  */
class HeadingStyleChangeNoticeScreenshotSpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val scale = 2.0

  private def heading(text: String, colour: Option[String]): RichTextParagraph =
    RichTextParagraph(List(RichTextRun(text, RichTextStyle(color = colour))), role = ParagraphRole.Heading(1))

  private val document = RichTextDocument(
    List(
      heading("Chapter One", Some("#ff0000")),
      RichTextParagraph(List(RichTextRun("It was a bright cold day in April."))),
      heading("Chapter Two", Some("#3366ff")),
      RichTextParagraph(List(RichTextRun("The clocks were striking thirteen."))),
      heading("Chapter Three", None),
      RichTextParagraph(List(RichTextRun("Nobody noticed.")))
    )
  )

  private val accentH1 = HeadingsConfig().withLevel(1)(_.copy(colour = Some(HeadingColour.Accent)))

  private def stateWith(headings: HeadingsConfig): AppState =
    val base   = stateOf(document.plainText, CursorPosition(0, 0))
    val buffer = base.persisted.buffers(bufferId)
    val rich =
      buffer.copy(richText = buffer.richText.withSyncedDocument(Some(document), buffer.document.contentVersion))
    base.copy(persisted =
      base.persisted.copy(
        buffers = Map(bufferId -> rich),
        config = withMargins(AppConfig.conventional.withHeadingsConfig(headings).withoutStatusLine).withWordWrap(true)
      )
    )

  private def save(name: String, image: ArgbPixels): Unit =
    sys.env.get("HEADING_OFFER_SCREENSHOTS_DIR").foreach { dir =>
      new File(dir).mkdirs()
      PngEvidence.write(new File(dir, s"$name.png").toPath, image)
    }

  "The offer after a heading colour change" should "be drawn as a notice with its actions" in {
    val changed = stateWith(accentH1)
    val offered = HeadingStyleChangeOffer
      .afterChange(changed, HeadingStyleChange(Some(1), HeadingProperty.Colour), nowNanos = 0L)
      .state

    NoticeReducer.visible(offered).map(_.message) shouldBe List("2 of 3 Heading 1s keep their own colour.")
    val (without, _) = Session(scale).draw(changed, Damage.Everything)
    val (frame, _)   = Session(scale).draw(offered, Damage.Everything)
    save("heading-style-change-offer", frame.pixels)

    differingPixels(without, frame) should not be empty
  }

  it should "offer to apply to the whole document when it counted a selection" in {
    val changed = stateWith(accentH1)
    val buffer  = changed.persisted.buffers(bufferId)
    val selected = changed.copy(persisted =
      changed.persisted.copy(buffers =
        changed.persisted.buffers.updated(
          bufferId,
          buffer.copy(editing =
            com.serenity.testkit.EditingStateFixtures(
              cursors = List(CursorPosition(2, 11)),
              selection = Some(Selection(CursorPosition(0, 0), CursorPosition(2, 11)))
            )
          )
        )
      )
    )
    val offered = HeadingStyleChangeOffer
      .afterChange(selected, HeadingStyleChange(Some(1), HeadingProperty.Colour), nowNanos = 0L)
      .state

    NoticeReducer.visible(offered).flatMap(_.prompt).map(_.actions) shouldBe List(
      List("Apply This Change", "Apply to Whole Document", "Match All Heading Styles", "Keep As Is", "Don't Ask Again")
    )
    val (frame, _) = Session(scale).draw(offered, Damage.Everything)
    save("heading-style-change-offer-selection", frame.pixels)
  }
