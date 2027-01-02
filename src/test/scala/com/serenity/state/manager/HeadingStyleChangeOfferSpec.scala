package com.serenity.state.manager

import com.serenity.command.{CommandIntent, RichTextIntent}
import com.serenity.config.{HeadingStyleChangeMode, HeadingsConfig}
import com.serenity.richtext.*
import com.serenity.rope.Balance
import com.serenity.state.models.*
import com.serenity.state.reducers.{AppEffect, NoticeReducer, RichTextReducer}
import com.serenity.testkit.EditingStateFixtures
import com.serenity.ui.theme.{HeadingColour, Theme}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** After a heading style changes, the headings of the active document that keep a different value of that property of
  * their own are offered a reformat; with `headings.on_style_change` the offer can be answered once for all.
  */
class HeadingStyleChangeOfferSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)
  private val paneId   = PaneId(0)

  /** Harness's accent, which an H1 set to the accent colour is painted in. */
  private val accentHex = "#f2c94c"

  private def heading(text: String, level: Int, colour: Option[String] = None, own: Option[ParagraphAlignment] = None) =
    RichTextParagraph(List(RichTextRun(text, RichTextStyle(color = colour))), own, ParagraphRole.Heading(level))

  private def stateWith(
    paragraphs: List[RichTextParagraph],
    headings: HeadingsConfig,
    mode: HeadingStyleChangeMode = HeadingStyleChangeMode.Ask,
    selection: Option[Selection] = None
  ): AppState =
    val document = RichTextDocument(paragraphs)
    val plain    = Buffer.fromString(bufferId, document.plainText)
    val buffer = plain.copy(
      editing = EditingStateFixtures(cursors = List(CursorPosition(0, 0)), selection = selection),
      richText = plain.richText.withSyncedDocument(Some(document), plain.document.contentVersion)
    )
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = com.serenity.ui.layout.Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId)
        ),
        theme = Theme.default,
        config = AppState.initial.persisted.config.withHeadingsConfig(headings.copy(onStyleChange = mode))
      )
    )

  private val accentH1  = HeadingsConfig().withLevel(1)(_.copy(colour = Some(HeadingColour.Accent)))
  private val centredH1 = HeadingsConfig().withLevel(1)(_.copy(align = Some(ParagraphAlignment.Center)))

  private def noticeText(state: AppState): List[String] = NoticeReducer.visible(state).map(_.message)

  private def offer(state: AppState, change: HeadingStyleChange) =
    HeadingStyleChangeOffer.afterChange(state, change, nowNanos = 0L)

  "A heading style change" should "be read as the one property and level it changed" in {
    HeadingStyleChangeOffer.changeBetween(HeadingsConfig(), accentH1) shouldBe
      Some(HeadingStyleChange(Some(1), HeadingProperty.Colour))
    HeadingStyleChangeOffer.changeBetween(HeadingsConfig(), HeadingsConfig(colour = Some(HeadingColour.Muted))) shouldBe
      Some(HeadingStyleChange(None, HeadingProperty.Colour))
    HeadingStyleChangeOffer.changeBetween(HeadingsConfig(), centredH1) shouldBe
      Some(HeadingStyleChange(Some(1), HeadingProperty.Alignment))
  }

  it should "not be read from a change no heading can carry of its own" in {
    val ruled = HeadingsConfig().withLevel(1)(_.copy(rule = Some(true), spaceAfter = Some(1.0f)))

    HeadingStyleChangeOffer.changeBetween(HeadingsConfig(), ruled) shouldBe None
  }

  "The offer" should "count only the level's headings whose own value differs from the new style" in {
    val state = stateWith(
      List(
        heading("Red", 1, colour = Some("#ff0000")),
        heading("Accent already", 1, colour = Some(accentHex)),
        heading("Plain", 1),
        heading("Red sub", 2, colour = Some("#ff0000"))
      ),
      accentH1
    )

    val offered = offer(state, HeadingStyleChange(Some(1), HeadingProperty.Colour)).state

    noticeText(offered) shouldBe List("1 of 3 Heading 1s keeps its own colour.")
  }

  it should "not ask when every own value already matches the new style" in {
    val state = stateWith(List(heading("Accent already", 1, colour = Some(accentHex)), heading("Plain", 1)), accentH1)

    val offered = offer(state, HeadingStyleChange(Some(1), HeadingProperty.Colour)).state

    noticeText(offered) shouldBe empty
  }

  it should "count own alignments that differ from the new one" in {
    val state = stateWith(
      List(
        heading("Left", 1, own = Some(ParagraphAlignment.Left)),
        heading("Right", 1, own = Some(ParagraphAlignment.Right)),
        heading("Centred", 1, own = Some(ParagraphAlignment.Center)),
        heading("Follows", 1)
      ),
      centredH1
    )

    val offered = offer(state, HeadingStyleChange(Some(1), HeadingProperty.Alignment)).state

    noticeText(offered) shouldBe List("2 of 4 Heading 1s keep their own alignment.")
  }

  it should "count every level after the colour of all headings changes" in {
    val state = stateWith(
      List(
        heading("One", 1, colour = Some("#ff0000")),
        heading("Two", 2, colour = Some("#00ff00")),
        heading("Three", 3)
      ),
      HeadingsConfig(colour = Some(HeadingColour.Accent))
    )

    val offered = offer(state, HeadingStyleChange(None, HeadingProperty.Colour)).state

    noticeText(offered) shouldBe List("2 of 3 headings keep their own colour.")
  }

  it should "count only the selection's headings when there is a selection" in {
    val state = stateWith(
      List(heading("Red", 1, colour = Some("#ff0000")), heading("Blue", 1, colour = Some("#0000ff"))),
      accentH1,
      selection = Some(Selection(CursorPosition(0, 0), CursorPosition(0, 3)))
    )

    val offered = offer(state, HeadingStyleChange(Some(1), HeadingProperty.Colour)).state

    noticeText(offered) shouldBe List("1 of 1 Heading 1 keeps its own colour.")
  }

  it should "apply without asking when the setting says apply" in {
    val state = stateWith(
      List(heading("Red", 1, colour = Some("#ff0000")), heading("Accent already", 1, colour = Some(accentHex))),
      accentH1,
      mode = HeadingStyleChangeMode.Apply
    )

    val applied = offer(state, HeadingStyleChange(Some(1), HeadingProperty.Colour))

    applied.effects.collect { case AppEffect.ExecuteCommand(command) => command.intent } shouldBe List(
      CommandIntent.RichText(
        RichTextIntent.ReformatHeadingProperties(bufferId, None, Some(Set(1)), Set(HeadingProperty.Colour))
      )
    )
    noticeText(applied.state) shouldBe List("Applied the new colour to 1 Heading 1.")
  }

  it should "do nothing when the setting says never" in {
    val state =
      stateWith(List(heading("Red", 1, colour = Some("#ff0000"))), accentH1, mode = HeadingStyleChangeMode.Never)

    offer(state, HeadingStyleChange(Some(1), HeadingProperty.Colour)).state shouldBe state
  }

  "Applying the change" should "clear the property from every heading of the level in scope, equal values included" in {
    val state = stateWith(
      List(
        heading("Red", 1, colour = Some("#ff0000")),
        heading("Accent already", 1, colour = Some(accentHex)),
        heading("Red sub", 2, colour = Some("#ff0000"))
      ),
      accentH1
    )
    val intent = RichTextIntent.ReformatHeadingProperties(bufferId, None, Some(Set(1)), Set(HeadingProperty.Colour))

    val reduced = RichTextReducer.reduce(intent, state).state

    reduced.persisted
      .buffers(bufferId)
      .richText
      .richTextDocument
      .map(_.paragraphs.map(_.runs.flatMap(_.style.color))) shouldBe
      Some(List(Nil, Nil, List("#ff0000")))
  }

  it should "name a mark in writers' words" in {
    val italicHeading = RichTextParagraph(
      List(RichTextRun("Slanted", RichTextStyle(marks = Set(InlineMark.Italic)))),
      role = ParagraphRole.Heading(1)
    )
    val upright = HeadingsConfig().withLevel(1)(_.copy(italic = Some(false)))

    noticeText(
      offer(stateWith(List(italicHeading), upright), HeadingStyleChange(Some(1), HeadingProperty.Italic)).state
    ) shouldBe
      List("1 of 1 Heading 1 keeps its own italic.")
  }
