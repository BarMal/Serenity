package com.serenity

import cats.effect.unsafe.implicits.global
import com.serenity.command.{CommandIntent, CommandRegistry, RichTextIntent}
import com.serenity.config.AppConfig
import com.serenity.keystroke.events.InsertChar
import com.serenity.richtext.{InlineMark, ParagraphAlignment, ParagraphRole}
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.{BufferId, CursorPosition, EditingState, Selection}
import com.serenity.testkit.EditingStateFixtures
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

extension (buffer: com.serenity.state.models.Buffer)

  private def withEditing(
    f: com.serenity.state.models.EditingState => com.serenity.state.models.EditingState
  ): com.serenity.state.models.Buffer =
    buffer.copy(editing = f(buffer.editing))

class RichTextFormatCommandSpec extends AnyFlatSpec with Matchers with StateManagerTestSupport:

  private def createStateManager(): StateManager =
    val stateManager = createStateManager("RichTextFormatCommandSpec", initialConfig = AppConfig.default)
    // Rich-text formatting belongs to prose mode.
    stateManager.updateState(TestAppModes.prose).unsafeRunSync()
    stateManager

  private def selectedStateManager(text: String, selection: Selection): (StateManager, BufferId) =
    val stateManager = createStateManager()
    val bufferId     = stateManager.createBuffer(text, None).unsafeRunSync()
    stateManager.setBufferForPane(com.serenity.state.models.PaneId(0), bufferId).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted
                .buffers(bufferId)
                .withEditing(_ => EditingStateFixtures(selection = Some(selection), cursors = List(selection.focus)))
            )
          )
        )
      }
      .unsafeRunSync()
    (stateManager, bufferId)

  "Rich text format commands" should "be registered in the command runner" in {
    val registry = CommandRegistry.withToggleUI

    registry.findCommand("bold").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(InlineMark.Bold))
    )
    registry.findCommand("italic").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(InlineMark.Italic))
    )
    registry.findCommand("underline").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(InlineMark.Underline))
    )
    registry.findCommand("heading-1").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Heading(1)))
    )
    registry.findCommand("paragraph-body").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Body))
    )
    registry.findCommand("paragraph-drop-cap").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.dropCap()))
    )
    registry.findCommand("align-center").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(ParagraphAlignment.Center))
    )
  }

  it should "apply bold to the active selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(com.serenity.state.models.CursorPosition(0, 6), com.serenity.state.models.CursorPosition(0, 10))
      )
    val command = CommandRegistry.withToggleUI.findCommand("bold").getOrElse(fail("missing bold"))

    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.isDirty shouldBe true
    buffer.richText.richTextDocument
      .flatMap(_.paragraphs.headOption)
      .flatMap(_.runs.find(_.text == "beta"))
      .map(_.style.marks) shouldBe Some(Set(InlineMark.Bold))
  }

  it should "use plain formatting for text that replaces a newly formatted selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(CursorPosition(0, 6), CursorPosition(0, 10))
      )
    val command = CommandRegistry.withToggleUI.findCommand("bold").getOrElse(fail("missing bold"))

    stateManager.executeCommand(command).unsafeRunSync()
    stateManager.applyEvent(InsertChar('X')).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.content.collect() shouldBe "alpha X"
    buffer.richText.richTextDocument.flatMap(_.paragraphs.headOption).map(_.runs) shouldBe Some(
      List(com.serenity.richtext.RichTextRun("alpha X"))
    )
  }

  it should "apply a toggled mark at the cursor to subsequently entered text" in {
    val stateManager = createStateManager()
    val bufferId     = stateManager.createBuffer("alpha", None).unsafeRunSync()
    stateManager.setBufferForPane(com.serenity.state.models.PaneId(0), bufferId).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted.buffers(bufferId).withEditing(_ => EditingState(List(CursorPosition(0, 5))))
            )
          )
        )
      }
      .unsafeRunSync()
    val command = CommandRegistry.withToggleUI.findCommand("italic").getOrElse(fail("missing italic"))

    stateManager.executeCommand(command).unsafeRunSync()
    stateManager.applyEvent(InsertChar('X')).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.content.collect() shouldBe "alphaX"
    buffer.richText.richTextDocument
      .flatMap(_.paragraphs.headOption)
      .flatMap(_.runs.find(_.text == "X"))
      .map(_.style.marks) shouldBe Some(Set(InlineMark.Italic))
  }

  it should "toggle bold off when the active selection is already bold" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(com.serenity.state.models.CursorPosition(0, 6), com.serenity.state.models.CursorPosition(0, 10))
      )
    val command = CommandRegistry.withToggleUI.findCommand("bold").getOrElse(fail("missing bold"))

    stateManager.executeCommand(command).unsafeRunSync()
    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.richText.richTextDocument.map(_.plainText) shouldBe Some("alpha beta")
    buffer.richText.richTextDocument
      .flatMap(_.paragraphs.headOption)
      .map(_.runs) shouldBe Some(List(com.serenity.richtext.RichTextRun("alpha beta")))
  }

  it should "apply heading roles to the active cursor paragraph" in {
    val stateManager = createStateManager()
    val bufferId     = stateManager.createBuffer("Chapter One\nBody", None).unsafeRunSync()
    stateManager.setBufferForPane(com.serenity.state.models.PaneId(0), bufferId).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted
                .buffers(bufferId)
                .withEditing(_ => EditingState(List(com.serenity.state.models.CursorPosition(0, 3))))
            )
          )
        )
      }
      .unsafeRunSync()
    val command = CommandRegistry.withToggleUI.findCommand("heading-1").getOrElse(fail("missing heading-1"))

    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.isDirty shouldBe true
    buffer.richText.richTextDocument.map(_.paragraphs.map(_.role)) shouldBe Some(
      List(ParagraphRole.Heading(1), ParagraphRole.Body)
    )
  }

  it should "register a shadow command that toggles the shadow mark" in {
    CommandRegistry.withToggleUI.findCommand("shadow").map(_.intent) shouldBe Some(
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(InlineMark.Shadow))
    )
  }

  it should "apply shadow to the active selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(com.serenity.state.models.CursorPosition(0, 6), com.serenity.state.models.CursorPosition(0, 10))
      )
    val command = CommandRegistry.withToggleUI.findCommand("shadow").getOrElse(fail("missing shadow"))

    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.richText.richTextDocument
      .flatMap(_.paragraphs.headOption)
      .flatMap(_.runs.find(_.text == "beta"))
      .map(_.style.marks) shouldBe Some(Set(InlineMark.Shadow))
  }

  it should "apply the drop cap role to the active cursor paragraph" in {
    val stateManager = createStateManager()
    val bufferId     = stateManager.createBuffer("Chapter One\nBody", None).unsafeRunSync()
    stateManager.setBufferForPane(com.serenity.state.models.PaneId(0), bufferId).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted
                .buffers(bufferId)
                .withEditing(_ => EditingState(List(com.serenity.state.models.CursorPosition(0, 3))))
            )
          )
        )
      }
      .unsafeRunSync()
    val command =
      CommandRegistry.withToggleUI.findCommand("paragraph-drop-cap").getOrElse(fail("missing paragraph-drop-cap"))

    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.isDirty shouldBe true
    buffer.richText.richTextDocument.map(_.paragraphs.map(_.role)) shouldBe Some(
      List(ParagraphRole.DropCap(ParagraphRole.DefaultDropCapLines), ParagraphRole.Body)
    )
  }

  it should "apply paragraph alignment across the active selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "Lead\nCentered\nTail",
        Selection(com.serenity.state.models.CursorPosition(1, 0), com.serenity.state.models.CursorPosition(2, 2))
      )
    val command = CommandRegistry.withToggleUI.findCommand("align-center").getOrElse(fail("missing align-center"))

    stateManager.executeCommand(command).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.isDirty shouldBe true
    buffer.richText.richTextDocument.map(_.paragraphs.map(_.alignment)) shouldBe Some(
      List(ParagraphAlignment.Left, ParagraphAlignment.Center, ParagraphAlignment.Center)
    )
  }

  it should "apply rich text font family, size, and colour to the active selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(com.serenity.state.models.CursorPosition(0, 6), com.serenity.state.models.CursorPosition(0, 10))
      )

    stateManager
      .executeCommand(
        com.serenity.command.Command.typed(
          "rich-text-font-family",
          "Set selection font family.",
          CommandIntent.RichText(RichTextIntent.SetRichTextFontFamily("Serif"))
        )
      )
      .unsafeRunSync()
    stateManager
      .executeCommand(
        com.serenity.command.Command.typed(
          "rich-text-font-size",
          "Set selection font size.",
          CommandIntent.RichText(RichTextIntent.SetRichTextFontSize(18.0f))
        )
      )
      .unsafeRunSync()
    stateManager
      .executeCommand(
        com.serenity.command.Command.typed(
          "rich-text-color",
          "Set selection colour.",
          CommandIntent.RichText(RichTextIntent.SetRichTextColor("#336699"))
        )
      )
      .unsafeRunSync()

    val betaStyle = stateManager.getCurrentState
      .unsafeRunSync()
      .persisted
      .buffers(bufferId)
      .richText
      .richTextDocument
      .flatMap(_.paragraphs.headOption)
      .flatMap(_.runs.find(_.text == "beta"))
      .map(_.style)

    betaStyle.flatMap(_.fontFamily) shouldBe Some("Serif")
    betaStyle.flatMap(_.fontSize) shouldBe Some(18.0f)
    betaStyle.flatMap(_.color) shouldBe Some("#336699")
  }

  it should "use plain formatting when editing after formatting a selection" in {
    val (stateManager, bufferId) =
      selectedStateManager(
        "alpha beta",
        Selection(CursorPosition(0, 6), CursorPosition(0, 10))
      )
    val italicCommand = CommandRegistry.withToggleUI.findCommand("italic").getOrElse(fail("missing italic"))

    stateManager.executeCommand(italicCommand).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted
                .buffers(bufferId)
                .withEditing(_ => EditingState(List(CursorPosition(0, 8))))
            )
          )
        )
      }
      .unsafeRunSync()
    stateManager.applyEvent(InsertChar('X')).unsafeRunSync()

    val buffer = stateManager.getCurrentState.unsafeRunSync().persisted.buffers(bufferId)
    buffer.document.content.collect() shouldBe "alpha beXta"
    buffer.richText.richTextDocument.map(_.plainText) shouldBe Some("alpha beXta")
    buffer.richText.richTextDocument.flatMap(_.paragraphs.headOption).map(_.runs) shouldBe Some(
      List(
        com.serenity.richtext.RichTextRun("alpha "),
        com.serenity.richtext.RichTextRun("be", com.serenity.richtext.RichTextStyle(Set(InlineMark.Italic))),
        com.serenity.richtext.RichTextRun("X"),
        com.serenity.richtext.RichTextRun("ta", com.serenity.richtext.RichTextStyle(Set(InlineMark.Italic)))
      )
    )
  }

  it should "make formatted rich text headings available to document navigation" in {
    val stateManager = createStateManager()
    val bufferId     = stateManager.createBuffer("Chapter One\nBody", None).unsafeRunSync()
    stateManager.setBufferForPane(com.serenity.state.models.PaneId(0), bufferId).unsafeRunSync()
    stateManager
      .updateState { state =>
        state.copy(persisted =
          state.persisted.copy(
            buffers = state.persisted.buffers.updated(
              bufferId,
              state.persisted
                .buffers(bufferId)
                .withEditing(_ => EditingState(List(com.serenity.state.models.CursorPosition(0, 0))))
            )
          )
        )
      }
      .unsafeRunSync()

    stateManager
      .executeCommand(CommandRegistry.withToggleUI.findCommand("heading-1").getOrElse(fail("missing heading-1")))
      .unsafeRunSync()
    stateManager
      .executeCommand(
        CommandRegistry.withToggleUI.findCommand("toggle-outline-panel").getOrElse(fail("missing toggle-outline-panel"))
      )
      .unsafeRunSync()

    val outlineSymbols = stateManager.getCurrentState.unsafeRunSync().pinnedSurfaces.collectFirst {
      case com.serenity.state.models.UiSurface(
            _,
            com.serenity.state.models.SurfaceContent.Outline(symbols, _, _, _),
            _,
            _
          ) =>
        symbols
    }

    outlineSymbols.map(_.map(_.name)) shouldBe Some(List("Chapter One"))
  }
