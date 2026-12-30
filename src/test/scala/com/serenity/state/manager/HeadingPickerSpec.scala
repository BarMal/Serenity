package com.serenity.state.manager

import com.serenity.command.{CommandIntent, CommandRegistry, NavigationCommands, NavigationIntent}
import com.serenity.config.HotkeyConfig
import com.serenity.lsp.config.LanguageId
import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.ui.widget.Loadable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S2: Go to Heading lists the focused document's headings, indented by level as the outline shows them, and
  * picking one jumps to its line.
  */
class HeadingPickerSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def withMarkdown(text: String): (AppState, BufferId) =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val fresh              = Buffer.fromString(bufferId, text)
    val buffer             = fresh.copy(document = fresh.document.copy(language = Some(LanguageId.Markdown)))
    val updated =
      opened.copy(persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, buffer)))
    (EditorState.focusBuffer(EditorState.rebalancePanes(updated, Some(bufferId)), bufferId), bufferId)

  private def picker(state: AppState): ListPicker =
    (state.runtime.modalStack.map(_.modal).collect { case Modal.ListPicker(picker) => picker } ++
      state.runtime.uiSurfaces.map(_.content).collect {
        case SurfaceContent.ModalWorkflow(Modal.ListPicker(p)) => p
      }).headOption
      .getOrElse(fail("expected a picker"))

  private def choices(picker: ListPicker): List[ListChoice] =
    picker.items match
      case Loadable.Ready(list) => list.items.toList
      case other                => fail(s"expected choices, got $other")

  private val book =
    """# Part One
      |
      |## Arrival
      |
      |Body.
      |
      |### Night
      |
      |## Morning""".stripMargin

  "Go to Heading" should "list the document's headings in order, indented by level, with their lines and word counts" in {
    val (state, _) = withMarkdown(book)

    val listed = choices(picker(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))))

    listed.map(_.label) shouldBe List("Part One", "  Arrival", "    Night", "  Morning")
    listed.map(_.detail) shouldBe List(
      Some("line 1 · 1 word"),
      Some("line 3 · 1 word"),
      Some("line 7 · 0 words"),
      Some("line 9 · 0 words")
    )
  }

  it should "jump to a heading's line when it is picked" in {
    val (state, bufferId) = withMarkdown(book)

    val listed = choices(picker(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))))

    listed.map(_.action) shouldBe List(0, 2, 6, 8).map(NavigationCommands.goToBufferLine(bufferId, _))
  }

  it should "let the writer narrow the list by typing" in {
    val (state, _) = withMarkdown(book)

    picker(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))).query should not be empty
  }

  it should "leave out bookmarks and placeholders, which are not headings" in {
    val (state, bufferId) = withMarkdown(book)
    val bookmarked = state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.updatedWith(bufferId)(
          _.map(buffer => buffer.copy(annotations = buffer.annotations.copy(bookmarks = List(CursorPosition(4, 0)))))
        )
      )
    )

    choices(picker(HeadingPicker.withPickerOpened(bookmarked).getOrElse(fail("expected a picker"))))
      .map(_.label.trim) shouldBe List("Part One", "Arrival", "Night", "Morning")
  }

  it should "say so when the document has no headings" in {
    val (state, _) = withMarkdown("Just prose, no headings.")

    picker(HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))).items shouldBe
      Loadable.Empty(HeadingPicker.NoHeadings)
  }

  it should "open nothing when no document has focus" in {
    HeadingPicker.withPickerOpened(
      AppState.initial.copy(persisted = AppState.initial.persisted.copy(focus = Focus.Surface(SurfaceId("x"))))
    ) shouldBe None
  }

  "The command" should "be offered as Go to Heading, on Ctrl+Shift+O and Cmd+Shift+O" in {
    val command = CommandRegistry.withToggleUI.findCommand("go-to-heading").getOrElse(fail("missing go-to-heading"))
    command.intent shouldBe CommandIntent.Navigation(NavigationIntent.OpenHeadingPicker)
    command.label shouldBe "Go to Heading"

    def keys(osName: String) =
      HotkeyConfig.defaultCommandBindingsFor(osName).getOrElse("go-to-heading", Nil).map(_.render)
    keys("Linux") shouldBe List("ctrl+shift+o")
    keys("Mac OS X") shouldBe List("meta+shift+o")
    List("Linux", "Mac OS X").foreach(os => HotkeyConfig.validate(HotkeyConfig.forOs(os)) shouldBe Right(()))
  }
