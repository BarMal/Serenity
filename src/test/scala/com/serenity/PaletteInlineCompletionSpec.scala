package com.serenity

import com.serenity.command.{
  Command,
  CommandIntent,
  CommandPicker,
  CommandRegistry,
  CommandRunner,
  CommandSurfaceItem,
  InterfaceChromeIntent,
  SessionIntent,
  SettingsIntent
}
import com.serenity.config.AppConfigOps.*
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry}
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.session.SessionId
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalEventReducer
import com.serenity.ui.layout.*
import com.serenity.ui.widget.TextField
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `ui.palette.inline_completion` (off unless turned on): while the caret ends the query and the highlighted choice's
  * label starts with it, the rest of that label shows after the caret as muted ghost text. Tab, or Right at the end,
  * takes it into the query in the label's own casing; without a ghost both keys do what they always did.
  */
class PaletteInlineCompletionSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  private def command(name: String): Command =
    Command.typed(name, name, CommandIntent.Session(SessionIntent.OpenNamedSession(SessionId(name))))

  private val lineNumbers = ListChoice("Toggle Line Numbers", None, command("toggle-line-numbers"))
  private val statusLine  = ListChoice("Toggle Status Line", None, command("toggle-status-line"))
  private val goToLine    = ListChoice("Go to Line", None, command("goto-line"))
  private val settingHit  = ListChoice("Toggle Settings Path", None, command("open-settings-at:x"), completable = false)
  private val all         = Vector(lineNumbers, statusLine, goToLine, settingHit)

  private def picker(query: String, completing: Boolean = true): ListPicker =
    val open = ListPicker(
      "Commands",
      com.serenity.ui.widget.Loadable.Loading(),
      query = Some(TextField.of(query)),
      source = Some(PickerSource.Fixed(all)),
      inlineCompletion = completing,
      footer = Some(KeyHintVocabulary.browse("run", "close"))
    )
    ListPickerSearch.refreshed(open, AppState.initial)

  private def stateWith(p: ListPicker): AppState =
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(focus = Focus.Surface(SurfaceId("picker"))),
      runtime = AppState.initial.runtime.copy(
        uiSurfaces = List(
          UiSurface(
            SurfaceId("picker"),
            SurfaceContent.ModalWorkflow(Modal.ListPicker(p)),
            SurfacePresentation.Floating(None, SurfacePlacement.BelowCursor)
          )
        )
      )
    )

  private def after(p: ListPicker, events: Event*): ListPicker =
    events
      .foldLeft(stateWith(p))((state, event) => ModalEventReducer.reduce(ModalType.ListPicker, event, state).state)
      .modalSurface
      .map(_.content)
      .collect { case SurfaceContent.ModalWorkflow(Modal.ListPicker(open)) => open }
      .getOrElse(fail("the picker closed"))

  private def boxes(p: ListPicker, width: Double = 60): List[SurfacePaintBox] =
    ModalSurfaceComposition
      .forModal(Modal.ListPicker(p), LayoutRect(0, 0, width.toInt, 14), 1)
      .getOrElse(fail("expected a composition"))
      .paintBoxes

  private def queryBox(p: ListPicker, width: Double = 60): SurfacePaintBox =
    boxes(p, width).find(_.kind == SurfacePaintKind.TextInput).getOrElse(fail("no query box"))

  private def ghost(p: ListPicker, width: Double = 60): Option[QueryGhost] = queryBox(p, width).ghost

  "A completing picker" should "complete the query to the highlighted choice's label when that label starts with it" in {
    picker("tog").completion shouldBe Some("Toggle Line Numbers")
  }

  it should "match the start of the label ignoring case" in {
    picker("TOG").completion shouldBe Some("Toggle Line Numbers")
  }

  it should "follow the highlight, and complete nothing on a choice whose label does not start with the query" in {
    after(picker("tog"), MoveDown).completion shouldBe Some("Toggle Status Line")
    after(picker("line"), MoveDown).completion shouldBe None
  }

  it should "complete nothing unless the caret ends the query with nothing selected" in {
    after(picker("tog"), MoveLeft).completion shouldBe None
    picker("tog").copy(query = Some(TextField("tog", 3, Some(0)))).completion shouldBe None
  }

  it should "complete nothing with an empty query, an exact label, a choice that cannot complete, or the setting off" in {
    picker("").completion shouldBe None
    picker("Go to Line").completion shouldBe None
    after(picker("toggle s"), MoveDown).selectedChoice shouldBe Some(settingHit)
    after(picker("toggle s"), MoveDown).completion shouldBe None
    picker("tog", completing = false).completion shouldBe None
  }

  it should "complete nothing on a choice Enter would refuse" in {
    val refused = ListChoice("Close Tab", None, command("close-tab"), disabledReason = Some("No tab"))
    val open = ListPicker(
      "Commands",
      com.serenity.ui.widget.Loadable.Loading(),
      query = Some(TextField.of("clo")),
      source = Some(PickerSource.Fixed(Vector(refused))),
      inlineCompletion = true
    )

    ListPickerSearch.refreshed(open, AppState.initial).completion shouldBe None
  }

  "Tab" should "take the completion into the query, in the label's own casing" in {
    val taken = after(picker("TOG"), TabKey)

    taken.query shouldBe Some(TextField.of("Toggle Line Numbers"))
    taken.selectedChoice shouldBe Some(lineNumbers)
  }

  it should "move the highlight as before when nothing is completed" in {
    after(picker("line"), TabKey).selectedChoice shouldBe Some(statusLine)
    after(picker("line"), TabKey).queryText shouldBe "line"
  }

  "Right" should "take the completion with the caret at the end of the query" in {
    after(picker("go"), MoveRight).queryText shouldBe "Go to Line"
  }

  it should "move the caret as before when nothing is completed" in {
    after(picker("tog", completing = false), MoveLeft, MoveRight).query shouldBe Some(TextField("tog", 3))
  }

  "The query row" should "carry the rest of the completed label, to be drawn after what was typed" in {
    val query = queryBox(picker("tog"))

    query.ghost shouldBe Some(QueryGhost.Rest("gle Line Numbers"))
    query.text shouldBe Some("tog")
    query.cursorOffset shouldBe Some(3)
  }

  it should "carry no completion when nothing is completed" in {
    ghost(picker("line")) shouldBe None
    ghost(picker("tog", completing = false)) shouldBe None
  }

  it should "keep the result count in its place, the field and its completion stopping short of it" in {
    val counting = picker("tog").copy(countResults = true)
    val count = boxes(counting, 30)
      .find(box => box.kind == SurfacePaintKind.Text && box.segments.exists(_.text.endsWith("results")))
      .getOrElse(fail("no count"))
    val query = queryBox(counting, 30)

    query.ghost shouldBe Some(QueryGhost.Rest("gle Line Numbers"))
    (query.rect.x + query.rect.width) should be < count.rect.x
  }

  "The key hints" should "offer Tab to complete only while a ghost shows" in {
    def hints(p: ListPicker): List[String] = boxes(p).flatMap(_.text).filter(_.contains("Enter run"))

    hints(picker("tog")).exists(_.contains("Tab complete")) shouldBe true
    hints(picker("line")).exists(_.contains("Tab complete")) shouldBe false
  }

  "ui.palette.inline_completion" should "be off by default" in {
    AppConfig.conventional.surfaceConfig.paletteInlineCompletion shouldBe false
  }

  it should "be a registered setting that reads back from the config file" in {
    val on     = AppConfig.conventional.withPaletteInlineCompletion(true)
    val field  = ConfigRegistry.fields.find(_.key == "ui.palette.inline_completion").getOrElse(fail("not registered"))
    val parsed = ConfigFactory.parseString(ConfigFileFormat.render(on))

    field
      .readValue(AppConfig.conventional, parsed.getValue(field.key))
      .map(_.surfaceConfig.paletteInlineCompletion) shouldBe
      Some(true)
  }

  it should "reach the command picker from its runner, on every search" in {
    val runner = CommandRunner.empty.activate(registry, AppConfig.conventional.withPaletteInlineCompletion(true))
    val opened = CommandPicker.opened(runner, registry)

    runner.inlineCompletion shouldBe true
    opened.inlineCompletion shouldBe true
    CommandPicker.searched(opened, runner.updateInputItems(AppConfig.conventional), registry).inlineCompletion shouldBe
      false
  }

  it should "leave a command picker's settings hits uncompletable" in {
    val runner = CommandRunner.empty.activate(registry, AppConfig.conventional.withPaletteInlineCompletion(true))
    val hits = CommandPicker
      .choices(runner, registry, "save")
      .filter(_.action.name.startsWith("open-settings-at:"))

    hits should not be empty
    hits.forall(!_.completable) shouldBe true
  }

  "The settings tree" should "offer the switch under Interface Layout" in {
    val item = CommandRunner.empty
      .activate(registry, AppConfig.conventional)
      .submenuItems("settings-interface-layout")
      .collectFirst { case option: CommandSurfaceItem.OptionItem if option.id == "palette-inline-completion" => option }
      .getOrElse(fail("no palette-inline-completion option"))

    item.options.map(_.intent) should contain(
      CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteInlineCompletion(true)))
    )
  }
