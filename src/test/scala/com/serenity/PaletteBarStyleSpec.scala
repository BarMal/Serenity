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
import com.serenity.config.{AppConfig, ConfigFileFormat, ConfigRegistry, PaletteStyle}
import com.serenity.keystroke.events.*
import com.serenity.rope.Balance
import com.serenity.session.SessionId
import com.serenity.state.models.*
import com.serenity.state.reducers.ModalEventReducer
import com.serenity.ui.layout.*
import com.serenity.ui.widget.{Loadable, TextField}
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `ui.palette.style = bar`: the palette is its query row alone. What Enter would run shows after the caret -- the rest
  * of a label the query starts, or a muted arrow and the label when it matched elsewhere -- and Up and Down move it
  * through the matches. With nothing matched, a muted "No matches" says so. The bar always completes inline, whatever
  * `ui.palette.inline_completion` says, and that setting's row says why it cannot be changed.
  */
class PaletteBarStyleSpec extends AnyFlatSpec with Matchers:

  given Balance                   = Balance.default
  given registry: CommandRegistry = CommandRegistry.default

  private def command(name: String): Command =
    Command.typed(name, name, CommandIntent.Session(SessionIntent.OpenNamedSession(SessionId(name))))

  private val lineNumbers = ListChoice("Toggle Line Numbers", None, command("toggle-line-numbers"))
  private val statusLine  = ListChoice("Toggle Status Line", None, command("toggle-status-line"))
  private val goToLine    = ListChoice("Go to Line", None, command("goto-line"))
  private val refused     = ListChoice("Close Tab", None, command("close-tab"), disabledReason = Some("No tab"))
  private val all         = Vector(lineNumbers, statusLine, goToLine, refused)

  private def bar(query: String, choices: Vector[ListChoice] = all, counting: Boolean = false): ListPicker =
    val open = ListPicker(
      "Commands",
      Loadable.Loading(),
      query = Some(TextField.of(query)),
      source = Some(PickerSource.Fixed(choices)),
      inlineCompletion = true,
      bar = true,
      countResults = counting,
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

  private def reduced(p: ListPicker, events: Event*): ReducerResultTrail =
    val start = ReducerResultTrail(stateWith(p), Nil)
    events.foldLeft(start) { (trail, event) =>
      val result = ModalEventReducer.reduce(ModalType.ListPicker, event, trail.state)
      ReducerResultTrail(result.state, trail.effects ++ result.effects)
    }

  final private case class ReducerResultTrail(state: AppState, effects: List[com.serenity.state.reducers.AppEffect])

  private def after(p: ListPicker, events: Event*): ListPicker =
    reduced(p, events*).state.modalSurface
      .map(_.content)
      .collect { case SurfaceContent.ModalWorkflow(Modal.ListPicker(open)) => open }
      .getOrElse(fail("the picker closed"))

  private def boxes(p: ListPicker, width: Int = 60): List[SurfacePaintBox] =
    ModalSurfaceComposition
      .forModal(Modal.ListPicker(p), LayoutRect(0, 0, width, 14), 1)
      .getOrElse(fail("expected a composition"))
      .paintBoxes

  private def queryBox(p: ListPicker, width: Int = 60): SurfacePaintBox =
    boxes(p, width).find(_.kind == SurfacePaintKind.TextInput).getOrElse(fail("no query box"))

  private def ghost(p: ListPicker): Option[QueryGhost] = queryBox(p).ghost

  "The bar" should "show the rest of the label the query starts, as the list style's completion does" in {
    ghost(bar("tog")) shouldBe Some(QueryGhost.Rest("gle Line Numbers"))
  }

  it should "show an arrow and the whole label when the highlighted choice matched other than at its start" in {
    ghost(bar("line")) shouldBe Some(QueryGhost.Elsewhere("Toggle Line Numbers"))
  }

  private def trailingBox(p: ListPicker, width: Int = 60): Option[SurfacePaintBox] =
    boxes(p, width).find(box => box.kind == SurfacePaintKind.Text && box.rect.y == queryBox(p, width).rect.y)

  it should "say there are no matches at the row's right end, where the count goes, with nothing after the caret" in {
    val none   = bar("zzz")
    val notice = trailingBox(none).getOrElse(fail("no notice"))

    ghost(none) shouldBe None
    notice.segments.map(seg => (seg.text, seg.tone)) shouldBe List((ListPicker.NoMatches, OverlayTone.Muted))
    (queryBox(none).rect.x + queryBox(none).rect.width) should be < notice.rect.x
  }

  it should "say so in the same words whatever its source calls an empty result" in {
    val commandsEmpty = bar("zzz").copy(items = Loadable.Empty(CommandPicker.NoMatches))

    trailingBox(commandsEmpty).map(_.segments.map(_.text)) shouldBe Some(List("No matches"))
  }

  it should "show what Enter would run with an empty query, and nothing when Enter would run nothing" in {
    ghost(bar("")) shouldBe Some(QueryGhost.Elsewhere("Toggle Line Numbers"))
    ghost(bar("", Vector(refused))) shouldBe None
    ghost(bar("close")) shouldBe None
  }

  it should "show nothing after a query that already is the highlighted label" in {
    ghost(bar("go to line")) shouldBe None
  }

  it should "show nothing while the caret is not at the end of the query" in {
    ghost(after(bar("line"), MoveLeft)) shouldBe None
  }

  "Up and Down" should "move what the bar shows through the matches, wrapping" in {
    ghost(after(bar("tog"), MoveDown)) shouldBe Some(QueryGhost.Rest("gle Status Line"))
    ghost(after(bar("tog"), MoveDown, MoveDown)) shouldBe Some(QueryGhost.Rest("gle Line Numbers"))
    ghost(after(bar("tog"), MoveUp)) shouldBe Some(QueryGhost.Rest("gle Status Line"))
  }

  "Enter" should "run the choice the bar shows" in {
    val trail = reduced(bar("line"), MoveDown, Enter)

    trail.effects.collect { case com.serenity.state.reducers.AppEffect.ExecuteCommand(run) => run } shouldBe
      List(statusLine.action)
  }

  "The bar's layout" should "be its query row alone: no title, no choices and no key hints" in {
    val shown = boxes(bar("tog"))

    shown.flatMap(_.text) should not contain "Commands"
    shown.flatMap(_.text).exists(_.contains("Toggle Status Line")) shouldBe false
    shown.flatMap(_.text).exists(_.contains("Enter run")) shouldBe false
    shown.count(_.kind == SurfacePaintKind.TextInput) shouldBe 1
  }

  private def countBox(p: ListPicker, width: Int): Option[SurfacePaintBox] =
    boxes(p, width).find(box => box.kind == SurfacePaintKind.Text && box.segments.exists(_.text.endsWith("results")))

  it should "keep the result count at the row's right end, the field and what it shows stopping short of it" in {
    val counting = bar("line", counting = true)
    val count    = countBox(counting, 60).getOrElse(fail("no count"))
    val query    = queryBox(counting, 60)

    query.ghost shouldBe Some(QueryGhost.Elsewhere("Toggle Line Numbers"))
    (query.rect.x + query.rect.width) should be < count.rect.x
  }

  it should "drop the count before cutting the label it would crowd, keeping a cell clear at the right" in {
    val counting = bar("line", counting = true)
    val inRow    = queryBox(bar("line"), 30)
    val query    = queryBox(counting, 30)

    countBox(counting, 30) shouldBe None
    query.ghost shouldBe Some(QueryGhost.Elsewhere("Toggle Line Numbers"))
    query.rect.x shouldBe inRow.rect.x
    query.rect.width shouldBe inRow.rect.width - 1
  }

  it should "be one row tall inside its frame, with a row more for a refusal" in {
    val wrap = ModalWrap.ofContent(60, TextMeasure.Cells)
    val tall = ListPickerComposition.frameHeight(bar("tog"), wrap)

    tall shouldBe 2 * com.serenity.ui.layout.SurfaceFrameLayout.DefaultBorderCells + 1
    ListPickerComposition.frameHeight(bar("tog").copy(message = Some("No tab")), wrap) shouldBe tall + 1
  }

  "ui.palette.style" should "be list by default" in {
    AppConfig.conventional.surfaceConfig.paletteStyle shouldBe PaletteStyle.List
  }

  it should "be a registered setting that reads back from the config file" in {
    val barred = AppConfig.conventional.withPaletteStyle(PaletteStyle.Bar)
    val field  = ConfigRegistry.fields.find(_.key == "ui.palette.style").getOrElse(fail("not registered"))
    val parsed = ConfigFactory.parseString(ConfigFileFormat.render(barred))

    field.readValue(AppConfig.conventional, parsed.getValue(field.key)).map(_.surfaceConfig.paletteStyle) shouldBe
      Some(PaletteStyle.Bar)
  }

  it should "reach the command picker from its runner, turning inline completion on without changing the setting" in {
    val barred = AppConfig.conventional.withPaletteStyle(PaletteStyle.Bar)
    val runner = CommandRunner.empty.activate(registry, barred)
    val opened = CommandPicker.opened(runner, registry)

    barred.surfaceConfig.paletteInlineCompletion shouldBe false
    runner.inlineCompletion shouldBe true
    opened.bar shouldBe true
    opened.inlineCompletion shouldBe true
  }

  it should "give back the user's own inline completion when switched back to list" in {
    val barred = CommandRunner.empty.activate(registry, AppConfig.conventional.withPaletteStyle(PaletteStyle.Bar))
    val listed = CommandPicker.searched(
      CommandPicker.opened(barred, registry),
      barred.updateInputItems(AppConfig.conventional),
      registry
    )

    listed.bar shouldBe false
    listed.inlineCompletion shouldBe false
  }

  "The settings tree" should "offer the style under Interface Layout" in {
    val item = interfaceLayoutOption(AppConfig.conventional, "palette-style")

    item.options.map(_.label) shouldBe List("List", "Bar")
    item.options.map(_.intent) should contain(
      CommandIntent.Settings(SettingsIntent.InterfaceChrome(InterfaceChromeIntent.SetPaletteStyle(PaletteStyle.Bar)))
    )
  }

  it should "grey the inline completion row while the bar is on, saying why, and keep the user's own value on it" in {
    val barred =
      interfaceLayoutOption(AppConfig.conventional.withPaletteStyle(PaletteStyle.Bar), "palette-inline-completion")
    val listed = interfaceLayoutOption(AppConfig.conventional, "palette-inline-completion")
    val ownOff = listed.selectedOption

    barred.disabledReason shouldBe Some("The bar style always completes inline")
    barred.selectedOption shouldBe ownOff
    barred.selectedIntent shouldBe None
    listed.disabledReason shouldBe None
  }

  it should "offer only the keys that do something while the greyed row is selected" in {
    val runner = CommandRunner.empty
      .activate(registry, AppConfig.conventional.withPaletteStyle(PaletteStyle.Bar))
      .openSettingsAt("settings-interface-layout", Some("palette-inline-completion"), "palette inline completion")
    val hints = SurfaceContentResolver
      .resolve(
        SurfaceContent.CommandPalette(runner),
        LayoutRect(0, 0, 90, 12),
        SurfaceRenderMode.Floating,
        showKeyHints = true
      )
      .keyHintRow
      .map(_.plainText)

    hints shouldBe Some("↑↓ move • Esc back")
  }

  private def interfaceLayoutOption(config: AppConfig, id: String): CommandSurfaceItem.OptionItem =
    CommandRunner.empty
      .activate(registry, config)
      .submenuItems("settings-interface-layout")
      .collectFirst { case option: CommandSurfaceItem.OptionItem if option.id == id => option }
      .getOrElse(fail(s"no $id option"))
