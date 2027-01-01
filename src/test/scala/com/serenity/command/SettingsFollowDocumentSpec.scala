package com.serenity.command

import com.serenity.config.{AppConfig, AppMode}
import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.{BufferKind, EditingContext, Focus, PaneId, Shell}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Typography settings follow the focused document as well as the workspace's mode: a rich-text or Markdown document is
  * drawn in the Text Font whatever the mode, so its font settings are there to change, and a code file's Code Font is
  * there in a prose workspace. What belongs to the mode alone, such as code tooling, still follows the mode.
  */
class SettingsFollowDocumentSpec extends AnyFlatSpec with Matchers:

  given registry: CommandRegistry = CommandRegistry.default

  private def runner(mode: AppMode, document: Option[BufferKind]): CommandRunner =
    val context = CommandRunnerContext(editingContext =
      Some(EditingContext(mode, document, Shell.Gui, Focus.EditorPane(PaneId(0))))
    )
    CommandRunner.empty.activate(registry, AppConfig.conventional.withAppMode(mode), context = context)

  private def groupIds(items: List[CommandSurfaceItem]): List[String] =
    items.flatMap {
      case group: CommandSurfaceItem.GroupItem => group.id :: groupIds(group.children)
      case _                                   => Nil
    }

  private def shownGroups(mode: AppMode, document: Option[BufferKind]): List[String] =
    groupIds(runner(mode, document).openSettings.settingsSurfaceItems)

  "A rich-text document in a code workspace" should "show the Prose Font settings, Text Font included" in {
    shownGroups(AppMode.Code, Some(BufferKind.RichText)) should contain allOf ("settings-prose-font", "text-font")
  }

  it should "find them by name" in {
    val found = runner(AppMode.Code, Some(BufferKind.RichText)).openSettings.updateSettingsSearch("prose font")

    found.settingsSurfaceItems.headOption.map(_.id) shouldBe Some("settings-prose-font")
  }

  "A Markdown document in a code workspace" should "show the Prose Font settings too" in {
    shownGroups(AppMode.Code, Some(BufferKind.Markdown)) should contain("settings-prose-font")
  }

  "A code file in a prose workspace" should "show the Code Font settings" in {
    shownGroups(AppMode.Prose, Some(BufferKind.Code(LanguageId.Scala))) should contain("settings-code-font")
  }

  "A code file in a code workspace" should "still leave the Prose Font settings out" in {
    shownGroups(AppMode.Code, Some(BufferKind.Code(LanguageId.Scala))) should not contain "settings-prose-font"
  }

  "A plain-text document" should "follow the workspace's mode, as prose commands do" in {
    shownGroups(AppMode.Code, Some(BufferKind.PlainText)) should not contain "settings-prose-font"
    shownGroups(AppMode.Prose, Some(BufferKind.PlainText)) should contain("settings-prose-font")
  }

  "The Rich Text settings" should "follow a rich-text document, not a Markdown one" in {
    shownGroups(AppMode.Code, Some(BufferKind.RichText)) should contain("settings-rich-text")
    shownGroups(AppMode.Code, Some(BufferKind.Markdown)) should not contain "settings-rich-text"
  }
