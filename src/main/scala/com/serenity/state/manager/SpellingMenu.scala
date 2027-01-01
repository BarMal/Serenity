package com.serenity.state.manager

import com.serenity.command.SpellingCommands
import com.serenity.config.ContextMenuContents
import com.serenity.spellcheck.Misspelling
import com.serenity.state.models.{ContextMenuAction, ContextMenuItem}

/** What a menu offers for one misspelled word: the best suggestions to replace it with, then what to do about it. The
  * short menu keeps further suggestions, and the ways to ignore the word, in submenus.
  */
private[manager] object SpellingMenu:

  val MaxSuggestions: Int = 5

  val MaxShortSuggestions: Int = 3

  def items(found: Misspelling, suggestions: List[String], contents: ContextMenuContents): List[ContextMenuItem] =
    val replacements = suggestions.zipWithIndex.map((suggestion, index) => replacing(found, suggestion, index))
    contents match
      case ContextMenuContents.Full =>
        val shown = replacements.take(MaxSuggestions)
        shown ++ (adding(found, startsGroup = shown.nonEmpty) :: ignoring(found))
      case ContextMenuContents.Short =>
        val (shown, further) = replacements.splitAt(MaxShortSuggestions)
        shown ++
          Option.when(further.nonEmpty)(submenu("spell-more", "More Suggestions", further)) ++
          List(adding(found, startsGroup = shown.nonEmpty), submenu("spell-ignore", "Ignore", ignoring(found)))

  private def submenu(id: String, label: String, items: List[ContextMenuItem]): ContextMenuItem =
    ContextMenuItem(id, label, ContextMenuAction.Open(items))

  private def replacing(found: Misspelling, suggestion: String, index: Int): ContextMenuItem =
    ContextMenuItem.running(
      s"spell-replace-$index",
      suggestion,
      SpellingCommands.replace(found.line, found.start, found.end, found.word, suggestion)
    )

  private def adding(found: Misspelling, startsGroup: Boolean): ContextMenuItem =
    ContextMenuItem.running(
      "spell-add-to-dictionary",
      s"Add “${found.word}” to Dictionary",
      SpellingCommands.addToDictionary(found.word),
      startsGroup
    )

  private def ignoring(found: Misspelling): List[ContextMenuItem] =
    List(
      ContextMenuItem.running(
        "spell-ignore-once",
        "Ignore Once",
        SpellingCommands.ignoreOnce(found.line, found.start, found.end, found.word)
      ),
      ContextMenuItem.running("spell-ignore-everywhere", "Ignore All", SpellingCommands.ignoreEverywhere(found.word))
    )
