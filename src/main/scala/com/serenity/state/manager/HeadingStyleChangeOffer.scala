package com.serenity.state.manager

import com.serenity.command.{Command, CommandCategory, CommandIntent, RichTextIntent, SettingsIntent}
import com.serenity.config.{HeadingLevelConfig, HeadingStyleChangeMode, HeadingsConfig}
import com.serenity.richtext.{
  HeadingProperty,
  HeadingReformat,
  ParagraphRole,
  RichTextDocument,
  RichTextPosition,
  RichTextRange
}
import com.serenity.state.models.{AppState, Buffer, BufferKind, EditingContext, Notice, NoticeLevel}
import com.serenity.state.reducers.{AppEffect, NoticeReducer, ReducerResult}
import com.serenity.ui.theme.HeadingStyleDivergence

/** A heading style that changed: one property, of one level or, for the colour of every heading, of all of them. */
final case class HeadingStyleChange(level: Option[Int], property: HeadingProperty):
  def levels: Option[Set[Int]] = level.map(Set(_))

/** After a heading style changes in the app, offers to free the headings of the active document that keep a different
  * value of that property of their own, so the change reaches them; `headings.on_style_change` can answer for good.
  */
private[manager] object HeadingStyleChangeOffer:

  private val levelProperties: List[(HeadingProperty, HeadingLevelConfig => Option[?])] = List(
    HeadingProperty.Size      -> (_.size),
    HeadingProperty.Bold      -> (_.bold),
    HeadingProperty.Italic    -> (_.italic),
    HeadingProperty.Family    -> (_.family),
    HeadingProperty.Colour    -> (_.colour),
    HeadingProperty.Alignment -> (_.align),
    HeadingProperty.Underline -> (_.underline)
  )

  /** The change from `before` to `after`, when it is one a heading can carry a value of its own against. */
  def changeBetween(before: HeadingsConfig, after: HeadingsConfig): Option[HeadingStyleChange] =
    val global =
      Option.when(before.colour != after.colour)(HeadingStyleChange(None, HeadingProperty.Colour)).toList
    val perLevel = before.levels.zip(after.levels).zipWithIndex.toList.flatMap {
      case ((was, now), index) =>
        levelProperties.collect {
          case (property, value) if value(was) != value(now) => HeadingStyleChange(Some(index + 1), property)
        }
    }
    global ++ perLevel match
      case only :: Nil => Some(only)
      case _           => None

  def afterChange(state: AppState, change: HeadingStyleChange, nowNanos: Long): ReducerResult =
    val mode = state.persisted.config.headingsConfig.onStyleChange
    val offer =
      for
        _        <- Option.when(mode != HeadingStyleChangeMode.Never)(())
        buffer   <- state.activeBuffer.filter(EditingContext.bufferKind(_) == BufferKind.RichText)
        document <- buffer.richText.richTextDocument.filter(_ => buffer.richTextInSync)
        scope                = selectionScope(buffer)
        (inScope, differing) = counts(state, document, scope, change)
        if differing > 0
      yield
        if mode == HeadingStyleChangeMode.Apply then
          ReducerResult(
            NoticeReducer.shown(state, Notice(NoticeLevel.Info, applied(change, differing)), nowNanos),
            List(AppEffect.ExecuteCommand(applyChange(buffer, scope, change)))
          )
        else
          ReducerResult(
            NoticeReducer.asked(
              state,
              NoticeLevel.Info,
              keeping(change, inScope, differing),
              choices(buffer, scope, change),
              nowNanos
            )
          )
    offer.getOrElse(ReducerResult(state))

  private def selectionScope(buffer: Buffer): Option[RichTextRange] =
    buffer.primarySelection.filter(selection => selection.start != selection.end).map { selection =>
      RichTextRange(
        RichTextPosition(selection.start.line, selection.start.column),
        RichTextPosition(selection.end.line, selection.end.column)
      )
    }

  /** The headings of the changed level in scope, and how many of them keep a value the change does not reach. */
  private def counts(
    state: AppState,
    document: RichTextDocument,
    scope: Option[RichTextRange],
    change: HeadingStyleChange
  ): (Int, Int) =
    val (first, last) = scope.fold((0, document.paragraphs.size - 1)) { range =>
      val normalized = range.normalized
      (normalized.start.paragraphIndex, normalized.end.paragraphIndex)
    }
    val settings   = state.effectiveHeadingSettings
    val bodyFamily = state.persisted.config.editorConfig.fontConfig.textFontFamily
    val headings = document.paragraphs.zipWithIndex.collect {
      case (paragraph, index) if index >= first && index <= last =>
        paragraph.role match
          case ParagraphRole.Heading(level) if change.level.forall(_ == level) && !paragraph.isOpaqueBlock =>
            Some(level -> HeadingReformat.ownValues(paragraph))
          case _ => None
    }.flatten
    val differing = headings.count((level, own) =>
      HeadingStyleDivergence.differs(own, level, change.property, settings, state.persisted.theme, bodyFamily)
    )
    (headings.size, differing)

  private def choices(
    buffer: Buffer,
    scope: Option[RichTextRange],
    change: HeadingStyleChange
  ): List[(String, Option[Command])] =
    List("Apply This Change" -> Some(applyChange(buffer, scope, change))) ++
      scope.map(_ => "Apply to Whole Document" -> Some(applyChange(buffer, None, change))).toList ++
      List(
        "Match All Heading Styles" -> Some(
          reformat(RichTextIntent.ReformatHeadingProperties(buffer.id, scope, None, HeadingProperty.all))
        ),
        "Keep As Is"      -> None,
        "Don't Ask Again" -> Some(stopAsking)
      )

  private def applyChange(buffer: Buffer, scope: Option[RichTextRange], change: HeadingStyleChange): Command =
    reformat(RichTextIntent.ReformatHeadingProperties(buffer.id, scope, change.levels, Set(change.property)))

  private def reformat(intent: RichTextIntent): Command =
    Command.typed(
      "reformat-heading-style-change",
      "Free the headings of the values a heading style change does not reach",
      CommandIntent.RichText(intent),
      CommandCategory.Edit,
      label = "Reformat Headings"
    )

  private val stopAsking: Command =
    Command.typed(
      "heading-style-change-never",
      "Stop offering to reformat headings after a heading style changes",
      CommandIntent.Settings(SettingsIntent.Registered("headings.on_style_change", "never")),
      CommandCategory.Edit,
      label = "Don't Ask Again"
    )

  private def propertyWord(property: HeadingProperty): String =
    property match
      case HeadingProperty.Size      => "size"
      case HeadingProperty.Family    => "font"
      case HeadingProperty.Colour    => "colour"
      case HeadingProperty.Bold      => "bold"
      case HeadingProperty.Italic    => "italic"
      case HeadingProperty.Underline => "underline"
      case HeadingProperty.Alignment => "alignment"

  private def headingNoun(change: HeadingStyleChange, count: Int): String =
    change.level.fold(if count == 1 then "heading" else "headings")(level =>
      if count == 1 then s"Heading $level" else s"Heading ${level}s"
    )

  private def keeping(change: HeadingStyleChange, inScope: Int, differing: Int): String =
    val verb = if differing == 1 then "keeps its" else "keep their"
    s"$differing of $inScope ${headingNoun(change, inScope)} $verb own ${propertyWord(change.property)}."

  private def applied(change: HeadingStyleChange, differing: Int): String =
    s"Applied the new ${propertyWord(change.property)} to $differing ${headingNoun(change, differing)}."
