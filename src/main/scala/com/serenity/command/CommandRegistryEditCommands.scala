package com.serenity.command

import com.serenity.richtext.{ParagraphAlignment, ParagraphRole}

/** Text editing and rich-text formatting commands. Split out of `CommandRegistry.defaultCommands` to keep both under
  * the architecture size targets -- see that method's doc.
  */
private[command] object CommandRegistryEditCommands:

  private[command] def editCommands: List[Command] = List(
    Command.typed(
      "find",
      "Find text in the current file.",
      CommandIntent.Edit(EditIntent.FindInCurrentFile),
      CommandCategory.Edit,
      label = "Find"
    ),
    Command.typed(
      "find-all",
      "Show every match for text in the current file.",
      CommandIntent.Edit(EditIntent.FindAllInCurrentFile),
      CommandCategory.Edit,
      label = "Find All"
    ),
    Command.typed(
      "replace",
      "Find and replace text in the current file.",
      CommandIntent.Edit(EditIntent.ReplaceInCurrentFile),
      CommandCategory.Edit,
      label = "Replace"
    ),
    Command.typed(
      "replace-all",
      "Replace every match in the current file or active selection.",
      CommandIntent.Edit(EditIntent.ReplaceAllInCurrentFile),
      CommandCategory.Edit,
      label = "Replace All"
    ),
    Command.typed(
      "copy",
      "Copy the active selection or current line.",
      CommandIntent.Edit(EditIntent.Copy),
      CommandCategory.Edit,
      label = "Copy"
    ),
    Command.typed(
      "cut",
      "Cut the active selection or current line.",
      CommandIntent.Edit(EditIntent.Cut),
      CommandCategory.Edit,
      label = "Cut"
    ),
    Command.typed(
      "paste",
      "Paste clipboard text at the cursor.",
      CommandIntent.Edit(EditIntent.Paste),
      CommandCategory.Edit,
      label = "Paste"
    ),
    ClipboardHistoryCommands.choose,
    Command.typed(
      "cut-to-darlings",
      "Cut the active selection to Darlings instead of deleting it outright.",
      CommandIntent.Darlings(DarlingIntent.CutToDarlings),
      CommandCategory.Edit,
      label = "Cut to Darlings"
    ),
    Command.typed(
      "restore-darling",
      "Restore the most recently cut Darling at the cursor.",
      CommandIntent.Darlings(DarlingIntent.RestoreDarling),
      CommandCategory.Edit,
      label = "Restore Darling"
    ),
    Command.typed(
      "select-all",
      "Select all text in the current file.",
      CommandIntent.Edit(EditIntent.SelectAll),
      CommandCategory.Edit,
      label = "Select All"
    ),
    Command.typed(
      "undo",
      "Undo the most recent edit.",
      CommandIntent.Edit(EditIntent.Undo),
      CommandCategory.Edit,
      label = "Undo"
    ),
    Command.typed(
      "redo",
      "Redo the most recently undone edit.",
      CommandIntent.Edit(EditIntent.Redo),
      CommandCategory.Edit,
      label = "Redo"
    ),
    Command.typed(
      "bold",
      "Toggle bold formatting on the active selection.",
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(com.serenity.richtext.InlineMark.Bold)),
      CommandCategory.Edit,
      label = "Bold"
    )
  )

  private[command] def commentCommands: List[Command] = List(
    Command.typed(
      "toggle-line-comment",
      "Comment or uncomment the selected lines with the language's line comment.",
      CommandIntent.Edit(EditIntent.ToggleLineComment),
      CommandCategory.Edit,
      label = "Toggle Line Comment"
    ),
    Command.typed(
      "toggle-block-comment",
      "Wrap or unwrap the selection in the language's block comment.",
      CommandIntent.Edit(EditIntent.ToggleBlockComment),
      CommandCategory.Edit,
      label = "Toggle Block Comment"
    )
  )

  private[command] def richTextCommands: List[Command] = List(
    RichTextCommands.convertToRichText(andThen = None),
    Command.typed(
      "italic",
      "Toggle italic formatting on the active selection.",
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(com.serenity.richtext.InlineMark.Italic)),
      CommandCategory.Edit,
      label = "Italic"
    ),
    Command.typed(
      "underline",
      "Toggle underline formatting on the active selection.",
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(com.serenity.richtext.InlineMark.Underline)),
      CommandCategory.Edit,
      label = "Underline"
    ),
    Command.typed(
      "shadow",
      "Toggle shadow formatting on the active selection.",
      CommandIntent.RichText(RichTextIntent.ToggleRichTextMark(com.serenity.richtext.InlineMark.Shadow)),
      CommandCategory.Edit,
      label = "Shadow"
    ),
    // Named "text size" rather than "font size" deliberately: CommandRegistrySpec reserves the "increase-font-size"/
    // "decrease-font-size" names (removed as redundant *global* typography toggles), and keeping "font" out of these
    // selection-scoped commands avoids disrupting the "font" settings-search ranking. Presentation is minimal pending
    // the command-palette refactor.
    Command.typed(
      "increase-text-size",
      "Enlarge the selected text.",
      CommandIntent.RichText(RichTextIntent.AdjustRichTextFontSize(2.0f)),
      CommandCategory.Edit,
      label = "Increase Text Size"
    ),
    Command.typed(
      "decrease-text-size",
      "Shrink the selected text.",
      CommandIntent.RichText(RichTextIntent.AdjustRichTextFontSize(-2.0f)),
      CommandCategory.Edit,
      label = "Decrease Text Size"
    ),
    Command.typed(
      "paragraph-body",
      "Set the active paragraph to body text.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Body)),
      CommandCategory.Edit,
      label = "Body Text"
    ),
    Command.typed(
      "heading-1",
      "Set the active paragraph to heading level 1.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Heading(1))),
      CommandCategory.Edit,
      label = "Heading 1"
    ),
    Command.typed(
      "heading-2",
      "Set the active paragraph to heading level 2.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Heading(2))),
      CommandCategory.Edit,
      label = "Heading 2"
    ),
    Command.typed(
      "heading-3",
      "Set the active paragraph to heading level 3.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.Heading(3))),
      CommandCategory.Edit,
      label = "Heading 3"
    ),
    Command.typed(
      "paragraph-drop-cap",
      "Set the active paragraph to start with a multi-line drop cap.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphRole(ParagraphRole.dropCap())),
      CommandCategory.Edit,
      label = "Drop Cap"
    ),
    Command.typed(
      "align-left",
      "Align the active paragraph to the left.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(ParagraphAlignment.Left)),
      CommandCategory.Edit,
      label = "Align Left"
    ),
    Command.typed(
      "align-center",
      "Center the active paragraph.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(ParagraphAlignment.Center)),
      CommandCategory.Edit,
      label = "Align Center"
    ),
    Command.typed(
      "align-right",
      "Align the active paragraph to the right.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(ParagraphAlignment.Right)),
      CommandCategory.Edit,
      label = "Align Right"
    ),
    Command.typed(
      "align-justify",
      "Justify the active paragraph.",
      CommandIntent.RichText(RichTextIntent.SetRichTextParagraphAlignment(ParagraphAlignment.Justify)),
      CommandCategory.Edit,
      label = "Justify"
    ),
    Command.typed(
      "reformat-headings",
      "Remove the formatting and alignment headings carry of their own, in the selection or the whole document, so they take the heading styles.",
      CommandIntent.RichText(RichTextIntent.ReformatHeadings),
      CommandCategory.Edit,
      label = "Reformat Headings to Current Styles"
    )
  )

  private[command] def occurrenceCommands: List[Command] = List(
    Command.typed(
      "select-next-occurrence",
      "Select the text under the caret, then add the next match of the selected text as another cursor.",
      CommandIntent.Edit(EditIntent.SelectNextOccurrence),
      CommandCategory.Edit,
      label = "Select Next Occurrence"
    ),
    Command.typed(
      "skip-occurrence",
      "Leave the newest selected match unselected and select the match after it instead.",
      CommandIntent.Edit(EditIntent.SkipOccurrence),
      CommandCategory.Edit,
      label = "Skip Occurrence"
    ),
    Command.typed(
      "select-all-occurrences",
      "Select every match of the selected text, or of the text under the caret, as its own cursor.",
      CommandIntent.Edit(EditIntent.SelectAllOccurrences),
      CommandCategory.Edit,
      label = "Select All Occurrences"
    )
  )
