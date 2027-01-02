package com.serenity

import com.serenity.state.models.*
import com.serenity.ui.layout.*
import com.serenity.ui.widget.{Loadable, TextField}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ModalSurfaceCompositionSpec extends AnyFlatSpec with Matchers:

  private val frame = LayoutRect(10, 4, 60, 12)

  private def planFor(modal: Modal, targetRows: Int = 1): ResolvedSurfaceComposition =
    ModalSurfaceComposition
      .forModal(modal, frame, targetRows)
      .getOrElse(fail(s"expected composition for $modal"))

  private def closePrompt(highlighted: Int = 0): Modal =
    val prompt = ConfirmPrompt.closeUnsaved("notes.scala")
    Modal.Confirm(prompt.copy(choices = prompt.choices.select(highlighted, prompt.choices.items.size)))

  private def closePlan(frame: LayoutRect, targetRows: Int, highlighted: Int = 0): ResolvedSurfaceComposition =
    ModalSurfaceComposition
      .forModal(closePrompt(highlighted), frame, targetRows)
      .getOrElse(fail("expected the close prompt's composition"))

  "ModalSurfaceComposition" should "derive close prompt paint, focus, and hit geometry from one plan" in {
    val plan = closePlan(LayoutRect(10, 4, 60, 10), targetRows = 2, highlighted = 1)

    plan.focusOrder shouldBe List(
      SurfaceFocusId(ClosePromptFixtures.SaveChoice.value),
      SurfaceFocusId(ClosePromptFixtures.DiscardChoice.value),
      SurfaceFocusId(ClosePromptFixtures.CancelChoice.value)
    )
    plan.hitRegions.map(_.semanticLabel) shouldBe List("Save", "Close Anyway", "Cancel")
    plan.hitRegions.map(_.rect.height).distinct shouldBe List(2.0)
    plan.paintBoxes.filter(_.actionId.nonEmpty).map(_.rect) shouldBe plan.hitRegions.map(_.rect)
    plan.paintBoxes.find(_.actionId.contains(ClosePromptFixtures.DiscardChoice)).exists(_.selected) shouldBe true
  }

  it should "scale close action targets with interface density without changing action identity" in {
    val frame = LayoutRect(0, 0, 40, 12)

    val compact     = closePlan(frame, targetRows = 1)
    val comfortable = closePlan(frame, targetRows = 2)

    compact.hitRegions.map(_.actionId) shouldBe comfortable.hitRegions.map(_.actionId)
    compact.hitRegions.map(_.rect.height).distinct shouldBe List(1.0)
    comfortable.hitRegions.map(_.rect.height).distinct shouldBe List(2.0)
    ModalSurfaceComposition.frameHeight(closePrompt(), targetRows = 1, width = 72) shouldBe 7
    ModalSurfaceComposition.frameHeight(closePrompt(), targetRows = 2, width = 72) shouldBe 10
  }

  it should "scale confirm action targets with interface density without changing action identity" in {
    val prompt = ConfirmPrompt.reloadConflict(BufferId(7), "notes.md")
    val frame  = LayoutRect(0, 0, 40, 12)

    val compact     = ModalSurfaceComposition.forModal(Modal.Confirm(prompt), frame, targetRows = 1).get
    val comfortable = ModalSurfaceComposition.forModal(Modal.Confirm(prompt), frame, targetRows = 2).get

    compact.hitRegions.map(_.actionId) shouldBe comfortable.hitRegions.map(_.actionId)
    compact.hitRegions.map(_.rect.height).distinct shouldBe List(1.0)
    comfortable.hitRegions.map(_.rect.height).distinct shouldBe List(2.0)
    ModalSurfaceComposition.frameHeight(Modal.Confirm(prompt), targetRows = 1, width = 72) shouldBe 7
    ModalSurfaceComposition.frameHeight(Modal.Confirm(prompt), targetRows = 2, width = 72) shouldBe 10
  }

  it should "map the close prompt's action identities back to its Save, Close Anyway and Cancel choices" in {
    val plan = closePlan(LayoutRect(0, 0, 40, 12), targetRows = 1)

    plan.hitRegions.map(hit => hit.actionId.flatMap(id => ConfirmComposition.choiceIndex(id.value))) shouldBe
      List(Some(0), Some(1), Some(2))
    plan.hitRegions.map(_.semanticLabel) shouldBe List("Save", "Close Anyway", "Cancel")
    ConfirmComposition.choiceIndex("unsupported") shouldBe None
  }

  it should "derive a confirm prompt's paint, focus, and hit geometry from one plan" in {
    val prompt  = ConfirmPrompt.reloadConflict(BufferId(7), "notes.md")
    val onFirst = prompt.copy(choices = prompt.choices.select(1, 3))

    val plan = planFor(Modal.Confirm(onFirst), targetRows = 1)

    plan.paintBoxes.flatMap(_.text).take(2) shouldBe List("File changed on disk", "notes.md")
    plan.focusOrder shouldBe List(0, 1, 2).map(index => SurfaceFocusId(ConfirmComposition.choiceActionId(index).value))
    plan.hitRegions.map(_.semanticLabel) shouldBe List("Reload from disk", "Overwrite", "Cancel")
    plan.paintBoxes.find(_.actionId.contains(ConfirmComposition.choiceActionId(1))).exists(_.selected) shouldBe true
  }

  it should "map only its own confirm action identities back to choice indices" in {
    ConfirmComposition.choiceIndex(ConfirmComposition.choiceActionId(2).value) shouldBe Some(2)
    ConfirmComposition.choiceIndex(ListPickerComposition.choiceActionId(0).value) shouldBe None
    ConfirmComposition.choiceIndex("confirm-choice-x") shouldBe None
  }

  it should "lay a confirm prompt's choices side by side when its frame is too short to stack them" in {
    val frame   = LayoutRect(5, 2, 30, 4)
    val content = SurfaceFrameLayout(frame).contentRect

    val plan = closePlan(frame, targetRows = 2)

    plan.paintBoxes.foreach(box => plan.bounds.containsRect(box.rect) shouldBe true)
    plan.hitRegions.foreach(hit => plan.bounds.containsRect(hit.rect) shouldBe true)
    plan.hitRegions.map(_.semanticLabel) shouldBe List("Save", "Close Anyway", "Cancel")
    plan.hitRegions.map(_.rect.y).distinct shouldBe List(content.bottom - 1.0)
    plan.hitRegions.map(_.rect.width).sum shouldBe content.width.toDouble
  }

  it should "omit clipped controls from paint, hit, and focus output in a tiny frame" in {
    val plan = closePlan(LayoutRect(0, 0, 3, 3), targetRows = 2)

    plan.paintBoxes.foreach { box =>
      plan.bounds.containsRect(box.rect) shouldBe true
      box.rect.width should be > 0.0
      box.rect.height should be > 0.0
    }
    plan.hitRegions.foreach(hit => plan.bounds.containsRect(hit.rect) shouldBe true)
    plan.focusOrder shouldBe plan.hitRegions.map(_.focusId)
  }

  it should "compose a text prompt as a labelled text input" in {
    val goto = planFor(Modal.TextPrompt(TextPrompt.gotoLine("42")))

    goto.hitRegions.map(_.semanticLabel) shouldBe List("Go to line")
    goto.paintBoxes.flatMap(_.cursorOffset) shouldBe List("Go to line 42".length)
    goto.focusOrder shouldBe goto.hitRegions.map(_.focusId)
  }

  it should "draw a text prompt's caret where the field's caret is" in {
    val prompt = TextPrompt.sessionName(SessionNamePromptMode.SaveAs, "draft")
    val plan   = planFor(Modal.TextPrompt(prompt.copy(field = prompt.field.movedTo(2))))

    plan.paintBoxes.flatMap(_.cursorOffset) shouldBe List("Save session as ".length + 2)
  }

  it should "compose find input and result rows from one clipped plan" in {
    val plan = planFor(
      Modal.Find(
        TextField.of("needle"),
        Vector(FindResult(1, 2), FindResult(4, 5), FindResult(7, 8)),
        currentIndex = 1
      )
    )

    plan.hitRegions.map(_.semanticLabel) shouldBe List(
      "Find",
      "Case",
      "Word",
      "Regex",
      "1. 2:3",
      "2. 5:6",
      "3. 8:9"
    )
    plan.paintBoxes.flatMap(_.text) should contain allOf ("Find needle", "1. 2:3", "2. 5:6", "3. 8:9")
    plan.paintBoxes.flatMap(_.text) should contain("2 of 3 · 5:6")
    plan.paintBoxes.find(_.text.contains("2. 5:6")).exists(_.selected) shouldBe true
    plan.paintBoxes.foreach(box => plan.bounds.containsRect(box.rect) shouldBe true)
  }

  it should "draw the find query's caret where its field's caret is" in {
    val plan = planFor(Modal.Find(TextField.of("needle").movedTo(2), Vector.empty, currentIndex = 0))

    plan.paintBoxes.flatMap(_.cursorOffset) shouldBe List("Find ".length + 2)
  }

  it should "give each find result row a typed select action rather than an action id string" in {
    val plan = planFor(Modal.Find(TextField.of("needle"), Vector(FindResult(1, 2), FindResult(4, 5)), currentIndex = 0))

    plan.hitRegions.flatMap(_.action) shouldBe List(
      SurfaceAction.ToggleFindOption(FindOption.MatchCase),
      SurfaceAction.ToggleFindOption(FindOption.WholeWord),
      SurfaceAction.ToggleFindOption(FindOption.Regex),
      SurfaceAction.SelectFindResult(0),
      SurfaceAction.SelectFindResult(1)
    )
    plan.hitRegions.flatMap(_.actionId) shouldBe Nil
  }

  it should "keep the derived find frame to its query and footer" in {
    val modal = Modal.Find(
      TextField.of("needle"),
      Vector(FindResult(1, 2), FindResult(4, 5), FindResult(7, 8)),
      currentIndex = 1
    )
    val frame = LayoutRect(10, 4, 60, ModalSurfaceComposition.frameHeight(modal, targetRows = 1, width = 72))

    val plan = ModalSurfaceComposition.forModal(modal, frame, targetRows = 1).getOrElse(fail("expected find plan"))

    plan.paintBoxes.flatMap(_.text) should contain allOf ("Find needle", "2 of 3 · 5:6")
    plan.paintBoxes.flatMap(_.text) should not contain "2. 5:6"
  }

  it should "compose a zero-match footer for a non-empty find query" in {
    val plan = planFor(Modal.Find(TextField.of("missing"), Vector.empty, currentIndex = 0))

    plan.paintBoxes.flatMap(_.text) should contain("No matches")
  }

  it should "keep the zero-match count beside the query in a frame derived from the find workflow" in {
    val modal = Modal.Find(TextField.of("missing"), Vector.empty, currentIndex = 0)
    val frame = LayoutRect(10, 4, 60, ModalSurfaceComposition.frameHeight(modal, targetRows = 1, width = 72))

    val plan = ModalSurfaceComposition.forModal(modal, frame, targetRows = 1).getOrElse(fail("expected find plan"))

    val query = plan.paintBoxes.find(_.text.contains("Find missing")).getOrElse(fail("expected query"))
    val count = plan.paintBoxes.find(_.text.contains("No matches")).getOrElse(fail("expected count"))
    count.rect.y shouldBe query.rect.y
    count.rect.x should be >= (query.rect.x + query.rect.width)
  }

  it should "show each find option's state and key" in {
    val plan = planFor(Modal.Find(TextField.of("needle"), Vector.empty, 0, FindOptions(wholeWord = true)))

    plan.paintBoxes.flatMap(_.text) should contain allOf ("Case Alt+C", "✓ Word Alt+W", "Regex Alt+R")
  }

  it should "count a capped find as more than the matches it keeps" in {
    val plan = planFor(Modal.Find(TextField.of("x"), Vector(FindResult(0, 0), FindResult(0, 2)), 0, capped = true))

    plan.paintBoxes.flatMap(_.text) should contain("1 of 2+ · 1:1")
  }

  it should "show an invalid regex as an error rather than a match count" in {
    val plan = planFor(Modal.Find(TextField.of("ne(dle"), Vector.empty, 0, FindOptions(regex = true)))

    val footer = plan.paintBoxes.find(_.text.exists(_.startsWith("Invalid regex"))).getOrElse(fail("expected error"))
    footer.tone shouldBe OverlayTone.Error
    plan.paintBoxes.flatMap(_.text) should not contain "No matches"
  }

  it should "compose replace fields and actions with stable semantic identities" in {
    val workflow = ReplaceWorkflowState(
      findText = "before",
      replacementText = "after",
      activeField = ReplaceWorkflowField.ReplaceWith,
      selectedAction = ReplaceWorkflowAction.ReplaceAll,
      selectedScope = ReplaceWorkflowScope.Selection
    )

    val plan = planFor(Modal.ReplaceWorkflow(workflow))

    plan.hitRegions.map(_.semanticLabel) should contain allOf (
      "Find",
      "Replace",
      "Replace Next",
      "Replace All",
      "Current Buffer",
      "Selection"
    )
    plan.paintBoxes.find(_.actionId.contains(SurfaceActionId("replace-all"))).exists(_.selected) shouldBe true
    plan.paintBoxes.find(_.actionId.contains(SurfaceActionId("replace-selection"))).exists(_.selected) shouldBe true
    plan.paintBoxes
      .find(_.semanticLabel.contains("Find"))
      .exists(box => !box.selected && box.cursorOffset.isEmpty) shouldBe true
    plan.paintBoxes
      .find(_.semanticLabel.contains("Replace"))
      .exists(box => box.selected && box.cursorOffset.contains("Replace after".length)) shouldBe true
    plan.paintBoxes.filter(_.actionId.nonEmpty).map(_.rect) shouldBe
      plan.hitRegions.filter(_.actionId.nonEmpty).map(_.rect)
  }

  it should "compose file fields and suggestions with matching paint and hit boxes" in {
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.scala",
      path = "/tmp/project",
      activeField = FileWorkflowField.Path,
      suggestions = List(
        FileWorkflowSuggestion("/tmp/project", isDirectory = true),
        FileWorkflowSuggestion("/tmp/project/notes.scala", isDirectory = false)
      ),
      selectedSuggestionIndex = 1
    )

    val plan = planFor(Modal.FileWorkflow(workflow), targetRows = 2)

    plan.hitRegions.map(_.semanticLabel) should contain allOf (
      "Filename",
      "Path",
      "/tmp/project/",
      "/tmp/project/notes.scala"
    )
    plan.paintBoxes.find(_.actionId.contains(SurfaceActionId("file-suggestion-1"))).exists(_.selected) shouldBe true
    plan.paintBoxes.flatMap(_.text) should contain allOf ("Save As", "Filename notes.scala", "Path /tmp/project")
    plan.paintBoxes
      .find(_.text.contains("Path /tmp/project"))
      .map(_.segments.exists(_.tone == OverlayTone.Error)) shouldBe Some(false)
    plan.paintBoxes.filter(_.focusId.nonEmpty).map(_.rect) shouldBe plan.hitRegions.map(_.rect)
  }

  it should "keep the tail of a long path visible, eliding the head, when it does not fit the row" in {
    // Deliberately built rather than a real filesystem temp path (issue traced to macOS CI, where
    // `Files.createTempDirectory` sits under a `/var/folders/.../T/` prefix far longer than Linux's `/tmp/`), so the
    // fix is proven independent of the actual OS's temp-directory convention.
    val macLikePrefix = "/var/folders/36/tjdph2t965j8snz9_vkdnw0r0000gn/T/"
    val sessionDir    = "tui-session1234567890123456789"
    val longPath      = macLikePrefix + sessionDir
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.md",
      path = longPath,
      activeField = FileWorkflowField.Path
    )

    val plan     = planFor(Modal.FileWorkflow(workflow))
    val pathBox  = plan.paintBoxes.find(_.text.contains(s"Path $longPath")).getOrElse(fail("expected path box"))
    val rendered = pathBox.segments.map(_.text).mkString

    // The deepest, most useful segment (the actual session directory) survives in full.
    rendered should include(sessionDir)
    // The far-less useful OS temp-dir boilerplate at the head is the part that gets dropped.
    rendered should not include "folders"
    rendered should startWith("Path ...")
  }

  it should "scroll the file suggestion window to keep the selected suggestion visible" in {
    val suggestions =
      (0 until 10).toList.map(index => FileWorkflowSuggestion(s"/tmp/project/file-$index.scala", isDirectory = false))
    val workflow = FileWorkflowState(
      mode = FileWorkflowMode.Open,
      path = "/tmp/project",
      activeField = FileWorkflowField.Path,
      suggestions = suggestions,
      selectedSuggestionIndex = 8
    )

    val plan            = planFor(Modal.FileWorkflow(workflow))
    val suggestionIds   = (0 until 10).map(index => SurfaceActionId(s"file-suggestion-$index")).toSet
    val suggestionBoxes = plan.paintBoxes.filter(_.actionId.exists(suggestionIds.contains))

    // The rendered window is bounded, but must contain the selected suggestion rather than a frozen top slice.
    suggestionBoxes.size shouldBe 4
    val selectedBox = suggestionBoxes
      .find(_.actionId.contains(SurfaceActionId("file-suggestion-8")))
      .getOrElse(fail("selected suggestion (index 8) must be within the rendered window"))
    selectedBox.selected shouldBe true
    selectedBox.text.exists(_.contains("file-8")) shouldBe true
    // Off-window entries are not painted; action ids stay the global indices so mouse-click selection maps correctly.
    suggestionBoxes.flatMap(_.actionId) should not contain SurfaceActionId("file-suggestion-0")
  }

  it should "omit the format row and human-case the heading for the open dialog" in {
    val workflow = OpenFileWorkflowState(
      path = "/tmp/project",
      activeField = FileWorkflowField.Path,
      suggestions = List(FileWorkflowSuggestion("/tmp/project/readme.md", isDirectory = false))
    )

    val plan  = planFor(Modal.FileWorkflow(workflow))
    val texts = plan.paintBoxes.flatMap(_.text)

    // Open has no format to choose -- the row is gone entirely, not shown as a dead label (#1527).
    texts.exists(_.contains("Format")) shouldBe false
    // Heading is human-cased, not the lowercase operation key.
    texts should contain("Open")
    texts should not contain "open"
  }

  it should "show the detected format next to the filename, and warn when it would lose rich formatting" in {
    val richWorkflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.txt",
      bufferHasRichFormatting = true
    )
    val richPlan = planFor(Modal.FileWorkflow(richWorkflow))
    richPlan.paintBoxes.flatMap(_.text) should contain("Format Text (will lose rich formatting)")

    val plainWorkflow = FileWorkflowState(mode = FileWorkflowMode.SaveAs, filename = "notes.rtf")
    val plainPlan     = planFor(Modal.FileWorkflow(plainWorkflow))
    plainPlan.paintBoxes.flatMap(_.text) should contain("Format Rich Text")
    plainPlan.paintBoxes.flatMap(_.text).exists(_.contains("will lose")) shouldBe false
  }

  it should "render the save-as format field as a selectable, cyclable input" in {
    val activeWorkflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.txt",
      activeField = FileWorkflowField.Format
    )
    val activePlan = planFor(Modal.FileWorkflow(activeWorkflow))
    activePlan.paintBoxes
      .find(_.semanticLabel.contains("Format"))
      .exists(_.selected) shouldBe true
    activePlan.hitRegions.map(_.semanticLabel) should contain("Format")

    val inactiveWorkflow = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.txt",
      activeField = FileWorkflowField.Filename
    )
    val inactivePlan = planFor(Modal.FileWorkflow(inactiveWorkflow))
    inactivePlan.paintBoxes
      .find(_.semanticLabel.contains("Format"))
      .exists(_.selected) shouldBe false
  }

  it should "render no format row for the open workflow, which has no format to choose" in {
    val workflow = FileWorkflowState(mode = FileWorkflowMode.Open, filename = "notes.txt")
    val plan     = planFor(Modal.FileWorkflow(workflow))

    plan.paintBoxes.flatMap(_.text).exists(_.contains("Format")) shouldBe false
    plan.hitRegions.map(_.semanticLabel) should not contain "Format"
  }

  it should "render the file workflow's own key hints from the live modal keymap, including create-dir only when relevant" in {
    import com.serenity.config.{HotkeyTrigger, ModalKeyAction}
    import com.serenity.keystroke.InputKey
    import com.serenity.keystroke.Modifier

    val customBindings = ModalKeyAction.defaultBindings ++ Map(
      ModalKeyAction.Submit          -> List(HotkeyTrigger(InputKey.Enter, None, Set.empty)),
      ModalKeyAction.CreateDirectory -> List(HotkeyTrigger(InputKey.Character, Some('n'), Set(Modifier.Ctrl)))
    )

    val readyToCreate = FileWorkflowState(
      mode = FileWorkflowMode.SaveAs,
      filename = "notes.scala",
      path = "/tmp/missing",
      missingPathSegments = List("missing")
    )
    val withCreateHint = ModalSurfaceComposition
      .forModal(Modal.FileWorkflow(readyToCreate), frame, targetRows = 1, customBindings)
      .getOrElse(fail("expected file workflow composition"))
    val hintLines = withCreateHint.paintBoxes.flatMap(_.text).dropWhile(!_.contains("submit"))
    hintLines.mkString(" ") should include("Ctrl+N create dir")

    val noMissingDirs = FileWorkflowState(mode = FileWorkflowMode.SaveAs, filename = "notes.scala")
    val withoutCreateHint = ModalSurfaceComposition
      .forModal(Modal.FileWorkflow(noMissingDirs), frame, targetRows = 1, customBindings)
      .getOrElse(fail("expected file workflow composition"))
    withoutCreateHint.paintBoxes.flatMap(_.text).exists(_.contains("create dir")) shouldBe false
  }

  it should "derive preferred frame height from each workflow composition" in {
    ModalSurfaceComposition.frameHeight(
      Modal.TextPrompt(TextPrompt.gotoLine("")),
      targetRows = 1,
      width = 72
    ) shouldBe 3
    ModalSurfaceComposition.frameHeight(
      Modal.Find(TextField.of("needle"), Vector.empty, 0),
      targetRows = 1,
      width = 72
    ) shouldBe 4
    ModalSurfaceComposition.frameHeight(
      Modal.Find(TextField.of("needle"), Vector(FindResult(0, 0)), 0),
      targetRows = 1,
      width = 72
    ) shouldBe 4
    ModalSurfaceComposition.frameHeight(
      Modal.ReplaceWorkflow(ReplaceWorkflowState(statusMessage = Some("Nothing to replace"))),
      targetRows = 1,
      width = 72
    ) shouldBe 8
    ModalSurfaceComposition.frameHeight(
      Modal.ReplaceWorkflow(ReplaceWorkflowState()),
      targetRows = 2,
      width = 72
    ) shouldBe 9
    ModalSurfaceComposition.frameHeight(
      Modal.ReplaceWorkflow(ReplaceWorkflowState(statusMessage = Some("Nothing to replace"))),
      targetRows = 2,
      width = 72
    ) shouldBe 10
    ModalSurfaceComposition.frameHeight(
      Modal.FileWorkflow(
        FileWorkflowState(
          mode = FileWorkflowMode.Open,
          suggestions = List(FileWorkflowSuggestion("one", false), FileWorkflowSuggestion("two", false))
        )
      ),
      targetRows = 1,
      width = 200
    ) shouldBe 10
  }

  private def pickerChoice(label: String, detail: Option[String] = None, waiting: Option[String] = None): ListChoice =
    ListChoice(
      label,
      detail,
      com.serenity.command.SessionCommands.openNamedSession(com.serenity.session.SessionId(label)),
      waitingLabel = waiting
    )

  "A list picker" should "show its title and a loading row until its choices arrive" in {
    planFor(Modal.ListPicker(ListPicker.loading("Open session"))).paintBoxes.flatMap(_.text) shouldBe
      List("Open session", "Loading…")
  }

  it should "list its choices with their details, the highlighted one selected and each one clickable" in {
    val picker =
      ListPicker.of("Open session", List(pickerChoice("Draft", Some("today")), pickerChoice("Notes")), "None")
    val plan = planFor(Modal.ListPicker(picker))

    plan.paintBoxes.flatMap(_.text) shouldBe List("Open session", "Draft  today", "Notes")
    plan.hitRegions.flatMap(_.actionId) shouldBe List(0, 1).map(ListPickerComposition.choiceActionId)
  }

  it should "show what it is waiting on in place of its title" in {
    val slow   = pickerChoice("Draft", waiting = Some("Opening Draft…"))
    val picker = ListPicker.of("Open session", List(slow), "None").copy(pending = Some(slow))

    planFor(Modal.ListPicker(picker)).paintBoxes.flatMap(_.text).headOption shouldBe Some("Opening Draft…")
  }

  it should "mute its loading and empty rows, and paint a failure row in the error tone" in {
    def messageTone(picker: ListPicker): Option[OverlayTone] =
      planFor(Modal.ListPicker(picker)).paintBoxes.lift(1).map(_.tone)

    messageTone(ListPicker.loading("Open session")) shouldBe Some(OverlayTone.Muted)
    messageTone(ListPicker.of("Open session", Nil, "No sessions")) shouldBe Some(OverlayTone.Muted)
    messageTone(ListPicker("Open session", Loadable.Failed("unreadable"))) shouldBe Some(OverlayTone.Error)
  }

  it should "leave its title and its choices in the normal tone" in {
    val picker = ListPicker.of("Open session", List(pickerChoice("Draft"), pickerChoice("Notes")), "None")

    planFor(Modal.ListPicker(picker)).paintBoxes.map(_.tone).distinct shouldBe List(OverlayTone.Normal)
  }

  it should "show its query under the title, with the caret where the query's caret is" in {
    val picker = ListPicker
      .filterable("Open session", Vector(pickerChoice("Draft", Some("today")), pickerChoice("Notes")))
      .copy(query = Some(TextField("dr", 1)))
    val plan  = planFor(Modal.ListPicker(picker))
    val query = plan.paintBoxes.lift(1)

    plan.paintBoxes.flatMap(_.text) shouldBe List("Open session", "dr", "Draft  today", "Notes")
    query.map(_.kind) shouldBe Some(SurfacePaintKind.TextInput)
    query.flatMap(_.cursorOffset) shouldBe Some(1)
    plan.paintBoxes.map(_.rect.y).distinct.size shouldBe 4
    plan.hitRegions.flatMap(_.actionId) shouldBe List(0, 1).map(ListPickerComposition.choiceActionId)
  }

  it should "grow by one row for its query" in {
    val choices = Vector(pickerChoice("Draft"), pickerChoice("Notes"))

    ListPickerComposition.frameHeight(ListPicker.filterable("Open session", choices), ModalWrap.ofContent(70)) shouldBe
      ListPickerComposition.frameHeight(ListPicker.of("Open session", choices, "None"), ModalWrap.ofContent(70)) + 1
  }

  it should "end with a muted, unclickable row counting its choices while its source has more to load" in {
    val picker = ListPicker
      .filterable("Search", Vector(pickerChoice("a.txt:1"), pickerChoice("a.txt:2")))
      .copy(source = Some(PickerSource.BufferText(resumeAt = Some(BufferLine(BufferId(0), 2)))))
    val plan = planFor(Modal.ListPicker(picker))

    plan.paintBoxes.flatMap(_.text) shouldBe List("Search", "", "a.txt:1", "a.txt:2", "2 loaded, more available")
    plan.paintBoxes.lastOption.map(_.tone) shouldBe Some(OverlayTone.Muted)
    plan.paintBoxes.map(_.rect.y).distinct.size shouldBe 5
    plan.hitRegions.flatMap(_.actionId) shouldBe List(0, 1).map(ListPickerComposition.choiceActionId)
    ListPickerComposition.frameHeight(picker, ModalWrap.ofContent(70)) shouldBe
      ListPickerComposition.frameHeight(
        picker.copy(source = Some(PickerSource.BufferText())),
        ModalWrap.ofContent(70)
      ) + 1
  }

  "A confirm prompt" should "tone each choice by its emphasis: primary as accent, danger as error" in {
    def choiceTones(prompt: ConfirmPrompt): List[(String, OverlayTone)] =
      planFor(Modal.Confirm(prompt)).paintBoxes.filter(_.actionId.nonEmpty).flatMap(box => box.text.map(_ -> box.tone))

    choiceTones(ConfirmPrompt.closeUnsaved("notes.scala")) shouldBe List(
      "Save"         -> OverlayTone.Accent,
      "Close Anyway" -> OverlayTone.Error,
      "Cancel"       -> OverlayTone.Normal
    )
    choiceTones(ConfirmPrompt.reloadConflict(BufferId(7), "notes.md")) shouldBe List(
      "Reload from disk" -> OverlayTone.Normal,
      "Overwrite"        -> OverlayTone.Error,
      "Cancel"           -> OverlayTone.Normal
    )
  }

  it should "leave its title and message in the normal tone" in {
    planFor(Modal.Confirm(ConfirmPrompt.closeUnsaved("notes.scala"))).paintBoxes
      .filter(_.actionId.isEmpty)
      .map(_.tone)
      .distinct shouldBe List(OverlayTone.Normal)
  }
