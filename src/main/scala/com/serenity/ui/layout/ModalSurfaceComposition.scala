package com.serenity.ui.layout

import scala.util.chaining.*

import com.serenity.config.{HotkeyTrigger, InterfaceDensity, ListRowShape, ModalKeyAction, shown}
import com.serenity.state.models.*

/** Declarative composition plans for blocking workflow surfaces. Every [[ConfirmPrompt]] is composed in
  * `ConfirmComposition` and every [[ListPicker]] in `ListPickerComposition`, split out to keep this file under the
  * architecture-ratchet file-length limit.
  */
object ModalSurfaceComposition:

  /** Resolve any modal workflow into one paint, hit-testing, and focus plan. `modalBindings` sources the file
    * workflow's keybinding-hints footer (issue #1253) from the app's actual, currently-configured `Modal` keymap group
    * -- like `ShortcutsHelpContent` (#1250), never a hardcoded list -- and defaults to `ModalKeyAction.defaultBindings`
    * for callers (mostly tests) that construct a plan without a live `AppConfig`.
    */
  def forModal(
    modal: Modal,
    frameRect: LayoutRect,
    targetRows: Int,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]] = ModalKeyAction.defaultBindings,
    measure: TextMeasure = TextMeasure.Cells,
    listRowShape: ListRowShape = ListRowShape.OneLine,
    cellGrid: Boolean = false
  ): Option[ResolvedSurfaceComposition] =
    modal match
      case Modal.Confirm(prompt)        => Some(ConfirmComposition.forPrompt(prompt, frameRect, targetRows, measure))
      case Modal.TextPrompt(prompt)     => Some(textPromptPlan(prompt, frameRect, measure))
      case find: Modal.Find             => Some(FindComposition.forFind(find, frameRect, modalBindings, measure))
      case Modal.FileWorkflow(workflow) => Some(filePlan(workflow, frameRect, modalBindings, measure))
      case Modal.ReplaceWorkflow(workflow) =>
        Some(ReplaceComposition.forReplace(workflow, frameRect, targetRows, measure))
      case Modal.ListPicker(picker) =>
        Some(ListPickerComposition.forPicker(picker, frameRect, measure, listRowShape, cellGrid))
      case Modal.PanelArrangement(arrangement) =>
        Some(PanelArrangementComposition.forArrangement(arrangement, frameRect, modalBindings, measure))

  /** [[forModal]] with the density, keymap and text measure the app's own state calls for -- how painting, hit-testing
    * and accessibility all read a modal, so they agree on where its wrapped rows and choices are. Its rows are as tall
    * as the interface font and density make them where text is measured, and whole cells on a grid.
    */
  def forState(modal: Modal, frameRect: LayoutRect, state: AppState): Option[ResolvedSurfaceComposition] =
    rowHeightFor(modal, state) match
      case None => onGrid(modal, frameRect, SurfaceFrameLayout.minimumTargetRows(densityOf(state)), state)
      case Some(row) =>
        val wanted = rowsOf(modal, frameRect.width, state)
        val rows   = if row.cellsForRows(wanted) <= frameRect.height then wanted.count else row.rowsIn(frameRect.height)
        val shown  = rows.min(wanted.count)
        onGrid(modal, frameRect.copy(height = shown + FrameCells), targetRows = 1, state)
          .map(row.placed(_, frameRect, shown))

  /** None where a dialog's rows are cells: on a grid, and for a list picker, whose rows are of several heights. */
  private def rowHeightFor(modal: Modal, state: AppState): Option[UiRowHeight] =
    modal match
      case Modal.ListPicker(_) => None
      case _                   => UiRowHeight.of(state)

  private val FrameCells: Int = 2 * SurfaceFrameLayout.DefaultBorderCells

  /** The rows `modal` fills in a frame `width` cells wide. */
  private def rowsOf(modal: Modal, width: Int, state: AppState): RowCount =
    val frame = LayoutRect(0, 0, width, gridHeight(modal, width, targetRows = 1, state))
    val boxes = onGrid(modal, frame, targetRows = 1, state).toList.flatMap(_.paintBoxes)
    val rows =
      boxes
        .map(_.rect.bottom)
        .maxOption
        .fold(1)(bottom => math.ceil(bottom).toInt - SurfaceFrameLayout.DefaultBorderCells)
    RowCount(rows, boxes.count(_.continuesLine))

  private def densityOf(state: AppState): InterfaceDensity = state.persisted.config.interfaceDensity

  private def onGrid(
    modal: Modal,
    frameRect: LayoutRect,
    targetRows: Int,
    state: AppState
  ): Option[ResolvedSurfaceComposition] =
    forModal(
      modal,
      frameRect,
      targetRows,
      state.persisted.config.inputConfig.focusedKeymapConfig.modal.bindings,
      TextMeasure.of(state),
      listRowShapeIn(state),
      state.runtime.capabilities.isCellGrid
    )

  /** [[frameHeight]] for a frame `width` cells wide, as the app's own state sizes it. */
  def frameHeightFor(modal: Modal, width: Int, state: AppState): Int =
    rowHeightFor(modal, state) match
      case None      => gridHeight(modal, width, SurfaceFrameLayout.minimumTargetRows(densityOf(state)), state)
      case Some(row) => row.cellsForRows(rowsOf(modal, width, state))

  private def gridHeight(modal: Modal, width: Int, targetRows: Int, state: AppState): Int =
    frameHeight(
      modal,
      targetRows,
      width,
      state.persisted.config.inputConfig.focusedKeymapConfig.modal.bindings,
      TextMeasure.of(state),
      listRowShapeIn(state),
      state.runtime.capabilities.isCellGrid
    )

  private def listRowShapeIn(state: AppState): ListRowShape =
    ListRowShape.forSetting(state.persisted.config.listRows, state.persisted.config.interfaceDensity)

  /** The minimum frame height needed to show a modal workflow at the requested density, in a frame `width` cells wide:
    * prose that wraps there takes the rows it wraps to.
    */
  def frameHeight(
    modal: Modal,
    targetRows: Int,
    width: Int,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]] = ModalKeyAction.defaultBindings,
    measure: TextMeasure = TextMeasure.Cells,
    listRowShape: ListRowShape = ListRowShape.OneLine,
    cellGrid: Boolean = false
  ): Int =
    val actionRows = math.max(1, targetRows)
    val wrap       = ModalWrap.ofFrame(width, measure)
    modal match
      case Modal.TextPrompt(_)      => 3
      case find: Modal.Find         => FindComposition.frameHeight(find, wrap)
      case Modal.ListPicker(picker) => ListPickerComposition.frameHeight(picker, wrap, listRowShape, cellGrid)
      case Modal.PanelArrangement(arrangement) =>
        PanelArrangementComposition.frameHeight(arrangement, modalBindings, wrap)
      case Modal.ReplaceWorkflow(workflow) =>
        ReplaceComposition.frameHeight(workflow, actionRows, wrap)
      case Modal.FileWorkflow(workflow) =>
        // header + filename + path + format rows, plus up to 4 suggestions, plus a status/create-dir footer and the
        // keybinding-hints footer (issue #1253), which take as many rows as they wrap to.
        val footerRows = math.max(1, fileFooterLines(workflow, wrap).size)
        val hintRows   = wrap.lines(fileWorkflowKeyHints(workflow, modalBindings)).size
        math.max(9, math.min(14, workflow.suggestions.take(4).size + 8)) + (footerRows - 1) + (hintRows - 1)
      case Modal.Confirm(prompt) => ConfirmComposition.frameHeight(prompt, actionRows, wrap)

  private def inputPlan(
    label: String,
    value: String,
    focusId: String,
    frameRect: LayoutRect,
    caret: Int,
    measure: TextMeasure
  ): ResolvedSurfaceComposition =
    val content = SurfaceFrameLayout(frameRect).contentRect
    val bounds  = logicalRect(content.x, content.y, content.width, content.height)
    val row = inputBox(
      label,
      value,
      SurfaceFocusId(focusId),
      bounds.copy(height = math.min(1.0, bounds.height)),
      labelCells = labelCells(List(label), measure),
      caret = Some(caret)
    )
    plan(bounds, List(row))

  private def textPromptPlan(
    prompt: TextPrompt,
    frameRect: LayoutRect,
    measure: TextMeasure
  ): ResolvedSurfaceComposition =
    val focusId = prompt.purpose match
      case TextPromptPurpose.GotoLine        => "goto-line"
      case TextPromptPurpose.SessionName(_)  => "session-name"
      case TextPromptPurpose.RenameSymbol(_) => "rename-symbol"
      case TextPromptPurpose.VersionName(_)  => "version-name"
    inputPlan(prompt.label, prompt.input, focusId, frameRect, prompt.field.caret, measure)

  /** Keeps the tail of a path's segments on screen when they do not all fit `maxWidth`, eliding the head behind a
    * leading "..." segment instead. The segments nearest the file -- not an OS-specific temp-directory prefix, which
    * can run far longer on macOS (`/var/folders/.../T/`) than on Linux (`/tmp/`) -- are what tells a user where the
    * file actually lives, so dropping the tail (as plain left-to-right truncation does) hides exactly the part that
    * matters. In pixels each segment is measured on its own, as it is drawn.
    */
  private def visiblePathSegments(
    segments: List[OverlaySegment],
    maxWidth: Int,
    measure: TextMeasure
  ): List[OverlaySegment] =
    def fits(segs: List[OverlaySegment]): Boolean =
      measure match
        case TextMeasure.Cells => OverlaySegment.spelled(segs).length <= maxWidth
        case TextMeasure.Pixels(font, cellPx, insetPx, advances) =>
          segs.map(segment => advances.advanceOf(segment.text, font).toDouble).sum <= maxWidth * cellPx - 2 * insetPx

    if fits(segments) then segments
    else
      val ellipsis = OverlaySegment("...", joined = true)
      @annotation.tailrec
      def keepTailThatFits(remaining: List[OverlaySegment], kept: List[OverlaySegment]): List[OverlaySegment] =
        remaining match
          case Nil => kept
          case lastSegment :: earlierSegments =>
            val candidate = lastSegment :: kept
            if fits(ellipsis :: candidate) then keepTailThatFits(earlierSegments, candidate)
            else kept
      ellipsis :: keepTailThatFits(segments.reverse, Nil)

  private def filePlan(
    workflow: FileWorkflowState,
    frameRect: LayoutRect,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]],
    measure: TextMeasure
  ): ResolvedSurfaceComposition =
    val content   = SurfaceFrameLayout(frameRect).contentRect
    val bounds    = logicalRect(content.x, content.y, content.width, content.height)
    val wrap      = ModalWrap.ofContent(content.width, measure)
    val rowHeight = 1
    val labels    = labelCells(List("Filename", "Path", "Format"), measure)
    // A dedicated kind (rather than plain Text) so AccessibilityModel.modalControls can find and announce this
    // non-interactive header directly -- it has no focusId, so it can never turn up among `hitRegions` the way an
    // interactive control does (#1527).
    val header = headingBox(workflow.operationLabel, rowRect(bounds, 0))
    // Open Folder picks a folder, so it has no filename to type: the Path sits directly under the title.
    val hasFilenameRow = workflow.mode != FileWorkflowMode.OpenFolder
    val pathRowIndex   = if hasFilenameRow then 2 else 1
    val filename = Option.when(hasFilenameRow)(
      inputBox(
        "Filename",
        workflow.filename,
        SurfaceFocusId("filename"),
        rowRect(bounds, 1, rowHeight),
        labelCells = labels,
        selected = workflow.activeField == FileWorkflowField.Filename
      )
    )
    val pathInUse = workflow.activeField == FileWorkflowField.Path
    val pathSegments =
      if workflow.path.isEmpty then List(OverlaySegment("", joined = true))
      else
        workflow.path
          .split("(?<=[/\\\\])", -1)
          .toList
          .filter(_.nonEmpty)
          .map { segment =>
            val missing = workflow.missingPathSegments.exists(segment.contains)
            OverlaySegment(
              segment,
              tone = if missing then OverlayTone.Error else OverlayTone.Normal,
              joined = true
            )
          }
    val path = inputBox(
      "Path",
      workflow.path,
      SurfaceFocusId("path"),
      rowRect(bounds, pathRowIndex, rowHeight),
      selected = pathInUse,
      labelCells = labels,
      segments = visiblePathSegments(pathSegments, bounds.width.toInt - labels, measure)
    )
    val formatLabel = workflow.detectedFileType.displayName
    val formatNotes =
      Option.when(workflow.wouldLoseFormatting)("will lose rich formatting").toList ++ workflow.fidelityNote
    val formatValue =
      if formatNotes.isEmpty then formatLabel else s"$formatLabel (${formatNotes.mkString("; ")})"
    // Open has no format to choose, so it renders no Format row at all (#1527); only Save As shows it. Dropping the
    // row (rather than a dead "Format:" label) also lets the suggestion list start one row higher on Open.
    val formatRow = workflow match
      case saveAsWorkflow: SaveAsFileWorkflowState =>
        val formatSelected = saveAsWorkflow.activeField == FileWorkflowField.Format
        List(
          inputBox(
            "Format",
            formatValue,
            SurfaceFocusId("format"),
            rowRect(bounds, 3, rowHeight),
            labelCells = labels,
            selected = formatSelected,
            typed = false
          )
        )
      case _: OpenFileWorkflowState | _: OpenFolderFileWorkflowState => Nil
    val suggestionBaseRow = pathRowIndex + 1 + formatRow.size
    // Render a bounded window that follows the selection rather than a frozen top slice, so navigating past the
    // visible cap keeps the highlighted suggestion on screen (#1526). Action/focus ids stay the *global* suggestion
    // index -- `ModalFileWorkflowReducer` maps `file-suggestion-N` straight back into `workflow.suggestions(N)`.
    val visibleCount = 4
    val total        = workflow.suggestions.length
    val windowStart =
      if total <= visibleCount then 0
      else math.min(math.max(0, workflow.selectedSuggestionIndex - visibleCount / 2), total - visibleCount)
    val suggestions = workflow.suggestions.slice(windowStart, windowStart + visibleCount).zipWithIndex.map {
      case (suggestion, displayIndex) =>
        val globalIndex = windowStart + displayIndex
        val suffix      = if suggestion.isDirectory then "/" else ""
        actionBox(
          suggestion.value + suffix,
          SurfaceActionId(s"file-suggestion-$globalIndex"),
          SurfaceFocusId(s"file-suggestion-$globalIndex"),
          selected = globalIndex == workflow.selectedSuggestionIndex,
          rowRect(bounds, displayIndex + suggestionBaseRow, rowHeight)
        )
    }
    val footerLines = fileFooterLines(workflow, wrap)
    val footerStart = suggestions.size + suggestionBaseRow
    val hintsStart  = footerStart + math.max(1, footerLines.size)
    val footer =
      footerLines.zipWithIndex.map((line, offset) =>
        textBox(line, rowRect(bounds, footerStart + offset, rowHeight), continuesLine = offset > 0)
      )
    val keyHints = wrap.lines(fileWorkflowKeyHints(workflow, modalBindings)).zipWithIndex.map { (line, offset) =>
      textBox(
        line,
        rowRect(bounds, hintsStart + offset, rowHeight),
        tone = OverlayTone.Muted,
        continuesLine = offset > 0
      )
    }
    plan(bounds, header :: (filename.toList ++ (path :: (formatRow ++ suggestions ++ footer ++ keyHints))))

  private def fileFooterLines(workflow: FileWorkflowState, wrap: ModalWrap): List[String] =
    workflow.statusMessage
      .orElse(Option.when(workflow.confirmCreateDirectories && workflow.missingPathSegments.nonEmpty) {
        s"Create directories: ${workflow.missingPathSegments.mkString(" / ")}"
      })
      .toList
      .flatMap(wrap.lines)

  /** Builds the file workflow's own current-action hint, in the same tone as `commandRunnerShowKeyHints` elsewhere in
    * this file: sourced live from `modalBindings` (the app's actual, currently-configured `Modal` keymap group) rather
    * than hardcoded, so it can never drift from what a user has rebound (issue #1253). "create dir" only appears while
    * it actually does something -- a save-as with missing directories to create.
    */
  private def fileWorkflowKeyHints(
    workflow: FileWorkflowState,
    modalBindings: Map[ModalKeyAction, List[HotkeyTrigger]]
  ): String =
    val showCreateDirectory =
      workflow.mode == FileWorkflowMode.SaveAs && workflow.missingPathSegments.nonEmpty
    val choosesFolder = workflow.mode == FileWorkflowMode.OpenFolder
    val navigateLabel = workflow match
      case saveAsWorkflow: SaveAsFileWorkflowState if saveAsWorkflow.activeField == FileWorkflowField.Format =>
        "cycle format"
      case _ if choosesFolder => "folders"
      case _                  => "suggestions"
    // In Open Folder, Enter and Tab only move around; the one action that picks the folder says so.
    val actions = List(
      (if choosesFolder then "browse" else "submit")        -> ModalKeyAction.Submit,
      "cancel"                                              -> ModalKeyAction.Dismiss,
      (if choosesFolder then "descend" else "switch field") -> ModalKeyAction.NextField,
      navigateLabel                                         -> ModalKeyAction.NavigateDown
    ) ++ Option.when(showCreateDirectory)("create dir" -> ModalKeyAction.CreateDirectory) ++
      Option.when(workflow.canOpenAsProjectRoot)(
        (if choosesFolder then "open folder" else "open as root") -> ModalKeyAction.OpenAsProjectRoot
      )
    actions
      .flatMap {
        case (label, action) =>
          modalBindings.getOrElse(action, Nil).headOption.map(_.shown -> label)
      }
      .pipe(KeyHintVocabulary.keys)

  private[layout] def plan(bounds: LogicalPixelRect, boxes: List[SurfacePaintBox]): ResolvedSurfaceComposition =
    val clipped = boxes.flatMap(box => box.rect.intersection(bounds).map(rect => box.copy(rect = rect)))
    val hits = clipped.flatMap { box =>
      for
        focusId <- box.focusId
        label   <- box.semanticLabel
      yield SurfaceHitRegion(box.rect, focusId, box.actionId, label, box.action)
    }
    ResolvedSurfaceComposition(
      bounds = bounds,
      intrinsicSize = SurfaceIntrinsicSize(bounds.width, bounds.height),
      paintBoxes = clipped,
      hitRegions = hits,
      focusOrder = hits.map(_.focusId)
    )

  private[layout] def textBox(
    text: String,
    rect: LogicalPixelRect,
    selected: Boolean = false,
    segments: List[OverlaySegment] = Nil,
    layout: SurfacePaintLayout = SurfacePaintLayout.Plain,
    focusId: Option[SurfaceFocusId] = None,
    actionId: Option[SurfaceActionId] = None,
    tone: OverlayTone = OverlayTone.Normal,
    action: Option[SurfaceAction] = None,
    continuesLine: Boolean = false
  ): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.Text,
      rect,
      text = Some(text),
      focusId = focusId,
      actionId = actionId,
      semanticLabel = Some(text),
      selected = selected,
      segments = segments,
      layout = layout,
      tone = tone,
      action = action,
      continuesLine = continuesLine
    )

  private def headingBox(text: String, rect: LogicalPixelRect): SurfacePaintBox =
    SurfacePaintBox(SurfacePaintKind.Heading, rect, text = Some(text), semanticLabel = Some(text))

  /** The width of a column of `labels`, the space after it included. */
  private[layout] def labelCells(labels: List[String], measure: TextMeasure): Int =
    labels.map(cellsOf(_, measure)).maxOption.getOrElse(0) + gapCells(measure)

  /** Between two things on one row. Measured text has its insets too, and cells have nothing else to part them. */
  private def gapCells(measure: TextMeasure): Int =
    measure match
      case TextMeasure.Cells => 2
      case _                 => 1

  /** The whole cells `text` takes as a box of its own, the insets beside it included. */
  private[layout] def cellsOf(text: String, measure: TextMeasure): Int =
    measure match
      case TextMeasure.Cells => text.length
      case TextMeasure.Pixels(font, cellPx, insetPx, advances) =>
        math.ceil((advances.advanceOf(text, font.copy(bold = true)) + 2 * insetPx) / cellPx).toInt

  private[layout] def inputBox(
    label: String,
    value: String,
    focusId: SurfaceFocusId,
    rect: LogicalPixelRect,
    labelCells: Int,
    selected: Boolean = true,
    typed: Boolean = true,
    segments: List[OverlaySegment] = Nil,
    caret: Option[Int] = None
  ): SurfacePaintBox =
    SurfacePaintBox(
      kind = SurfacePaintKind.TextInput,
      rect = rect,
      text = Some(s"$label $value"),
      focusId = Some(focusId),
      semanticLabel = Some(label),
      selected = selected,
      cursorOffset = Option.when(selected && typed)(label.length + 1 + caret.getOrElse(value.length)),
      segments = OverlaySegment(s"$label ") ::
        (if segments.nonEmpty then segments else List(OverlaySegment(value, joined = true))),
      layout = SurfacePaintLayout.Inline,
      labelCells = Some(labelCells),
      fieldInUse = selected
    )

  private[layout] def actionBox(
    label: String,
    actionId: SurfaceActionId,
    focusId: SurfaceFocusId,
    selected: Boolean,
    rect: LogicalPixelRect,
    tone: OverlayTone = OverlayTone.Normal
  ): SurfacePaintBox =
    SurfacePaintBox(
      kind = SurfacePaintKind.ActionItem,
      rect = rect,
      text = Some(label),
      focusId = Some(focusId),
      actionId = Some(actionId),
      semanticLabel = Some(label),
      selected = selected,
      tone = tone
    )

  /** Boxes one after another in `row` from `fromCells` in, each as wide as its text. */
  private[layout] def sideBySide(
    row: LogicalPixelRect,
    fromCells: Int,
    texts: List[String],
    measure: TextMeasure
  ): List[LogicalPixelRect] =
    val widths = texts.map(cellsOf(_, measure).toDouble)
    widths
      .scanLeft(row.x + fromCells)(_ + _ + gapCells(measure))
      .zip(widths)
      .map((x, width) => row.copy(x = x, width = width))

  private[layout] def rowRect(bounds: LogicalPixelRect, row: Int, height: Int = 1): LogicalPixelRect =
    LogicalPixelRect(
      bounds.x,
      bounds.y + row,
      bounds.width,
      math.min(height.toDouble, math.max(0.0, bounds.bottom - bounds.y - row))
    )

  private[layout] def clipBox(box: SurfacePaintBox, bounds: LogicalPixelRect): Option[SurfacePaintBox] =
    box.rect.intersection(bounds).map(clipped => box.copy(rect = clipped))

  private[layout] def logicalRect(x: Int, y: Int, width: Int, height: Int): LogicalPixelRect =
    LogicalPixelRect(x.toDouble, y.toDouble, width.toDouble, height.toDouble)
