package com.serenity.ui.layout

import com.serenity.state.models.*
import com.serenity.ui.layout.ModalSurfaceComposition.{
  actionBox,
  inputBox,
  labelCells,
  logicalRect,
  plan,
  rowRect,
  textBox
}

/** Replace: its two fields, then what to do and where under what is typed in them, then what it did. */
private[layout] object ReplaceComposition:

  private val FieldRows = 2
  private val SpareRows = 1

  def frameHeight(workflow: ReplaceWorkflowState, actionRows: Int, wrap: ModalWrap): Int =
    SurfaceFrameLayout.DefaultBorderCells * 2 + FieldRows + actionRows * 2 + SpareRows +
      workflow.statusMessage.fold(0)(wrap.lines(_).size)

  def forReplace(
    workflow: ReplaceWorkflowState,
    frameRect: LayoutRect,
    targetRows: Int,
    measure: TextMeasure
  ): ResolvedSurfaceComposition =
    val content    = SurfaceFrameLayout(frameRect).contentRect
    val bounds     = logicalRect(content.x, content.y, content.width, content.height)
    val actionRows = math.max(1, targetRows)
    val labels     = labelCells(List("Find", "Replace"), measure)
    def field(label: String, value: String, id: String, row: Int, is: ReplaceWorkflowField) =
      inputBox(
        label,
        value,
        SurfaceFocusId(id),
        rowRect(bounds, row),
        labelCells = labels,
        selected = workflow.activeField == is
      )
    def choices(row: Int, items: List[(String, String, Boolean)]) =
      ModalSurfaceComposition
        .sideBySide(rowRect(bounds, row, actionRows), labels, items.map(_._1), measure)
        .zip(items)
        .map {
          case (rect, (label, id, selected)) =>
            actionBox(label, SurfaceActionId(id), SurfaceFocusId(id), selected, rect)
        }
    val fields = List(
      field("Find", workflow.findText, "find", 0, ReplaceWorkflowField.Find),
      field("Replace", workflow.replacementText, "replace", 1, ReplaceWorkflowField.ReplaceWith)
    )
    val actions = choices(
      FieldRows,
      List(
        ("Replace Next", "replace-next", workflow.selectedAction == ReplaceWorkflowAction.ReplaceNext),
        ("Replace All", "replace-all", workflow.selectedAction == ReplaceWorkflowAction.ReplaceAll)
      )
    )
    val scopes = choices(
      FieldRows + actionRows,
      List(
        ("Current Buffer", "current-buffer", workflow.selectedScope == ReplaceWorkflowScope.CurrentBuffer),
        ("Selection", "replace-selection", workflow.selectedScope == ReplaceWorkflowScope.Selection)
      )
    )
    val status = workflow.statusMessage.toList
      .flatMap(ModalWrap.ofContent(content.width, measure).lines)
      .zipWithIndex
      .map((line, offset) =>
        textBox(line, rowRect(bounds, FieldRows + actionRows * 2 + offset), continuesLine = offset > 0)
      )
    plan(bounds, fields ++ actions ++ scopes ++ status)
