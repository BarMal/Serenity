package com.serenity.state.manager

import com.serenity.command.{Command, VersionHistoryCommands}
import com.serenity.config.CornerPosition
import com.serenity.state.models.*

/** The read-only preview Browse Versions shows of the highlighted version (#1208): one panel in the top-right corner
  * that never takes focus, so the picker keeps the keys. It lives only while the picker is open.
  */
private[manager] object VersionPreview:

  val closeCommand: Command = VersionHistoryCommands.closePreview

  /** `read`, a version of buffer `bufferId`, shown as the preview from the line the buffer's caret is on. Nothing
    * changes once the picker has closed: a preview read too late for it has nothing to sit beside.
    */
  def shown(state: AppState, bufferId: BufferId, read: Buffer): AppState =
    if !pickerOpen(state) then state
    else
      val firstLine = state.persisted.buffers
        .get(bufferId)
        .flatMap(_.editing.cursorPositions.headOption)
        .fold(0)(_.line)
        .min(math.max(0, read.document.content.lineCount - 1))
      val content = SurfaceContent.VersionPreview(titleOf(state, bufferId), read, firstLine)
      state.runtime.uiSurfaces.find(isPreview) match
        case Some(existing) =>
          state.copy(runtime =
            state.runtime.copy(uiSurfaces =
              state.runtime.uiSurfaces.map(surface =>
                if surface.id == existing.id then surface.copy(content = content) else surface
              )
            )
          )
        case None =>
          val (withId, surfaceId) = state.allocateSurfaceId
          val surface = UiSurface(
            surfaceId,
            content,
            SurfacePresentation.Floating(None, SurfacePlacement.Corner(CornerPosition.TopRight))
          )
          withId.copy(runtime = withId.runtime.copy(uiSurfaces = withId.runtime.uiSurfaces :+ surface))

  def closed(state: AppState): AppState =
    if !state.runtime.uiSurfaces.exists(isPreview) then state
    else state.copy(runtime = state.runtime.copy(uiSurfaces = state.runtime.uiSurfaces.filterNot(isPreview)))

  private def isPreview(surface: UiSurface): Boolean =
    surface.content match
      case SurfaceContent.VersionPreview(_, _, _) => true
      case _                                      => false

  private def pickerOpen(state: AppState): Boolean =
    state.runtime.uiSurfaces.exists(_.content match
      case SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)) => picker.title == VersionHistoryCommands.Label
      case _                                                      => false)

  /** The file's name and the highlighted row's label, which says when the version was kept or what it was named. */
  private def titleOf(state: AppState, bufferId: BufferId): String =
    val name = state.persisted.buffers
      .get(bufferId)
      .flatMap(_.document.filePath)
      .flatMap(path => Option(path.getFileName).map(_.toString))
    val row = state.runtime.uiSurfaces.collectFirst {
      case UiSurface(_, SurfaceContent.ModalWorkflow(Modal.ListPicker(picker)), _, _)
          if picker.title == VersionHistoryCommands.Label =>
        picker.selectedChoice.map(_.label)
    }.flatten
    (name.toList ++ row.toList).mkString(" \u00b7 ")
