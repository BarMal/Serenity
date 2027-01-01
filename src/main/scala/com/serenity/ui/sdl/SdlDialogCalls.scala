package com.serenity.ui.sdl

import java.lang.foreign.{Arena, MemorySegment}

/** SDL's file dialogs. Each returns at once and reports through `callback`, perhaps from another thread, perhaps before
  * it returns. SDL copies `location` before returning, so it lives only for the call.
  */
final private[sdl] class SdlDialogCalls(calls: SdlCalls):
  import calls.{handle, scratch}
  import SdlFunction.*

  def showOpenFileDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowOpenFileDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        MemorySegment.NULL,
        0,
        cStringOrNull(area, location),
        false
      ): Unit
    )

  def showSaveFileDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowSaveFileDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        MemorySegment.NULL,
        0,
        cStringOrNull(area, location)
      ): Unit
    )

  def showOpenFolderDialog(
    callback: MemorySegment,
    userdata: MemorySegment,
    window: SdlWindow,
    location: Option[String]
  ): Unit =
    scratch(area =>
      handle(ShowOpenFolderDialog).invokeExact(
        callback,
        userdata,
        window.handle,
        cStringOrNull(area, location),
        false
      ): Unit
    )

  private def cStringOrNull(area: Arena, text: Option[String]): MemorySegment =
    text.fold(MemorySegment.NULL)(area.allocateFrom)
