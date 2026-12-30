package com.serenity.state.models

/** Builds the mode/tab corner widget's tab list (issue #1307) from the same buffer-order and focus data the editor
  * itself uses -- there is no separate "open tabs" state to keep in sync.
  */
object TabListContent:

  def build(state: AppState): SurfaceContent.TabList =
    val entries = state.persisted.bufferOrder.flatMap { bufferId =>
      state.persisted.buffers
        .get(bufferId)
        .map(buffer =>
          TabListEntry(bufferId, titleFor(buffer), buffer.document.isDirty, isPreview = isPreview(state, buffer))
        )
    }
    SurfaceContent.TabList(entries, state.focusedBufferId)

  /** The tab strip's entries: numbered in place of their names when tabs carry none. */
  def forStrip(state: AppState): SurfaceContent.TabList =
    val list = build(state)
    if state.persisted.config.interfaceConfig.fileNamePlaces.tab then list
    else list.copy(entries = list.entries.zipWithIndex.map((entry, index) => entry.copy(label = Some(s"${index + 1}"))))

  private def isPreview(state: AppState, buffer: Buffer): Boolean =
    state.runtime.previewTab.exists(tab =>
      tab.bufferId == buffer.id && tab.contentVersion == buffer.document.contentVersion
    )

  /** Mirrors `RendererPaneChrome.renderHeader`'s title, minus its own "- unsaved" text suffix: the widget carries dirty
    * state as its own field, rendered as a persistent glyph rather than appended text (issue #1307's own ask).
    */
  private def titleFor(buffer: Buffer): String =
    buffer.document.filePath.map(_.getFileName.toString).getOrElse(s"Buffer ${buffer.id.value}")
