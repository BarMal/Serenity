package com.serenity.config

/** Where the active document's file name shows, each switched on its own. The status line's place is its `title`
  * segment (`status.segments`).
  */
final case class FileNamePlaces(paneHeader: Boolean = true, tab: Boolean = true, windowTitle: Boolean = true)
