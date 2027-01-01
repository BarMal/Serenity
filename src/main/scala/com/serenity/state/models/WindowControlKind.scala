package com.serenity.state.models

/** The minimise, maximise or restore, and close controls of a title bar the application draws. */
enum WindowControlKind(val accessibleName: String):
  case Minimize extends WindowControlKind("Minimize")
  case Maximize extends WindowControlKind("Maximize")
  case Restore  extends WindowControlKind("Restore")
  case Close    extends WindowControlKind("Close")
