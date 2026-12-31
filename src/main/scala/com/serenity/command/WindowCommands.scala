package com.serenity.command

/** The commands a window's title bar runs, named so a drawn title bar's controls run the very ones the command runner
  * lists: minimise, maximise or restore, and quit, which is what closing the window asks for.
  */
object WindowCommands:

  val minimize: Command = Command.typed(
    "minimize-window",
    "Minimise the window.",
    CommandIntent.View(ViewIntent.MinimizeWindow),
    CommandCategory.View,
    label = "Minimize Window"
  )

  val toggleMaximize: Command = Command.typed(
    "toggle-maximize-window",
    "Maximise the window, or restore it to the size it had.",
    CommandIntent.View(ViewIntent.ToggleMaximizeWindow),
    CommandCategory.View,
    label = "Maximize/Restore Window"
  )

  val quit: Command = Command.typed(
    "quit",
    "Quit the application.",
    CommandIntent.Lifecycle(LifecycleIntent.QuitApp),
    CommandCategory.File,
    label = "Quit"
  )
