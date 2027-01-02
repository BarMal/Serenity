package com.serenity.ui.theme

/** Whether a theme's page is light or dark. */
enum ThemeTone:
  case Light, Dark

/** A theme as the picker lists it; `tone` is `None` for one whose file could not be read. */
final case class ListedTheme(name: String, tone: Option[ThemeTone])
