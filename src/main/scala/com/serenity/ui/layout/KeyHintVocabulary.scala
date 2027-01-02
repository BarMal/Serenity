package com.serenity.ui.layout

/** The one set of words every command-runner surface uses for its keys, so the palette and the settings surface read as
  * one thing: the arrows move, Enter does the selected row's action, Esc goes back (or closes at the root), and the
  * side arrows change an option in place.
  */
object KeyHintVocabulary:

  private val Move      = "↑↓ move"
  private val Change    = "←→ change"
  private val Separator = " • "
  private val Complete  = "Tab complete"

  /** `hints` with the key that takes an inline completion into the query. */
  def completing(hints: String): String = hints + Separator + Complete

  def browse(enterAction: String, escapeAction: String, changesOptions: Boolean = false): String =
    browseRow(Some(enterAction), escapeAction, changesOptions)

  /** [[browse]] for a row where Enter may do nothing: then Enter is left out rather than named wrongly. */
  def browseRow(enterAction: Option[String], escapeAction: String, changesOptions: Boolean): String =
    (List(Move) ++ enterAction.map(action => s"Enter $action") ++ List(s"Esc $escapeAction") ++
      Option.when(changesOptions)(Change)).mkString(Separator)

  /** What each key does, the keys by the names they are shown by. */
  def keys(hints: List[(String, String)]): String =
    hints.map((key, does) => s"${short(key)} $does").mkString(Separator)

  private def short(key: String): String =
    key match
      case "Escape" => "Esc"
      case "Down"   => "↓"
      case other    => other

  val editing: String   = List("Type to edit", "Enter save", "Esc cancel").mkString(Separator)
  val recording: String = "Esc cancel"

  /** The transient footer: the same words as [[browse]] plus where the selection sits in the list. */
  def footer(enterAction: Option[String], escapeAction: String, position: Int, count: Int): String =
    s"${browseRow(enterAction, escapeAction, changesOptions = false)}$Separator$position/${count.max(1)}"
