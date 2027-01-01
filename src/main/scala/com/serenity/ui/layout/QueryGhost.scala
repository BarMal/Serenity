package com.serenity.ui.layout

/** What a query field shows after its caret, drawn by the painter where the typed text ends and cut with an ellipsis at
  * the field's edge.
  */
enum QueryGhost:

  /** The untyped rest of a label the query starts, muted. */
  case Rest(text: String)

  /** A label the query matched other than at its start: a muted arrow, then the label in the row's own colour. */
  case Elsewhere(label: String)

  /** A muted note in place of a label, such as that nothing matched. */
  case Notice(text: String)
