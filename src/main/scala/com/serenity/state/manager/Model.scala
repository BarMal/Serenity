package com.serenity.state.manager

import com.serenity.state.models.AppState
import com.serenity.state.undo.UndoState

/** Everything the dispatcher owns and the renderer reads (#1697), held in one `Ref` so a change spanning several parts
  * commits in one write and a reader always sees one consistent snapshot.
  *
  * `commits` counts the writes that committed a new app state, set by `ModelCommit` and never by a transition, so that
  * a reader can tell which of them a model it read includes (#3039). A rejected write or one that leaves the app state
  * as it was does not count, so it leaves the model equal to what it was. Derived caches key on `app`, which it is not
  * part of.
  */
final case class Model(app: AppState, undo: UndoState, commits: Long = 0L)
