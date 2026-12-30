package com.serenity.ui.terminal

/** Which press of a double or triple click a press is. AWT starts over once the pointer moves while the button is down,
  * as a hand does by a few pixels, so the presses are counted here from where and when each one was (#3297).
  */
private[terminal] object PressSeries:

  final case class Press(button: Int, x: Int, y: Int, atMillis: Long)

  final case class State(last: Option[(Press, Int)]):

    /** The count for a click of `button` that the toolkit counted as `toolkitCount`: that of the press it ends. */
    def clickCount(button: Int, toolkitCount: Int): Int =
      last.collect { case (press, count) if press.button == button => count }.fold(toolkitCount)(_.max(toolkitCount))

  val empty: State = State(None)

  /** GTK's default double-click distance. */
  private val MaxDistancePx = 5

  def pressed(state: State, press: Press, toolkitCount: Int, intervalMillis: Long): State =
    val counted = state.last.collect { case (last, count) if follows(last, press, intervalMillis) => count + 1 }
    State(Some((press, counted.getOrElse(1).max(toolkitCount))))

  private def follows(last: Press, next: Press, intervalMillis: Long): Boolean =
    next.button == last.button &&
      next.atMillis - last.atMillis <= intervalMillis &&
      math.abs(next.x - last.x) <= MaxDistancePx &&
      math.abs(next.y - last.y) <= MaxDistancePx
