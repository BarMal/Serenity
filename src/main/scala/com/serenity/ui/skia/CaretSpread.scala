package com.serenity.ui.skia

/** A caret for every character from where each cluster starts: the characters inside a cluster share its width evenly,
  * so a caret can still land between them.
  */
private[skia] object CaretSpread:

  /** `starts` holds each character's cluster origin, NaN inside a cluster; `end` is the trailing edge. */
  def carets(length: Int, starts: Array[Float], end: Float): Array[Float] =
    val carets = new Array[Float](length + 1)
    @annotation.tailrec
    def nextOrigin(from: Int): Int =
      if from < length && java.lang.Float.isNaN(starts(from)) then nextOrigin(from + 1) else from
    @annotation.tailrec
    def spread(from: Int, index: Int, until: Int): Unit =
      if index < until then
        val startX = starts(from)
        val endX   = if until >= length then end else starts(until)
        carets(index) = startX + (endX - startX) * (index - from) / (until - from)
        spread(from, index + 1, until)
    @annotation.tailrec
    def fromOrigin(from: Int): Unit =
      if from < length then
        val until = nextOrigin(from + 1)
        spread(from, from, until)
        fromOrigin(until)
    fromOrigin(nextOrigin(0))
    carets(length) = end
    carets
