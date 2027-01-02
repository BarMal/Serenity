package com.serenity.ui.layout

import com.serenity.ui.layout.TextCaretMeasurement.ColumnFontRun

private[layout] object FontRunEdges:

  /** The columns `runs` start and end at, in the order they are listed. */
  def of(runs: Vector[ColumnFontRun]): Array[Int] =
    val edges = new Array[Int](2 * runs.length)
    runs.indices.foreach { index =>
      edges(2 * index) = runs(index).startColumn
      edges(2 * index + 1) = runs(index).endColumn
    }
    edges
