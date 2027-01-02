package com.serenity.ui.renderer

import com.serenity.ui.layout.{OverlayTone, SurfacePaintBox, SurfacePaintLayout}

/** A field whose label has a column of its own, as the two boxes it is drawn as. The composition keeps them one box, so
  * a click on the label is a click on the field.
  */
private[renderer] object LabelledField:

  def drawnAs(box: SurfacePaintBox): List[SurfacePaintBox] =
    (for
      cells <- box.labelCells
      label <- box.segments.headOption
      text  <- box.text
    yield
      val column    = cells.toDouble.min(box.rect.width)
      val labelEnds = label.text.length
      List(
        box.copy(
          rect = box.rect.copy(width = column),
          text = Some(label.text.stripTrailing),
          segments = Nil,
          layout = SurfacePaintLayout.Plain,
          tone = OverlayTone.Muted,
          cursorOffset = None,
          preedit = None,
          labelCells = None
        ),
        box.copy(
          rect = box.rect.copy(x = box.rect.x + column, width = box.rect.width - column),
          text = Some(text.drop(labelEnds)),
          segments = box.segments.drop(1),
          cursorOffset = box.cursorOffset.map(_ - labelEnds),
          preedit = box.preedit.map(shown => shown.shifted(-labelEnds).copy(segment = shown.segment.map(_ - 1))),
          labelCells = None
        )
      )
    ).getOrElse(List(box))
