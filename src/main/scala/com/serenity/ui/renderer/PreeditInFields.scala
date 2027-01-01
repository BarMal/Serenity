package com.serenity.ui.renderer

import com.serenity.state.models.FieldPreedit
import com.serenity.ui.layout.{OverlaySegment, ResolvedSurfaceComposition, ShownPreedit, SurfacePaintBox}

/** Puts the text an input method is composing into the field it is composed over (#2349), for the frame only. */
private[renderer] object PreeditInFields:

  private val HiddenFilterLabel = " search:"

  /** `composition` with `preedit` at its caret. A surface can show a caret in a filter and another in the value being
    * edited below it; typing goes to the value. `hiddenFilter` says the surface takes typing into a filter it shows
    * only once there is something in it, after its first row's text.
    */
  def shownIn(
    composition: ResolvedSurfaceComposition,
    preedit: FieldPreedit,
    hiddenFilter: Boolean = false
  ): ResolvedSurfaceComposition =
    val boxes = composition.paintBoxes.map(_.copy(completion = None))
    boxes.lastIndexWhere(_.cursorOffset.isDefined) match
      case -1 if hiddenFilter && boxes.nonEmpty =>
        composition.copy(paintBoxes = boxes.updated(0, afterFilterLabel(boxes(0), preedit)))
      case -1    => composition.copy(paintBoxes = boxes)
      case index => composition.copy(paintBoxes = boxes.updated(index, atCaret(boxes(index), preedit)))

  private def atCaret(box: SurfacePaintBox, preedit: FieldPreedit): SurfacePaintBox =
    val text  = box.text.getOrElse("")
    val caret = box.cursorOffset.getOrElse(text.length).max(0).min(text.length)
    val place = placeIn(box.segments, text, caret)
    holding(
      box.copy(
        text = Some(insertedAt(text, caret, preedit.text)),
        segments = place.fold(box.segments) { (index, offset) =>
          val segment = box.segments(index)
          box.segments.updated(index, segment.copy(text = insertedAt(segment.text, offset, preedit.text)))
        }
      ),
      caret,
      preedit,
      after = place.fold(text.drop(caret))((index, offset) => box.segments(index).text.drop(offset)),
      segment = place.map(_._1)
    )

  private def afterFilterLabel(box: SurfacePaintBox, preedit: FieldPreedit): SurfacePaintBox =
    val label = box.text.getOrElse("") + HiddenFilterLabel
    val segments =
      box.segments.dropRight(1) ++ box.segments.lastOption.map(last => last.copy(text = last.text + HiddenFilterLabel))
    holding(
      box.copy(text = Some(s"$label ${preedit.text}"), segments = segments :+ OverlaySegment(preedit.text)),
      label.length + 1,
      preedit,
      after = "",
      segment = Some(segments.size)
    )

  private def holding(
    box: SurfacePaintBox,
    start: Int,
    preedit: FieldPreedit,
    after: String,
    segment: Option[Int]
  ): SurfacePaintBox =
    val length = preedit.text.length
    box.copy(
      cursorOffset = Some(start + preedit.caret.getOrElse(length).max(0).min(length)),
      preedit = Some(ShownPreedit(start, start + length, preedit.clauses, after, segment))
    )

  /** The segment the caret is in and how far into it. A row whose segments do not spell its text is a setting, whose
    * value is the selected segment, or a path with its head elided, whose end is the last one; either takes typing at
    * its end.
    */
  private def placeIn(segments: List[OverlaySegment], text: String, caret: Int): Option[(Int, Int)] =
    if OverlaySegment.spelled(segments) == text then
      val starts = OverlaySegment.starts(segments)
      val index  = starts.zip(segments).lastIndexWhere((start, _) => start <= caret)
      segments.lift(index).map(segment => index -> (caret - starts(index)).min(segment.text.length))
    else
      val index = if segments.exists(_.joined) then segments.size - 1 else segments.lastIndexWhere(_.selected)
      segments.lift(index).map(segment => index -> segment.text.length)

  private def insertedAt(text: String, offset: Int, inserted: String): String =
    text.take(offset) + inserted + text.drop(offset)
