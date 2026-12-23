package com.serenity.ui.renderer

import com.serenity.state.models.{CompositionClause, FieldPreedit, SurfaceId}
import com.serenity.ui.layout.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The pre-edit put into the box that holds the caret (#2349). */
class FieldPreeditSpec extends AnyFlatSpec with Matchers:

  private val rect = LogicalPixelRect(0, 0, 40, 1)

  private def preedit(text: String, clauses: List[CompositionClause] = Nil, caret: Option[Int] = None) =
    FieldPreedit(SurfaceId("field"), text, clauses, caret)

  private def composition(boxes: SurfacePaintBox*): ResolvedSurfaceComposition =
    ResolvedSurfaceComposition(rect, SurfaceIntrinsicSize(40, 1), boxes.toList, Nil, Nil)

  private def field(text: String, caret: Int, segments: List[OverlaySegment] = Nil): SurfacePaintBox =
    SurfacePaintBox(
      SurfacePaintKind.TextInput,
      rect,
      text = Some(text),
      semanticLabel = Some(text),
      cursorOffset = Some(caret),
      segments = segments
    )

  "A pre-edit" should "go in at the caret, with the caret after it" in {
    val clauses = List(CompositionClause(0, 2, selected = true))
    val shown   = PreeditInFields.shownIn(composition(field("abcd", 2)), preedit("かな", clauses)).paintBoxes.head
    shown.text shouldBe Some("abかなcd")
    shown.cursorOffset shouldBe Some(4)
    shown.preedit shouldBe Some(ShownPreedit(2, 4, clauses, after = "cd", segment = None))
  }

  it should "put the caret where the input method has it" in {
    val shown = PreeditInFields.shownIn(composition(field("abcd", 2)), preedit("かな", caret = Some(1))).paintBoxes.head
    shown.cursorOffset shouldBe Some(3)
  }

  it should "go into the segment the caret is in, and leave the label alone" in {
    val box   = field("Find ab", 6, List(OverlaySegment("Find"), OverlaySegment("ab")))
    val shown = PreeditInFields.shownIn(composition(box), preedit("か")).paintBoxes.head
    shown.text shouldBe Some("Find aかb")
    shown.segments.map(_.text) shouldBe List("Find", "aかb")
  }

  it should "go into the value being edited when the row's segments do not spell its text" in {
    val box = field(
      "Size: points 12 (default: 14)",
      15,
      List(
        OverlaySegment("Size"),
        OverlaySegment("points"),
        OverlaySegment("12", selected = true),
        OverlaySegment("(default: 14)")
      )
    )
    val shown = PreeditInFields.shownIn(composition(box), preedit("か")).paintBoxes.head
    shown.text shouldBe Some("Size: points 12か (default: 14)")
    shown.segments.map(_.text) shouldBe List("Size", "points", "12か", "(default: 14)")
  }

  it should "keep the name the row is known by" in {
    PreeditInFields.shownIn(composition(field("ab", 2)), preedit("か")).paintBoxes.head.semanticLabel shouldBe Some("ab")
  }

  it should "leave a surface with no caret as it was" in {
    val plain = composition(field("ab", 0).copy(cursorOffset = None))
    PreeditInFields.shownIn(plain, preedit("か")) shouldBe plain
  }

  it should "go into the field being edited rather than a filter above it" in {
    val shown = PreeditInFields.shownIn(composition(field("search: ", 8), field("12", 2)), preedit("か"))
    shown.paintBoxes.map(_.text) shouldBe List(Some("search: "), Some("12か"))
  }

  it should "stand where the filter will be on a surface that shows an empty one as nothing" in {
    val header = field("Settings > Fonts", 0, List(OverlaySegment("Settings >"), OverlaySegment("Fonts")))
      .copy(cursorOffset = None)
    val shown =
      PreeditInFields.shownIn(composition(header), preedit("か"), hiddenFilter = true).paintBoxes.head
    shown.text shouldBe Some("Settings > Fonts search: か")
    shown.segments.map(_.text) shouldBe List("Settings >", "Fonts search:", "か")
    shown.preedit shouldBe Some(ShownPreedit(25, 26, Nil, after = "", segment = Some(2)))
    shown.cursorOffset shouldBe Some(26)
  }
