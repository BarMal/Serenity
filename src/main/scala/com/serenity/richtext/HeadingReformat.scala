package com.serenity.richtext

/** Frees headings of the direct formatting their text carries as a whole, so the heading definition shows again
  * (#2628).
  *
  * A heading's definition is the base of its look and a run's own size, family, colour and marks win over it, so a
  * heading imported with direct formatting keeps that look when the definition changes. Reformatting removes a
  * formatting value from a heading only when every text run of the heading has it, which is what an import produces for
  * a heading set as a whole; emphasis on part of a heading is the author's and stays, as do links, raw properties and
  * inline atoms. A heading's own alignment goes too, so it takes its level's.
  */
/** A heading's look its level sets unless the heading carries a value of its own. */
enum HeadingProperty:
  case Size, Family, Colour, Bold, Italic, Underline, Alignment

object HeadingProperty:
  val all: Set[HeadingProperty] = values.toSet

object HeadingReformat:

  /** How many headings changed and how many formatting values were removed from them in all. */
  final case class Report(headings: Int, attributes: Int):
    def isEmpty: Boolean = headings == 0

  object Report:
    val none: Report = Report(headings = 0, attributes = 0)

  final case class Result(document: RichTextDocument, report: Report)

  /** What a heading carries of its own: each value every text run of it has, and its paragraph's own alignment. */
  final case class OwnValues(
      fontSize: Option[Float],
      fontFamily: Option[String],
      colour: Option[String],
      marks: Set[InlineMark],
      alignment: Option[ParagraphAlignment]
  )

  /** A formatting value of a run: `value` is what the run has of it, if anything, and `cleared` is the style without
    * it.
    */
  final private case class Attribute(
      property: HeadingProperty,
      value: RichTextStyle => Option[String],
      cleared: RichTextStyle => RichTextStyle
  )

  private def mark(property: HeadingProperty, which: InlineMark): Attribute =
    Attribute(property, style => Option.when(style.marks.contains(which))(which.toString), _.withoutMark(which))

  private val attributes: List[Attribute] = List(
    Attribute(HeadingProperty.Size, _.fontSize.map(_.toString), _.copy(fontSize = None)),
    Attribute(HeadingProperty.Family, _.fontFamily, _.copy(fontFamily = None)),
    Attribute(HeadingProperty.Colour, _.color, _.copy(color = None)),
    mark(HeadingProperty.Bold, InlineMark.Bold),
    mark(HeadingProperty.Italic, InlineMark.Italic),
    mark(HeadingProperty.Underline, InlineMark.Underline)
  )

  private def isText(run: RichTextRun): Boolean = run.atom.isEmpty && !run.isEmpty

  private def sharedByAll(attribute: Attribute, styles: List[RichTextStyle]): Boolean =
    styles.headOption.map(attribute.value) match
      case Some(first @ Some(_)) => styles.forall(attribute.value(_) == first)
      case _                     => false

  private def textStyles(paragraph: RichTextParagraph): List[RichTextStyle] =
    paragraph.runs.filter(isText).map(_.style)

  def ownValues(paragraph: RichTextParagraph): OwnValues =
    val styles = textStyles(paragraph)
    val shared = attributes.filter(sharedByAll(_, styles)).map(_.property).toSet
    val first  = styles.headOption
    OwnValues(
      fontSize = first.flatMap(_.fontSize).filter(_ => shared(HeadingProperty.Size)),
      fontFamily = first.flatMap(_.fontFamily).filter(_ => shared(HeadingProperty.Family)),
      colour = first.flatMap(_.color).filter(_ => shared(HeadingProperty.Colour)),
      marks = Set(
        HeadingProperty.Bold      -> InlineMark.Bold,
        HeadingProperty.Italic    -> InlineMark.Italic,
        HeadingProperty.Underline -> InlineMark.Underline
      ).collect { case (property, mark) if shared(property) => mark },
      alignment = paragraph.alignment
    )

  /** `paragraph` with the `properties` its text has as a whole, and its own alignment if that is one of them, removed,
    * and how many values that was. Anything that is not a heading, and a heading with nothing to remove, comes back as
    * it is.
    */
  private[richtext] def reformat(
    paragraph: RichTextParagraph,
    properties: Set[HeadingProperty] = HeadingProperty.all
  ): (RichTextParagraph, Int) =
    paragraph.role match
      case ParagraphRole.Heading(_) if !paragraph.isOpaqueBlock =>
        val removed = attributes.filter(attribute =>
          properties(attribute.property) && sharedByAll(attribute, textStyles(paragraph))
        )
        val alignment = if properties(HeadingProperty.Alignment) && paragraph.alignment.isDefined then 1 else 0
        if removed.isEmpty && alignment == 0 then (paragraph, 0)
        else
          val stripped = paragraph.runs.map { run =>
            if isText(run) then
              run.copy(style = removed.foldLeft(run.style)((style, attribute) => attribute.cleared(style)))
            else run
          }
          val aligned = if alignment == 1 then None else paragraph.alignment
          (paragraph.copy(runs = stripped, alignment = aligned).normalized, removed.size + alignment)
      case _ => (paragraph, 0)
