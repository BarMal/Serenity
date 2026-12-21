package com.serenity.ui.skia

/** Which face of a family draws a font of the weight and slant asked for. A family reports only bold and italic as its
  * style flags, so one with a dozen non-bold weights has a dozen candidates; the weight decides among them the way CSS
  * font matching does, and a face of the wrong slant is used only when the family has none of the right one.
  *
  * The faces a font manager lists for a generic name such as `sans-serif` come from several families, best first, and a
  * weight says nothing across families: the family of the first face of the right slant is the one drawn, and the
  * weight is matched within it.
  *
  * A family can list several files of one style, and a file that maps no basic Latin codepoint to a glyph, such as a
  * Type1 file with a symbol encoding, draws none of its own glyphs from text; such a face is chosen only when nothing
  * else is listed.
  */
private[skia] object FaceChoice:

  final case class Candidate[A](face: A, weight: Int, italic: Boolean, family: String, mapsBasicLatin: Boolean = true)

  val RegularWeight = 400
  val BoldWeight    = 700

  def choose[A](candidates: Vector[Candidate[A]], bold: Boolean, italic: Boolean): Option[A] =
    val mapping   = candidates.filter(_.mapsBasicLatin)
    val usable    = if mapping.nonEmpty then mapping else candidates
    val sameSlant = usable.filter(_.italic == italic)
    val pool      = if sameSlant.nonEmpty then sameSlant else usable
    val target    = if bold then BoldWeight else RegularWeight
    val firstOf   = pool.headOption.map(_.family)
    pool
      .filter(candidate => firstOf.contains(candidate.family))
      .minByOption(candidate => preference(candidate.weight, target))
      .map(_.face)

  /** Smaller is better: the weights CSS tries first, nearest first. From regular to medium, `target` up to 500, then
    * lighter ones, then heavier; below regular, lighter then heavier; above medium, heavier then lighter.
    */
  private def preference(weight: Int, target: Int): (Int, Int) =
    if target >= RegularWeight && target <= 500 then
      if weight >= target && weight <= 500 then (0, weight)
      else if weight < target then (1, -weight)
      else (2, weight)
    else if target < RegularWeight then if weight <= target then (0, -weight) else (1, weight)
    else if weight >= target then (0, weight)
    else (1, -weight)
