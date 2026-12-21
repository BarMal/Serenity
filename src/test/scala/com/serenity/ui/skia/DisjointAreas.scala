package com.serenity.ui.skia

import scala.util.Random

import com.serenity.ui.renderer.DeviceArea

/** Areas for [[RasterCopyPlan.disjoint]] to work on, and the algorithm it replaced, shared by
  * [[RasterCopyPlanDisjointSpec]] and the JVM [[RasterCopyPlanAllocationChild]] measures them in.
  */
private[skia] object DisjointAreas:

  /** The algorithm `disjoint` had before it became a sweep, kept as the reference its output is held to. */
  object Reference:

    def disjoint(areas: List[DeviceArea]): List[DeviceArea] =
      val present = areas.filterNot(_.isEmpty)
      val edges   = present.flatMap(area => List(area.top, area.top + area.height)).distinct.sorted
      val bands = edges.zip(edges.drop(1)).flatMap { (top, bottom) =>
        val spans = joined(
          present
            .filter(area => area.top < bottom && area.top + area.height > top)
            .map(area => (area.left, area.left + area.width))
            .sorted
        )
        Option.when(spans.nonEmpty)(Band(top, bottom, spans))
      }
      stacked(
        bands
          .foldLeft(List.empty[Band]) {
            case (latest :: earlier, band) if latest.bottom == band.top && latest.spans == band.spans =>
              latest.copy(bottom = band.bottom) :: earlier
            case (done, band) => band :: done
          }
          .reverse
          .flatMap(band =>
            band.spans.map((left, right) => DeviceArea(left, band.top, right - left, band.bottom - band.top))
          )
      )

    private def stacked(areas: List[DeviceArea]): List[DeviceArea] =
      areas
        .sortBy(area => (area.left, area.width, area.top))
        .foldLeft(List.empty[DeviceArea]) {
          case (latest :: earlier, area)
              if latest.left == area.left && latest.width == area.width && latest.top + latest.height == area.top =>
            latest.copy(height = latest.height + area.height) :: earlier
          case (done, area) => area :: done
        }
        .reverse

    final private case class Band(top: Int, bottom: Int, spans: List[(Int, Int)])

    private def joined(sorted: List[(Int, Int)]): List[(Int, Int)] =
      sorted
        .foldLeft(List.empty[(Int, Int)]) {
          case ((left, right) :: earlier, (nextLeft, nextRight)) if nextLeft <= right =>
            (left, right.max(nextRight)) :: earlier
          case (done, span) => span :: done
        }
        .reverse

  def anyAreas(random: Random, count: Int, width: Int, height: Int): List[DeviceArea] =
    List.fill(count)(
      DeviceArea(
        random.nextInt(width),
        random.nextInt(height),
        random.nextInt(width / 3) - 2,
        random.nextInt(height / 3) - 2
      )
    )

  /** Lines of text with a squiggle under each of many words, as a typing frame records them, besides larger areas. */
  def squiggles(random: Random, lines: Int, perLine: Int): List[DeviceArea] =
    val underlines = for
      line <- 0 until lines
      word <- 0 until perLine
      if random.nextInt(4) != 0
    yield DeviceArea(8 + word * 30 + random.nextInt(6), 14 + line * 18, 2 + random.nextInt(24), 1 + random.nextInt(2))
    underlines.toList ++ List(DeviceArea(0, 0, 900, 12), DeviceArea(880, 0, 20, 600), DeviceArea(0, 580, 900, 20))

  /** What a typing frame records on prose the dictionary flags throughout: each line underlined end to end, bar a gap.
    */
  def runsOfSquiggles(random: Random, lines: Int, perLine: Int): List[DeviceArea] =
    val underlines = for
      line <- 0 until lines
      gap = random.nextInt(perLine)
      word <- 0 until perLine
      if word != gap
    yield DeviceArea(8 + word * 30, 14 + line * 18, 30 + random.nextInt(3), 1)
    underlines.toList ++ List(DeviceArea(0, 0, 900, 12), DeviceArea(880, 0, 20, 600), DeviceArea(0, 580, 900, 20))
