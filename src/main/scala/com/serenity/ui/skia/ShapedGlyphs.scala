package com.serenity.ui.skia

import org.jetbrains.skia.shaper.{RunHandler, RunInfo}
import org.jetbrains.skia.{Font, Point}

/** Collects the glyph ids, x positions and source clusters of each shaped run, left to right. */
final private class GlyphCollector extends RunHandler:
  private val glyphIds     = scala.collection.mutable.ArrayBuilder.ofShort()
  private val glyphXs      = scala.collection.mutable.ArrayBuilder.ofFloat()
  private val glyphYs      = scala.collection.mutable.ArrayBuilder.ofFloat()
  private val glyphLevels  = scala.collection.mutable.ArrayBuilder.ofByte()
  private val glyphCluster = scala.collection.mutable.ArrayBuilder.ofInt()
  private val penX         = new Array[Float](1)

  /** Whether any glyph sat off the baseline, and the bidi level of the first glyph with whether another differed: what
    * decides, as the glyphs come, whether the shaping needs an offset or a level per glyph.
    */
  private val offBaseline  = new Array[Boolean](1)
  private val firstLevel   = Array(-1)
  private val levelsDiffer = new Array[Boolean](1)

  /** The advance of everything committed so far. */
  def width: Float = penX(0)

  lazy val glyphs: Array[Short] = glyphIds.result()
  lazy val xs: Array[Float]     = glyphXs.result()
  lazy val ys: Array[Float]     = glyphYs.result()

  /** The bidi level of the run each glyph was shaped in; odd levels read right to left. */
  lazy val levels: Array[Byte]  = glyphLevels.result()
  lazy val clusters: Array[Int] = glyphCluster.result()

  /** What the shaping came to, without the builders that gathered it: a builder keeps the over-sized buffer it grew
    * into, so a collector held in a memo holds every glyph twice.
    */
  def frozen: ShapedGlyphs =
    ShapedGlyphs.of(
      glyphs,
      xs,
      ys,
      levels,
      clusters,
      width,
      offBaseline(0),
      levelsDiffer(0),
      math.max(firstLevel(0), 0).toByte
    )

  def beginLine(): Unit            = ()
  def runInfo(info: RunInfo): Unit = freeFontCopy(info)
  def commitRunInfo(): Unit        = ()
  def commitLine(): Unit           = ()

  def runOffset(info: RunInfo): Point =
    freeFontCopy(info)
    Point(penX(0), 0f)

  def commitRun(info: RunInfo, runGlyphs: Array[Short], positions: Array[Point], runClusters: Array[Int]): Unit =
    glyphIds.addAll(runGlyphs)
    positions.foreach { position =>
      glyphXs.addOne(position.getX)
      glyphYs.addOne(position.getY)
      if position.getY != 0.0f then offBaseline(0) = true
    }
    glyphCluster.addAll(runClusters)
    val level = info.getBidiLevel
    if runGlyphs.nonEmpty then
      if firstLevel(0) < 0 then firstLevel(0) = level else if firstLevel(0) != level then levelsDiffer(0) = true
    runGlyphs.foreach(_ => glyphLevels.addOne(level.toByte))
    penX(0) += info.getAdvanceX
    freeFontCopy(info)

  /** Skiko copies the run's font for each callback and only forgets the pointer afterwards, so the copy, and the
    * reference it holds to its typeface, would never be freed (`RunInfo::toJava`). The pointer is cleared so that
    * nothing can reach the freed font.
    */
  private def freeFontCopy(info: RunInfo): Unit =
    val copy = info.get_fontPtr()
    if copy != 0L then
      info.set_fontPtr(0L)
      new Font(copy).close()

/** One shaping's glyphs, their x positions and source clusters, and its advance. A y offset or bidi level that is the
  * same for every glyph, as it is for almost all text, is not held per glyph: `offsets` and `mixedLevels` are empty
  * then.
  */
final private[skia] case class ShapedGlyphs(
    glyphs: Array[Short],
    xs: Array[Float],
    clusters: Array[Int],
    width: Float,
    offsets: Array[Float],
    mixedLevels: Array[Byte],
    level: Byte
):

  def yOf(glyph: Int): Float    = if offsets.isEmpty then 0.0f else offsets(glyph)
  def levelOf(glyph: Int): Byte = if mixedLevels.isEmpty then level else mixedLevels(glyph)

private[skia] object ShapedGlyphs:

  private val NoOffsets = new Array[Float](0)
  private val NoLevels  = new Array[Byte](0)

  def of(
    glyphs: Array[Short],
    xs: Array[Float],
    ys: Array[Float],
    levels: Array[Byte],
    clusters: Array[Int],
    width: Float,
    offBaseline: Boolean,
    levelsDiffer: Boolean,
    level: Byte
  ): ShapedGlyphs =
    ShapedGlyphs(
      glyphs,
      xs,
      clusters,
      width,
      if offBaseline then ys else NoOffsets,
      if levelsDiffer then levels else NoLevels,
      level
    )
