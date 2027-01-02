package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.testkit.TestFontSpecs
import com.serenity.text.{AllocationInChildJvm, AllocationProbe}
import com.serenity.ui.layout.CellMetrics
import com.serenity.ui.renderer.StyledFontCache
import org.jetbrains.skia.Surface

/** What a run of narrow text asks of the heap drawn on the grid and drawn in the font's own spacing, measured in a JVM
  * of its own with escape analysis off. In the shared test JVM the spaced draw, probed second, could be read before
  * escape analysis had removed what the grid draw's figure already lacked (#3404).
  */
object SkiaRenderSurfaceAllocationChild:

  private val metrics = CellMetrics(charWidth = 7, lineHeight = 13, ascent = 10)

  def surface(): SkiaRenderSurface =
    SkiaRenderSurface.retaining(
      Surface.Companion.makeRasterN32Premul(420, 260),
      metrics,
      TestFontSpecs.logical("Monospaced", 12),
      210,
      130,
      2.0,
      SkiaTextCaches.fresh(),
      StyledFontCache()
    )

  def main(args: Array[String]): Unit =
    val s = surface()
    // Spacing is switched on outside the probe, so both sides measure the one draw and nothing else (#3370).
    def drawn(): Option[Long] = AllocationProbe.allocatedBytes(s.putString(1, 2, "hello world"))
    val onGrid                = drawn()
    val spaced                = AtomicReference(Option.empty[Long])
    s.text.withFontSpacing(spaced.set(drawn()))
    System.out.println(AllocationInChildJvm.report(onGrid, spaced.get()))
    System.exit(0)

  /** `(on the grid, in the font's spacing)` in bytes; `None` on a JVM that cannot count per-thread allocation. */
  def measured(): Either[String, Option[(Long, Long)]] =
    AllocationInChildJvm.measured(getClass.getName.stripSuffix("$"))
