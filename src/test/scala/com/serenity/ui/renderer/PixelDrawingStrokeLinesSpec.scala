package com.serenity.ui.renderer

import java.util.concurrent.atomic.AtomicReference

import com.serenity.MockRenderSurface
import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.PixelStrokes
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PixelDrawingStrokeLinesSpec extends AnyFlatSpec with Matchers:

  final private class BatchRecorder extends MockRenderSurface(100, 30):
    private val recorded = new AtomicReference(List.empty[(List[Int], RenderColor)])

    def batches: List[(List[Int], RenderColor)] = recorded.get()

    override def fillPixelRects(rects: IArray[Int], color: RenderColor): Unit =
      val _ = recorded.updateAndGet(_ :+ (rects.toList -> color))

  "A surface with no strokes of its own" should "fill the strokes' stepped rects in one batch" in {
    val surface = BatchRecorder()
    val lines   = IArray(2, 10, 12, 10, 0, 0, 4, 4)
    surface.strokeLines(lines, 2, RenderColor.White)
    surface.batches shouldBe List(PixelStrokes.steppedRects(lines, 2).toList -> RenderColor.White)
  }

  it should "fill nothing for no strokes" in {
    val surface = BatchRecorder()
    surface.strokeLines(IArray.empty[Int], 2, RenderColor.White)
    surface.batches shouldBe empty
  }
