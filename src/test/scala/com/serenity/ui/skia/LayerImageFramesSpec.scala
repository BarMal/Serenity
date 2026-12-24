package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.{Bitmap, Paint, Rect, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The two surfaces a window's image frames are painted on in turn (#2489): a frame never paints the surface whose
  * snapshot is still published, which would make Skia copy all of it first.
  */
class LayerImageFramesSpec extends AnyFlatSpec with Matchers:

  private val Red  = 0xffc81e1e
  private val Blue = 0xff1e1ec8

  private def fill(surface: Surface, area: DeviceArea, argb: Int): Unit =
    val paint = Paint()
    paint.setColor(argb)
    surface.getCanvas.drawRect(
      Rect.Companion.makeXYWH(area.left.toFloat, area.top.toFloat, area.width.toFloat, area.height.toFloat),
      paint
    )

  private def colorAt(surface: Surface, x: Int, y: Int): Int =
    val image = surface.makeImageSnapshot()
    try Bitmap.Companion.makeFromImage(image).getColor(x, y)
    finally image.close()

  private val left  = DeviceArea(0, 0, 20, 20)
  private val right = DeviceArea(40, 0, 20, 20)

  "LayerImageFrames" should "paint consecutive frames on two surfaces in turn" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    val second = frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(right)))
    val third = frames.surfaceFor(100, 60, 1.0)
    second should not be theSameInstanceAs(first)
    third shouldBe theSameInstanceAs(first)
  }

  it should "bring the surface it hands out up to what the last frame painted on the other one" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    fill(first, left, Red)
    frames.presented(Some(List(left)))
    val second = frames.surfaceFor(100, 60, 1.0)
    colorAt(second, 5, 5) shouldBe Red
    fill(second, right, Blue)
    frames.presented(Some(List(right)))
    val third = frames.surfaceFor(100, 60, 1.0)
    colorAt(third, 5, 5) shouldBe Red
    colorAt(third, 45, 5) shouldBe Blue
  }

  it should "copy only what the last frame changed once both surfaces have started" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(right)))
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe 400L
  }

  it should "copy the last frame's changes as one area per run of rows they overlap in, however many there are" in {
    // A frame records hundreds of painted rectangles; an exact copy plan over them cost more than the copy (#2489).
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    val tiles = (0 until 500).toList.map(i => DeviceArea(i % 50, 40 + i % 5, 1, 1))
    frames.presented(Some(DeviceArea(0, 0, 10, 10) :: DeviceArea(50, 5, 10, 10) :: tiles))
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe (60L * 15) + (50L * 5)
  }

  it should "copy the whole surface when the last frame's changes are not known" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(None)
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe 6000L
  }

  it should "start the second surface from all of the first one" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe 6000L
  }

  it should "hand out the same surface again, unchanged, after a frame that was never presented" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    fill(first, left, Red)
    val abandoned = frames.surfaceFor(100, 60, 1.0)
    abandoned shouldBe theSameInstanceAs(first)
    colorAt(abandoned, 5, 5) shouldBe Red
  }

  it should "start both surfaces blank when the size or the scale changes" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    fill(first, left, Red)
    frames.presented(Some(List(left)))
    val resized = frames.surfaceFor(120, 60, 1.0)
    resized.getWidth shouldBe 120
    colorAt(resized, 5, 5) shouldBe 0
    frames.presented(Some(Nil))
    val rescaled = frames.surfaceFor(120, 60, 2.0)
    colorAt(rescaled, 5, 5) shouldBe 0
    frames.presented(Some(Nil))
    colorAt(frames.surfaceFor(120, 60, 2.0), 5, 5) shouldBe 0
  }

  it should "name one content for both surfaces, so the renderer plans each frame from the last one shown" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    val content = frames.content
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.content shouldBe theSameInstanceAs(content)
    frames.presented(Some(List(right)))
    frames.surfaceFor(100, 60, 1.0)
    frames.content shouldBe theSameInstanceAs(content)
  }

  it should "name a new content when both surfaces start blank" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    val content = frames.content
    frames.presented(Some(List(left)))
    frames.surfaceFor(120, 60, 1.0)
    frames.content should not be theSameInstanceAs(content)
  }

  private def pixelsOf(surface: Surface): Array[Int] =
    val image = surface.makeImageSnapshot()
    try
      val bitmap = Bitmap.Companion.makeFromImage(image)
      Array.tabulate(surface.getWidth * surface.getHeight)(i =>
        bitmap.getColor(i % surface.getWidth, i / surface.getWidth)
      )
    finally image.close()

  /** Two surfaces started from a striped first frame, the second open: what a scroll is painted on. */
  private def striped(frames: LayerImageFrames): (Surface, Surface) =
    val first = frames.surfaceFor(100, 60, 1.0)
    (0 until 6).foreach(band => fill(first, DeviceArea(0, band * 10, 100, 10), 0xff000000 | (band * 0x283c50)))
    frames.presented(Some(List(DeviceArea(0, 0, 100, 60))))
    (first, frames.surfaceFor(100, 60, 1.0))

  private val scrolled = DeviceArea(0, 10, 100, 50)
  private val exposed  = DeviceArea(0, 50, 100, 10)

  it should "move the other surface's rows as the last frame moved its own, and copy only what it changed besides (#2489)" in {
    val frames            = new LayerImageFrames
    val (first, scroller) = striped(frames)
    PixelMove.inPlace(scroller, scrolled, -10)
    fill(scroller, exposed, Red)
    frames.presented(
      Some(List(DeviceArea(0, 0, 100, 60))),
      moves = List(RasterCopyPlan.Move(scrolled, -10)),
      writes = Some(List(exposed))
    )
    val next = frames.surfaceFor(100, 60, 1.0)
    next shouldBe theSameInstanceAs(first)
    pixelsOf(next).sameElements(pixelsOf(scroller)) shouldBe true
    frames.copiedPixels shouldBe exposed.width.toLong * exposed.height
  }

  it should "follow a move back down over rows a move up took, as a scroll that reverses does" in {
    val frames            = new LayerImageFrames
    val (first, scroller) = striped(frames)
    val down              = DeviceArea(0, 0, 100, 40)
    PixelMove.inPlace(scroller, down, 20)
    fill(scroller, DeviceArea(0, 0, 100, 20), Blue)
    frames.presented(
      Some(List(DeviceArea(0, 0, 100, 60))),
      moves = List(RasterCopyPlan.Move(down, 20)),
      writes = Some(List(DeviceArea(0, 0, 100, 20)))
    )
    pixelsOf(frames.surfaceFor(100, 60, 1.0)).sameElements(pixelsOf(scroller)) shouldBe true
    frames.copiedPixels shouldBe 100L * 20
  }

  it should "copy a frame that moved rows as before when what it painted after the move is not known" in {
    val frames        = new LayerImageFrames
    val (_, scroller) = striped(frames)
    PixelMove.inPlace(scroller, scrolled, -10)
    fill(scroller, exposed, Red)
    frames.presented(Some(List(DeviceArea(0, 0, 100, 60))), moves = List(RasterCopyPlan.Move(scrolled, -10)))
    pixelsOf(frames.surfaceFor(100, 60, 1.0)).sameElements(pixelsOf(scroller)) shouldBe true
    frames.copiedPixels shouldBe 6000L
  }

  it should "copy a frame's few changes as they are, so a column as tall as the surface does not take every row with it (#2489)" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    val column = DeviceArea(0, 0, 10, 60)
    val row    = DeviceArea(0, 30, 100, 10)
    frames.presented(Some(List(column, row)))
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe (10L * 60) + (90L * 10)
  }

  "Making the second surface ahead" should "leave the frame after the first nothing to copy, and the same pixels" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    fill(first, left, Red)
    frames.presented(Some(List(left)))
    frames.prepareBack()
    val second = frames.surfaceFor(100, 60, 1.0)
    (second eq first, frames.copiedPixels, colorAt(second, 5, 5), colorAt(second, 45, 5)) shouldBe
      ((false, 0L, Red, 0))
  }

  it should "keep the surfaces taking turns, the third frame painting the first surface again" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.prepareBack()
    val second = frames.surfaceFor(100, 60, 1.0)
    fill(second, right, Blue)
    frames.presented(Some(List(right)))
    val third = frames.surfaceFor(100, 60, 1.0)
    (third eq first, frames.copiedPixels, colorAt(third, 45, 5)) shouldBe ((true, 400L, Blue))
  }

  it should "do nothing while a frame is open, which then starts its surface as it does today" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    val open = frames.surfaceFor(100, 60, 1.0)
    frames.prepareBack()
    frames.surfaceFor(100, 60, 1.0) shouldBe theSameInstanceAs(open)
    frames.copiedPixels shouldBe 6000L
  }

  it should "do nothing before any frame was presented" in {
    val frames = new LayerImageFrames
    frames.prepareBack()
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe 6000L
  }

  it should "change nothing once both surfaces have started" in {
    val frames = new LayerImageFrames
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(left)))
    frames.surfaceFor(100, 60, 1.0)
    frames.presented(Some(List(right)))
    frames.prepareBack()
    frames.surfaceFor(100, 60, 1.0)
    frames.copiedPixels shouldBe 400L
  }

  it should "not be used by a frame of another size, which starts both surfaces blank as before" in {
    val frames = new LayerImageFrames
    val first  = frames.surfaceFor(100, 60, 1.0)
    fill(first, left, Red)
    frames.presented(Some(List(left)))
    frames.prepareBack()
    val resized = frames.surfaceFor(120, 60, 1.0)
    (resized.getWidth, colorAt(resized, 5, 5)) shouldBe ((120, 0))
    frames.presented(Some(List(left)))
    frames.prepareBack()
    frames.surfaceFor(120, 60, 1.0)
    frames.copiedPixels shouldBe 0L
  }
