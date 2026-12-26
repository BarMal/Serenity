package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.{Bitmap, Paint, Rect, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which images a window's layer is given for a frame (#2489): one it was given before keeps the texture the GPU has of
  * it, and any other is an upload.
  */
class LayerImageBandsSpec extends AnyFlatSpec with Matchers:

  private val Red  = 0xffc81e1e
  private val Blue = 0xff1e1ec8

  private val Width    = 100
  private val Height   = 80
  private val BandRows = 10
  private val everyRow = DeviceArea(0, 0, Width, Height)

  private val inThirdBand = DeviceArea(30, 22, 10, 5)
  private val inFifthBand = DeviceArea(0, 41, 100, 2)

  private def fill(surface: Surface, area: DeviceArea, argb: Int): Unit =
    val paint = Paint()
    paint.setColor(argb)
    surface.getCanvas.drawRect(
      Rect.Companion.makeXYWH(area.left.toFloat, area.top.toFloat, area.width.toFloat, area.height.toFloat),
      paint
    )

  private def colorAt(frame: LayerImage, x: Int, y: Int): Int =
    Bitmap.Companion.makeFromImage(LayerImages.joined(frame)).getColor(x, y)

  private def frameOf(frames: LayerImageFrames, said: Option[List[DeviceArea]])(ink: (DeviceArea, Int)*): LayerImage =
    val surface = frames.surfaceFor(Width, Height, 1.0)
    ink.foreach((area, argb) => fill(surface, area, argb))
    frames.presented(said)

  /** Frames that have shown a red window, and that frame. */
  private def started(): (LayerImageFrames, LayerImage) =
    val frames = new LayerImageFrames(BandRows)
    (frames, frameOf(frames, Some(List(everyRow)))(everyRow -> Red))

  /** The rows of the images `next` has and `before` had not. */
  private def uploaded(before: LayerImage, next: LayerImage): List[(Int, Int)] =
    next.bands.filterNot(band => before.bands.exists(_ eq band)).map(b => (b.topPx, b.image.getHeight)).toList.sorted

  private val wholeWindow = List((0, Height))

  "A layer's frame" should "be one image of the window at first" in {
    val (_, first) = started()
    first.bands.map(_.area) shouldBe Vector(everyRow)
    colorAt(first, 99, 79) shouldBe Red
  }

  it should "bring only an image of the band it changed, over the window's" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    uploaded(first, second) shouldBe List((20, BandRows))
    second.bands.head shouldBe theSameInstanceAs(first.bands.head)
    colorAt(second, 35, 23) shouldBe Blue
    colorAt(second, 5, 23) shouldBe Red
  }

  it should "keep the bands earlier frames changed, and replace the one it changes again" in {
    val (frames, _) = started()
    val second      = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    val third       = frameOf(frames, Some(List(inFifthBand)))(inFifthBand -> Blue)
    val fourth      = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Red)
    uploaded(second, third) shouldBe List((40, BandRows))
    uploaded(third, fourth) shouldBe List((20, BandRows))
    fourth.bands should have size 3
    List((35, 23), (5, 42)).map(colorAt(third, _, _)) shouldBe List(Blue, Blue)
    List((35, 23), (5, 42)).map(colorAt(fourth, _, _)) shouldBe List(Red, Blue)
  }

  it should "bring both bands a change crosses, the last as low as the window leaves it" in {
    val frames   = new LayerImageFrames(bandRows = 30)
    val first    = frameOf(frames, None)(everyRow -> Red)
    val crossing = DeviceArea(0, 59, 4, 2)
    val second   = frameOf(frames, Some(List(crossing)))(crossing -> Blue)
    uploaded(first, second) shouldBe List((30, 30), (60, 20))
  }

  it should "bring nothing for rows whose pixels came out the same, however much of them was painted" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(everyRow)))(everyRow -> Red, inThirdBand -> Blue)
    val third           = frameOf(frames, Some(List(everyRow)))(everyRow -> Red, inThirdBand -> Blue)
    uploaded(first, second) shouldBe List((20, BandRows))
    uploaded(second, third) shouldBe Nil
  }

  it should "find a change of one pixel at either end of an area" in
    List((0, 20), (99, 29)).foreach { (x, y) =>
      val (frames, first) = started()
      val second          = frameOf(frames, Some(List(DeviceArea(0, 20, Width, 10))))(DeviceArea(x, y, 1, 1) -> Blue)
      withClue(s"pixel $x,$y: ")(uploaded(first, second) shouldBe List((20, BandRows)))
    }

  it should "take areas that reach outside the window as far as they are inside it" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(DeviceArea(-10, 70, 500, 500))))(DeviceArea(0, 70, 5, 5) -> Blue)
    uploaded(first, second) shouldBe List((70, BandRows))
  }

  it should "be one new image once it changed most of the window, and take changes over that one from then on" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    val sevenOfEight    = DeviceArea(0, 0, 1, 70)
    val third           = frameOf(frames, Some(List(sevenOfEight)))(sevenOfEight -> Blue)
    val fourth          = frameOf(frames, Some(List(inFifthBand)))(inFifthBand -> Blue)
    uploaded(second, third) shouldBe wholeWindow
    third.bands should have size 1
    uploaded(third, fourth) shouldBe List((40, BandRows))
    List((35, 23), (0, 0), (5, 23), (5, 75)).map(colorAt(fourth, _, _)) shouldBe List(Blue, Blue, Red, Red)
    colorAt(first, 35, 23) shouldBe Red
  }

  it should "be one new image once it moved most of the window's rows, without looking whether they differ" in {
    val (frames, first) = started()
    frames.surfaceFor(Width, Height, 1.0)
    val scrolled = frames.presented(Some(Nil), moves = List(RasterCopyPlan.Move(DeviceArea(0, 10, Width, 70), -10)))
    frames.surfaceFor(Width, Height, 1.0)
    val nudged = frames.presented(Some(Nil), moves = List(RasterCopyPlan.Move(DeviceArea(0, 10, Width, 20), -10)))
    uploaded(first, scrolled) shouldBe wholeWindow
    uploaded(scrolled, nudged) shouldBe Nil
  }

  it should "be one new image when what it changed is not known" in {
    val (frames, first) = started()
    uploaded(first, frameOf(frames, None)(inThirdBand -> Blue)) shouldBe wholeWindow
  }

  it should "be one new image after a frame that was never presented, whose paint no one reported" in {
    val (frames, first) = started()
    fill(frames.surfaceFor(Width, Height, 1.0), DeviceArea(0, 0, 10, 10), Blue)
    val second = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    val third  = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Red)
    uploaded(first, second) shouldBe wholeWindow
    colorAt(second, 5, 5) shouldBe Blue
    uploaded(second, third) shouldBe List((20, BandRows))
  }

  it should "stay as it was when later frames paint over the surfaces" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    (1 to 3).foreach(_ => frameOf(frames, None)(everyRow -> Blue))
    frameOf(frames, Some(List(inFifthBand)))(inFifthBand -> Red)
    colorAt(first, 35, 23) shouldBe Red
    List((35, 23), (5, 42)).map(colorAt(second, _, _)) shouldBe List(Blue, Red)
  }

  it should "show nothing of what a band covers, also where the band was never painted" in {
    val frames  = new LayerImageFrames(BandRows)
    val _       = frameOf(frames, None)(inThirdBand -> Blue)
    val surface = frames.surfaceFor(Width, Height, 1.0)
    surface.getCanvas.save()
    surface.getCanvas.clipRect(Rect.Companion.makeXYWH(30f, 22f, 10f, 5f))
    surface.getCanvas.clear(0)
    surface.getCanvas.restore()
    val cleared = frames.presented(Some(List(inThirdBand)))
    cleared.bands should have size 2
    colorAt(cleared, 35, 23) shouldBe 0
  }

  it should "keep an image open until the last frame showing it is closed" in {
    val (frames, first) = started()
    val second          = frameOf(frames, Some(List(inThirdBand)))(inThirdBand -> Blue)
    val third           = frameOf(frames, None)(everyRow -> Blue)
    first.close()
    first.bands.map(_.image.isClosed) shouldBe Vector(false)
    second.close()
    (first.bands ++ second.bands).map(_.image.isClosed).distinct shouldBe Vector(true)
    third.bands.map(_.image.isClosed) shouldBe Vector(false)
  }
