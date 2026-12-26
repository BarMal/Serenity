package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea
import org.jetbrains.skia.{Bitmap, Paint, Rect, Surface}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The images a window's layer is given of each frame's row bands (#2489): a band that is not new keeps the texture the
  * GPU already has of it.
  */
class LayerImageFramesSpec extends AnyFlatSpec with Matchers:

  private val Red  = 0xffc81e1e
  private val Blue = 0xff1e1ec8

  private val Width    = 100
  private val Height   = 60
  private val BandRows = 20
  private val everyRow = DeviceArea(0, 0, Width, Height)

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

  private def colorAt(frame: LayerImage, x: Int, y: Int): Int =
    Bitmap.Companion.makeFromImage(LayerImages.joined(frame)).getColor(x, y)

  private def newFrames = new LayerImageFrames(BandRows)

  /** Paints `area` and presents the frame as having changed `said`. */
  private def frame(frames: LayerImageFrames, area: DeviceArea, argb: Int)(said: Option[List[DeviceArea]]): LayerImage =
    fill(frames.surfaceFor(Width, Height, 1.0), area, argb)
    frames.presented(said)

  private def sharedBands(before: LayerImage, after: LayerImage): Vector[Boolean] =
    before.bands.zip(after.bands).map((old, next) => old eq next)

  private val inSecondBand = DeviceArea(30, 25, 10, 5)

  "LayerImageFrames" should "publish the whole of a window's first frame, in bands that meet" in {
    val first = frame(newFrames, everyRow, Red)(Some(List(everyRow)))
    first.bands.map(band => (band.topPx, band.image.getWidth, band.image.getHeight)) shouldBe
      Vector((0, 100, 20), (20, 100, 20), (40, 100, 20))
    List((0, 0), (99, 19), (0, 20), (99, 59)).foreach((x, y) => colorAt(first, x, y) shouldBe Red)
  }

  it should "end the last band with the window" in {
    val frames = newFrames
    fill(frames.surfaceFor(Width, 50, 1.0), DeviceArea(0, 0, Width, 50), Red)
    val first = frames.presented(None)
    first.bands.map(band => (band.topPx, band.image.getHeight)) shouldBe Vector((0, 20), (20, 20), (40, 10))
  }

  it should "publish a new image only of the band a frame changed" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(Some(List(everyRow)))
    val second = frame(frames, inSecondBand, Blue)(Some(List(inSecondBand)))
    sharedBands(first, second) shouldBe Vector(true, false, true)
    colorAt(second, 35, 27) shouldBe Blue
    colorAt(second, 5, 27) shouldBe Red
    frames.copiedPixels shouldBe Width.toLong * BandRows
  }

  it should "publish both bands a change crosses" in {
    val frames   = newFrames
    val crossing = DeviceArea(0, 19, 4, 2)
    val first    = frame(frames, everyRow, Red)(None)
    val second   = frame(frames, crossing, Blue)(Some(List(crossing)))
    sharedBands(first, second) shouldBe Vector(false, false, true)
  }

  it should "keep a band whose pixels came out the same, however much of it was painted" in {
    val frames  = newFrames
    val first   = frame(frames, everyRow, Red)(Some(List(everyRow)))
    val surface = frames.surfaceFor(Width, Height, 1.0)
    fill(surface, everyRow, Red)
    fill(surface, inSecondBand, Blue)
    val second = frames.presented(Some(List(everyRow)))
    sharedBands(first, second) shouldBe Vector(true, false, true)
  }

  it should "find a change of one pixel at either end of an area" in
    List((0, 20), (99, 39)).foreach { (x, y) =>
      val frames = newFrames
      val first  = frame(frames, everyRow, Red)(None)
      val second = frame(frames, DeviceArea(x, y, 1, 1), Blue)(Some(List(DeviceArea(0, 20, Width, 20))))
      withClue(s"pixel $x,$y: ")(sharedBands(first, second) shouldBe Vector(true, false, true))
      colorAt(second, x, y) shouldBe Blue
    }

  it should "take areas that reach outside the window as far as they are inside it" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    val second = frame(frames, DeviceArea(0, 50, Width, 10), Blue)(Some(List(DeviceArea(-10, 50, 500, 500))))
    sharedBands(first, second) shouldBe Vector(true, true, false)
  }

  it should "publish every band anew when the frame's changes are not known" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    val second = frame(frames, inSecondBand, Blue)(None)
    sharedBands(first, second) shouldBe Vector(false, false, false)
    frames.copiedPixels shouldBe Width.toLong * Height
  }

  it should "publish every band anew after a frame that was never presented, whose paint no one reported" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    fill(frames.surfaceFor(Width, Height, 1.0), DeviceArea(0, 0, 10, 10), Blue)
    val second = frame(frames, inSecondBand, Blue)(Some(List(inSecondBand)))
    sharedBands(first, second) shouldBe Vector(false, false, false)
    colorAt(second, 5, 5) shouldBe Blue
    val third = frame(frames, inSecondBand, Red)(Some(List(inSecondBand)))
    sharedBands(second, third) shouldBe Vector(true, false, true)
  }

  it should "leave a published frame as it was when later frames paint over the surface" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    frame(frames, everyRow, Blue)(Some(List(everyRow)))
    colorAt(first, 35, 27) shouldBe Red
  }

  it should "keep a band's image open until the last frame showing it is closed" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    val second = frame(frames, inSecondBand, Blue)(Some(List(inSecondBand)))
    val third  = frame(frames, everyRow, Blue)(Some(List(everyRow)))
    first.close()
    first.bands.map(_.image.isClosed) shouldBe Vector(false, true, false)
    second.close()
    second.bands.map(_.image.isClosed) shouldBe Vector(true, true, true)
    third.bands.map(_.image.isClosed) shouldBe Vector(false, false, false)
  }

  it should "hand out the same surface for every frame of one size and scale, holding what the last one left" in {
    val frames = newFrames
    val first  = frames.surfaceFor(Width, Height, 1.0)
    fill(first, inSecondBand, Red)
    frames.presented(None)
    val second = frames.surfaceFor(Width, Height, 1.0)
    second shouldBe theSameInstanceAs(first)
    colorAt(second, 35, 27) shouldBe Red
  }

  it should "start blank, and publish everything, when the size or the scale changes" in {
    val frames = newFrames
    val first  = frame(frames, everyRow, Red)(None)
    colorAt(frames.surfaceFor(120, Height, 1.0), 5, 5) shouldBe 0
    val resized = frames.presented(Some(Nil))
    resized.bands should have size 3
    resized.bands.map(_.image.getWidth) shouldBe Vector(120, 120, 120)
    colorAt(frames.surfaceFor(120, Height, 2.0), 5, 5) shouldBe 0
    val rescaled = frames.presented(Some(Nil))
    sharedBands(resized, rescaled) shouldBe Vector(false, false, false)
    colorAt(first, 5, 5) shouldBe Red
  }

  it should "name one content while the pixels are kept, and a new one when the surface starts blank" in {
    val frames = newFrames
    frames.surfaceFor(Width, Height, 1.0)
    val content = frames.content
    frames.presented(None)
    frames.surfaceFor(Width, Height, 1.0)
    frames.content shouldBe theSameInstanceAs(content)
    frames.presented(None)
    frames.surfaceFor(120, Height, 1.0)
    frames.content should not be theSameInstanceAs(content)
  }
