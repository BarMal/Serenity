package com.serenity

import java.awt.image.BufferedImage

import com.serenity.state.manager.DamageProducer
import com.serenity.state.models.*
import com.serenity.testkit.TestMeasure
import com.serenity.ui.renderer.{EditorPaneRenderPlan, FrameImage}
import com.serenity.ui.terminal.SwingWindow
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The scrollbar thumb filled over a presented frame is the thumb the frame itself used to be painted with: the same
  * device pixels as a frame drawn from scratch with the thumb filled into it by the surface's own rect fill, at whole
  * and fractional scales. The frame a window keeps never holds the thumb, so a frame built on it after scrolls, edits
  * beneath the thumb and a change of the thumb's colour carries none of an earlier one.
  */
class ScrollbarOverlayParitySpec extends AnyFlatSpec with Matchers with PersistedFrameFixture:

  private val fullWidthDocument = Vector.tabulate(60)(line => s"$line " + "abcdefghij" * 40)

  private def viewingFullWidthRows: AppState =
    stateOf(fullWidthDocument.mkString("\n"), CursorPosition(0, 0), topLine = 2)

  private def held(state: AppState): AppState =
    state.copy(runtime =
      state.runtime.copy(pointerGesture =
        state.runtime.pointerGesture.copy(scrollbarGrab = Some(ScrollbarGrab(paneId, grabOffsetPx = 6)))
      )
    )

  /** A frame from scratch with its thumbs filled into it by the frame's own surface, as frames were painted before the
    * thumb moved to the presented frame.
    */
  private def filledFromScratch(state: AppState, scale: Double): FramePixels =
    val (image, plan) = coldWithPlan(state, scale)
    val surface       = surfaceOver(image, scale, persists = false, TestMeasure.renderCaches())
    plan.toList
      .flatMap(_.thumbs)
      .foreach(thumb =>
        surface.pixels
          .fillPixelRect(thumb.rect.xPx, thumb.rect.yPx, thumb.rect.widthPx, thumb.rect.heightPx, thumb.color)
      )
    surface.flush()
    image

  private def presentedAfter(steps: Seq[AppState], scale: Double): (FramePixels, FramePixels) =
    val session = Session(scale)
    val _       = session.settle(steps.head)
    val (frame, plan) = steps
      .sliding(2)
      .collect { case Seq(before, after) => session.draw(after, DamageProducer.forTransition(before, after)) }
      .toList
      .lastOption
      .getOrElse(session.draw(steps.head, Damage.Everything))
    (frame, presented(frame, plan, scale))

  /** What a raster window shows of `frame`: the frame as its base image, presented on a panel of the logical size with
    * the plan's thumbs, as `SwingWindow` paints it under a display scale of `scale`.
    */
  private def shownByRasterWindow(frame: FramePixels, plan: EditorPaneRenderPlan, scale: Double): Array[Int] =
    val base   = FrameImage(frame.widthPx, frame.heightPx, opaque = true)
    val _      = System.arraycopy(frame.rgbPixels.map(_ | 0xff000000), 0, base.argb, 0, base.argb.length)
    val screen = new BufferedImage(frame.widthPx, frame.heightPx, BufferedImage.TYPE_INT_RGB)
    val g      = screen.createGraphics()
    try
      g.scale(scale, scale)
      g.setClip(0, 0, logicalW, logicalH)
      SwingWindow.paintPresentedFrame(g, Some(base), plan.thumbs, Nil, logicalW, logicalH)
    finally g.dispose()
    screen.getRGB(0, 0, frame.widthPx, frame.heightPx, null, 0, frame.widthPx)

  for scale <- Seq(1.0, 1.5, 2.0) do
    s"At ${scale}x, a raster window" should "show the thumb on the same device pixels as one filled into the frame" in {
      val after         = scrolledTo(viewingFullWidthRows, 17)
      val session       = Session(scale)
      val _             = session.settle(viewingFullWidthRows)
      val (frame, plan) = session.draw(after, DamageProducer.forTransition(viewingFullWidthRows, after))
      val reference     = filledFromScratch(after, scale).rgbPixels
      val shown         = shownByRasterWindow(frame, plan, scale)
      plan.thumbs should not be empty
      shown.indices.count(index => (shown(index) & 0xffffff) != (reference(index) & 0xffffff)) shouldBe 0
    }

    s"At ${scale}x, a first frame" should "present the thumb's pixels exactly as one filled into the frame" in {
      val (_, shown) = presentedAfter(Seq(viewingFullWidthRows), scale)
      differingPixels(shown, filledFromScratch(viewingFullWidthRows, scale)) shouldBe empty
    }

    it should "keep no thumb pixel in the frame the window holds" in {
      val (frame, _) = presentedAfter(Seq(viewingFullWidthRows), scale)
      differingPixels(frame, cold(viewingFullWidthRows, scale)) shouldBe empty
    }

    s"At ${scale}x, scrolls over text that reaches the bar" should "present what a frame from scratch filled with the thumb has" in {
      val steps        = viewingFullWidthRows +: Seq(9, 17, 4, 30).map(scrolledTo(viewingFullWidthRows, _))
      val (frame, out) = presentedAfter(steps, scale)
      differingPixels(frame, cold(steps.last, scale)) shouldBe empty
      differingPixels(out, filledFromScratch(steps.last, scale)) shouldBe empty
    }

    s"At ${scale}x, an edit beneath the thumb" should "present the edited text under the thumb as a frame from scratch has it" in {
      val after        = typedAt(viewingFullWidthRows, fullWidthDocument, line = 4, text = "x")
      val (frame, out) = presentedAfter(Seq(viewingFullWidthRows, after), scale)
      differingPixels(frame, cold(after, scale)) shouldBe empty
      differingPixels(out, filledFromScratch(after, scale)) shouldBe empty
    }

    s"At ${scale}x, taking hold of the thumb and letting go" should "present the thumb in each colour as filled into the frame" in {
      val resting      = viewingFullWidthRows
      val grabbed      = held(resting)
      val (_, holding) = presentedAfter(Seq(resting, grabbed), scale)
      val (_, letGo)   = presentedAfter(Seq(resting, grabbed, resting), scale)
      differingPixels(holding, filledFromScratch(grabbed, scale)) shouldBe empty
      differingPixels(letGo, filledFromScratch(resting, scale)) shouldBe empty
    }
