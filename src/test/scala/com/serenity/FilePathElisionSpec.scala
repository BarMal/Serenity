package com.serenity

import com.serenity.state.models.*
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.layout.*
import com.serenity.ui.renderer.MeasuredTextAdvances
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FilePathElisionSpec extends AnyFlatSpec with Matchers:

  private val font     = TestFontSpecs.logical("SansSerif", 14f)
  private val advances = MeasuredTextAdvances(MeasuredTextAdvances.DefaultCapacity, TestMeasure.layoutMemos())

  private val measure: TextMeasure.Pixels = TextMeasure.Pixels(
    font,
    TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 14f)).charWidth,
    0.0,
    advances
  )

  private val frame = LayoutRect(0, 0, 40, 12)

  // Wide glyphs take more pixels than the cells their letters count, so a path that fits by cells can overflow.
  "A save dialog's path on a surface that measures text" should "elide its head until the rest fits the row's pixels" in {
    val roomPx = SurfaceFrameLayout(frame).contentRect.width * measure.cellPx
    val overflowing = (1 to 8).toList.flatMap { parts =>
      val path  = (1 to parts).map(part => s"/WWWWWW$part").mkString
      val shown = pathSegments(path)
      Option.when(widthPx(shown) > roomPx)(path -> widthPx(shown))
    }

    overflowing shouldBe empty
  }

  it should "keep the last part of the path whole" in {
    val path = (1 to 8).map(part => s"/WWWWWW$part").mkString

    pathSegments(path).lastOption shouldBe Some("WWWWWW8")
  }

  // Narrow glyphs take fewer pixels than their cells, so counting cells elides parts that would have fitted.
  it should "show the parts of a narrow path that fit the row's pixels" in {
    val roomPx = SurfaceFrameLayout(frame).contentRect.width * measure.cellPx
    val path   = (1 to 10).map(part => s"/iiiiii$part").mkString
    val shown  = pathSegments(path)

    widthPx(shown) should be > roomPx - advances.advanceOf("iiiiii10/", font).toDouble
  }

  private def pathSegments(path: String): List[String] =
    val workflow =
      FileWorkflowState(
        mode = FileWorkflowMode.SaveAs,
        filename = "notes.md",
        path = path,
        activeField = FileWorkflowField.Path
      )
    ModalSurfaceComposition
      .forModal(Modal.FileWorkflow(workflow), frame, 1, measure = measure)
      .flatMap(_.paintBoxes.find(_.text.exists(_.startsWith("Path "))))
      .map(_.segments.map(_.text))
      .getOrElse(fail("Expected a path row"))

  /** Pixels the renderer spends on `segments`: each measured, with one measured space between neighbours. */
  private def widthPx(segments: List[String]): Double =
    segments.map(advances.advanceOf(_, font).toDouble).sum +
      math.max(0, segments.size - 1) * advances.advanceOf(" ", font).toDouble
