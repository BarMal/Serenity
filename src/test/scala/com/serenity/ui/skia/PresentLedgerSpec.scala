package com.serenity.ui.skia

import com.serenity.ui.renderer.DeviceArea
import com.serenity.ui.skia.WindowChange.{Areas, Whole}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #2489: which part of a window's next buffer is out of date, from how many swaps ago it was shown. */
class PresentLedgerSpec extends AnyFlatSpec with Matchers:

  private def row(index: Int): DeviceArea = DeviceArea(0, index * 10, 100, 10)

  private def swapping(changes: WindowChange*): PresentLedger =
    changes.foldLeft(PresentLedger.empty)(_.swapping(_))

  private val threeRows = swapping(Whole, Areas(List(row(1))), Areas(List(row(2))), Areas(List(row(3))))

  "A buffer shown one swap ago" should "lack what the swap about to be made changes" in {
    threeRows.lackedAt(Some(1)) shouldBe Areas(List(row(3)))
  }

  "A buffer shown two or three swaps ago" should "lack what every swap since then changed" in {
    threeRows.lackedAt(Some(2)) shouldBe Areas(List(row(3), row(2)))
    threeRows.lackedAt(Some(3)) shouldBe Areas(List(row(3), row(2), row(1)))
  }

  "A buffer" should "lack everything when a swap since it was shown changed everything" in {
    threeRows.lackedAt(Some(4)) shouldBe Whole
  }

  it should "lack everything when its age is unknown, impossible, or older than the swaps kept" in
    List(None, Some(0), Some(-1), Some(5), Some(100)).foreach { age =>
      withClue(s"age $age: ")(threeRows.lackedAt(age) shouldBe Whole)
    }

  it should "lack everything before anything was swapped" in {
    PresentLedger.empty.lackedAt(Some(1)) shouldBe Whole
  }

  "The copies for a change" should "share no pixel, and stay inside the window" in {
    WindowChange.asCopies(Areas(List(DeviceArea(-5, 0, 20, 10), DeviceArea(10, 0, 200, 10))), 100, 100) shouldBe
      Areas(List(DeviceArea(0, 0, 100, 10)))
  }

  they should "be none for a change that has no pixel in the window" in {
    WindowChange.asCopies(Areas(List(DeviceArea(200, 0, 20, 10), DeviceArea(0, 0, 0, 0))), 100, 100) shouldBe Areas(Nil)
  }

  they should "be one copy of the window when they cover most of it, or are very many" in {
    WindowChange.asCopies(Areas(List(DeviceArea(0, 0, 100, 80))), 100, 100) shouldBe Whole
    val specks = List.tabulate(100)(i => DeviceArea((i % 10) * 10, (i / 10) * 10, 2, 2))
    WindowChange.asCopies(Areas(specks), 100, 100) shouldBe Whole
    WindowChange.asCopies(Whole, 100, 100) shouldBe Whole
  }
