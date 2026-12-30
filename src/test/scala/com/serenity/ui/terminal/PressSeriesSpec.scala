package com.serenity.ui.terminal

import com.serenity.ui.terminal.PressSeries.Press
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Counting the presses of a double or triple click where the toolkit loses count (#3297). */
class PressSeriesSpec extends AnyFlatSpec with Matchers:

  private val first = Press(button = 1, x = 100, y = 100, atMillis = 1000)

  /** The count of the last of `presses`, each one AWT called the first of a series. */
  private def countOf(presses: Press*): Int =
    presses
      .foldLeft(PressSeries.empty)((state, press) => PressSeries.pressed(state, press, 1, intervalMillis = 500))
      .clickCount(presses.last.button, toolkitCount = 1)

  "Presses soon after one another in nearly the same place" should "count up, though the toolkit starts over" in {
    countOf(first) shouldBe 1
    countOf(first, first.copy(x = 105, atMillis = 1400)) shouldBe 2
    countOf(first, first.copy(x = 105, atMillis = 1400), first.copy(y = 97, atMillis = 1800)) shouldBe 3
  }

  "A press too late, too far away or of another button" should "start a series" in {
    countOf(first, first.copy(atMillis = 1501)) shouldBe 1
    countOf(first, first.copy(x = 106, atMillis = 1100)) shouldBe 1
    countOf(first, first.copy(y = 94, atMillis = 1100)) shouldBe 1
    countOf(first, first.copy(button = 3, atMillis = 1100)) shouldBe 1
  }

  "The toolkit's own count" should "stand where it is the higher" in {
    PressSeries.pressed(PressSeries.empty, first, 2, intervalMillis = 500).clickCount(1, 1) shouldBe 2
    PressSeries.empty.clickCount(1, 3) shouldBe 3
  }

  "A click of another button" should "keep the toolkit's count" in {
    PressSeries.pressed(PressSeries.empty, first, 2, intervalMillis = 500).clickCount(3, 1) shouldBe 1
  }
