package com.serenity.ui.layout

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Fitting a row runs on every keystroke that rewraps a paragraph. Searching its measured edges for the first one past
  * the width boxed a `Float` for every character it looked at, 16 bytes each.
  */
class RowFitAllocationSpec extends AnyFlatSpec with Matchers:

  /** What fitting the row allocates besides any boxing: the arrays the fit hands back, measured at 5840 bytes. */
  private val FitsOwnBytes = 5840L

  "Fitting a row of a long paragraph" should "box no Float for the characters it measures" in {
    RowFitAllocationChild.measured() match
      case Left(reason) => fail(reason)
      case Right(None)  => cancel("per-thread allocation is not supported on this JVM")
      case Right(Some((bytes, fitted))) =>
        fitted should be > 100L
        withClue(s"$bytes bytes for a $fitted-character row: ")(bytes should be < FitsOwnBytes + fitted * 8)
  }
