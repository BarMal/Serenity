package com.serenity.perf

import java.awt.Font

import cats.effect.unsafe.implicits.global
import com.serenity.keystroke.events.InsertChar
import com.serenity.testkit.TestMeasure
import com.serenity.ui.layout.{ViewportSize, WrappedLineCache}
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A keystroke in a prose document sizes the scrollbar's thumb without recounting the document: the scene it builds
  * wraps the lines the edit touched and no others.
  */
class ScrollbarTypingSceneSpec extends AnyFlatSpec with Matchers:

  given com.serenity.rope.Balance = com.serenity.rope.Balance.default

  private val codeFont = LaptopFrameBenchmarks.codeFont
  private val textFont = Font(Font.SERIF, Font.PLAIN, 14)
  private val metrics  = TestMeasure.cellMetrics(codeFont)
  private val viewport = ViewportSize(1500 / metrics.charWidth, 1000 / metrics.lineHeight)

  "The scene built after a keystroke" should "wrap only the lines the keystroke reached" in {
    val (stateManager, _) = LaptopFrameBenchmarks.proseStateManager()
    val caches            = TestMeasure.renderCaches()
    val wraps = caches.wrappedLines match
      case bounded: WrappedLineCache.Bounded => bounded
      case other                             => fail(s"expected a bounded cache, got $other")

    val first = stateManager.getCurrentState.unsafeRunSync()
    val scene =
      caches.authoritativeScene.forState(first, viewport, FontSpec.fromAwt(codeFont), FontSpec.fromAwt(textFont))
    scene.paneScrolls should not be empty
    val coldWraps = wraps.wrapStats.coldWraps + wraps.wrapStats.incrementalWraps

    stateManager.applyEvent(InsertChar('x')).unsafeRunSync()
    val typed = caches.authoritativeScene.forState(
      stateManager.getCurrentState.unsafeRunSync(),
      viewport,
      FontSpec.fromAwt(codeFont),
      FontSpec.fromAwt(textFont)
    )
    val wrappedByKeystroke = wraps.wrapStats.coldWraps + wraps.wrapStats.incrementalWraps - coldWraps

    typed.paneScrolls.keySet shouldBe scene.paneScrolls.keySet
    wrappedByKeystroke should be <= 3L
  }
