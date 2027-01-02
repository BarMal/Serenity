package com.serenity.perf

import com.serenity.config.AppConfig
import com.serenity.keystroke.events.*
import com.serenity.lsp.config.LanguageId
import com.serenity.state.manager.ColumnPagingFixture
import com.serenity.state.models.{AppState, ColumnMode}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A novel in columns beside a source file, which is never set in them: one frame paints a rail of line numbers for
  * each of the novel's columns and the source file's own counter and scrollbar. Frames are compared with cold ones as
  * [[ColdFrameHarness]] describes.
  */
class ColumnsBesideCodeFramesSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private val config: AppConfig =
    baseConfig
      .withColumnMode(true)
      .withColumnCount(Some(2))
      .withWordWrap(true)
      .withLineNumbers(true)
      .withScrollbar(true)

  private val source =
    (0 until 200).map(line => s"val value$line = compute($line, \"a string to wrap\")").mkString("\n")

  private val Novel = 0
  private val Code  = 1

  private def asCode(state: AppState): AppState =
    state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.map { (id, buffer) =>
      val isCode = buffer.document.content.collect() == source
      id -> (if isCode then buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Scala))) else buffer)
    }))

  private def besideCode(scale: Double): Session =
    val session = Session(ColumnPagingFixture.document, scale, config)
    session.split(source, stacked = false, "open the source file")
    session.change("read it as Scala")(asCode)
    ColumnMode.panes(session.currentState) should have size 1
    session

  for scale <- List(1.0, 1.5, 2.0) do
    s"Scrolling and typing in code beside columns at ${scale}x" should "draw what a cold frame draws at every step" in {
      val session = besideCode(scale)
      List(3, 1, 5).foreach(rows => session(ScrollDown(rows), s"scroll down $rows"))
      session(ScrollUp(4), "scroll up 4")
      "abc".foreach(char => session(InsertChar(char), s"type '$char'"))
      session(Enter, "split a line")
      session(DeleteBackward, "join it")
      session(PageDown, "page down")
      session(ColumnRight, "column right, a page of code")
      session.mismatches shouldBe empty
    }

    s"Turning pages and typing in columns beside code at ${scale}x" should
      "draw what a cold frame draws at every step" in {
        val session = besideCode(scale)
        session.focusPane(Novel, "go to the novel")
        (1 to 3).foreach(n => session(ColumnRight, s"column right $n"))
        "abc".foreach(char => session(InsertChar(char), s"type '$char'"))
        session(Enter, "split a paragraph")
        session(DeleteBackward, "join it")
        session.focusPane(Code, "go back to the code")
        session(ScrollDown(3), "scroll the code")
        session.mismatches shouldBe empty
      }
