package com.serenity.perf

import scala.util.Random

import com.serenity.richtext.{RichTextDocument, RichTextParagraph, RichTextRun}
import com.serenity.rope.{ChangeSet, Rope}
import com.serenity.spellcheck.{DictionaryLoader, SpellChecker}
import com.serenity.state.models.{AppState, DiagnosticsEditRemap}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A frame can span several edits and the publishes of their checks, and takes the moves they made of the marks as one.
  * Whatever runs of typing, Enters, joins and windowed publishes a frame spans, it draws what a cold frame draws.
  */
class MoveChainFramesSpec extends AnyFlatSpec with Matchers with ColdFrameHarness:

  private lazy val snapshot =
    DictionaryLoader.loadSnapshot(baseConfig.languageToolsConfig.spellCheck, WarmDictionary.cacheFor(baseConfig))

  private val vocabulary = Vector("teh", "the", "cat", "sat", "a", "dog")

  /** Paragraphs drawn from a few short ones, so neighbouring rows often hold the same text: a row whose marks moved
    * then looks unchanged to the frame's layout diff, and only the damage can repaint it (#3182).
    */
  private val templates = Vector("teh cat sat", "the cat sat", "a dog and teh mat")

  private def document(rnd: Random): RichTextDocument =
    RichTextDocument(
      (1 to 16).toList.map(_ => RichTextParagraph(List(RichTextRun(templates(rnd.nextInt(templates.size))))))
    )

  private def published(state: AppState): AppState =
    SpellChecker.applyIfCurrent(
      state,
      SpellChecker.analyzedEntries(state, snapshot),
      SpellChecker.analysisFingerprints(state, snapshot.fingerprints),
      snapshot.fingerprints
    )

  /** `state` with `inserted` typed over `removed` characters at `at` of its active buffer, carried as a commit is. */
  private def typed(at: Int, removed: Int, inserted: String)(state: AppState): AppState =
    state.activeBuffer.fold(state) { buffer =>
      val content = buffer.document.content
      val start   = at.min(content.weight)
      val end     = (start + removed).min(content.weight)
      val next    = Rope(content.sliceString(0, start) + inserted + content.sliceString(end, content.weight))
      val change  = ChangeSet.single(content.weight, start, end, inserted)
      DiagnosticsEditRemap.carried(
        state,
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.updated(buffer.id, buffer.copy(document = buffer.document.edited(next, change)))
          )
        )
      )
    }

  private def text(state: AppState): String = state.activeBuffer.fold("")(_.document.content.collect())

  /** One step of a frame: a word typed, an Enter, a join of a line with the one before it, or a publish. */
  private def step(rnd: Random)(state: AppState): AppState =
    val content = text(state)
    rnd.nextInt(4) match
      case 0 => typed(rnd.nextInt(content.length + 1), 0, vocabulary(rnd.nextInt(vocabulary.size)) + " ")(state)
      case 1 => typed(rnd.nextInt(content.length + 1), 0, "\n")(state)
      case 2 =>
        val newlines = content.indices.filter(content(_) == '\n')
        if newlines.isEmpty then state else typed(newlines(rnd.nextInt(newlines.size)), 1, "")(state)
      case _ => published(state)

  "Frames that each span typing, Enters, joins and windowed publishes" should
    "draw what a cold frame draws at every step" in {
      val rnd = Random(20261227L)
      (1 to 12).foreach { round =>
        val session = Session(document(rnd), 1.0)
        session.markModified()
        session.change(s"round $round: first publish")(published)
        (1 to 10).foreach { frame =>
          val steps = 1 + rnd.nextInt(6)
          val seeds = rnd.nextLong()
          session.change(s"round $round, frame $frame: $steps steps") { state =>
            val local = Random(seeds)
            (1 to steps).foldLeft(state)((current, _) => step(local)(current))
          }
        }
        withClue(s"round $round: ")(session.mismatches shouldBe empty)
      }
    }

  private def lineStart(state: AppState, line: Int): Int =
    state.activeBuffer.fold(0)(_.document.content.lineColumnToOffset(line, 0))

  private def lines(texts: String*): RichTextDocument =
    RichTextDocument(texts.toList.map(text => RichTextParagraph(List(RichTextRun(text)))))

  /** A session over `document` with its marks published, then `frames`, each one step of the harness; a frame after
    * them leaves the image of the frame before last to be drawn over.
    */
  private def drawn(document: RichTextDocument)(frames: (String, AppState => AppState)*): List[String] =
    val session = Session(document, 1.0)
    session.markModified()
    session.change("first publish")(published)
    frames.foreach((label, frame) => session.change(label)(frame))
    session(com.serenity.keystroke.events.InsertChar(' '), "type a space")
    session.mismatches

  "Clearing the last mark below and then an Enter above, on rows of the same text, in one frame" should
    "draw what a cold frame draws at every step" in {
      drawn(lines("the cat", "the cat", "the cat", "teh cat", "the cat", "the cat"))(
        "fix the mark, publish, Enter above" -> { state =>
          val fixed = published(typed(lineStart(state, 3), 3, "the")(state))
          typed(lineStart(fixed, 1), 0, "\n")(fixed)
        }
      ) shouldBe empty
    }

  "A join that pulls a marked line up onto a row of the same text, after a publish" should
    "draw what a cold frame draws at every step" in {
      drawn(lines("the cat", "teh cat", "teh cat", "the cat", "the cat"))(
        "Enter above the marks" -> (state => typed(lineStart(state, 1), 0, "\n")(state)),
        "publish, then join the lines back" -> { state =>
          val checked = published(state)
          typed(lineStart(checked, 2) - 1, 1, "")(checked)
        }
      ) shouldBe empty
    }

  "A publish between two edits that each move the lines below" should "draw what a cold frame draws at every step" in {
    drawn(lines("the cat", "teh cat", "the cat", "teh cat", "the cat", "teh cat"))(
      "Enter, publish, join" -> { state =>
        val entered = typed(lineStart(state, 1), 0, "\n")(state)
        val checked = published(entered)
        typed(lineStart(checked, 2) - 1, 1, "")(checked)
      },
      "join, publish, Enter" -> { state =>
        val joined  = typed(lineStart(state, 3) - 1, 1, "")(state)
        val checked = published(joined)
        typed(lineStart(checked, 3), 0, "\n")(checked)
      }
    ) shouldBe empty
  }
