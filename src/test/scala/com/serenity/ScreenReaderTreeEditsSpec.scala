package com.serenity

import scala.util.Random

import com.serenity.perf.SettledAllocation
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{AppState, PaneId}
import com.serenity.testkit.{TestFontSpecs, TestMeasure}
import com.serenity.ui.accessibility.tree.*
import com.serenity.ui.accessibility.{AccessibilityRole, AccessibilitySnapshot, AccessibleNode, AccessibleValue}
import com.serenity.ui.layout.{FrameGeometry, LayoutRect, ViewportSize}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A document edited key by key: the tree has to end up as one built from scratch would, and to get there by reading
  * what the key changed rather than the document.
  */
class ScreenReaderTreeEditsSpec extends AnyFlatSpec with Matchers:
  given Balance = Balance.default

  private val metrics = TestMeasure.cellMetrics(TestFontSpecs.logical("Monospaced", 12f))
  private val pane    = LayoutRect(0, 0, 60, 12)

  private val unpainted: FrameGeometry =
    val state = AppState.initial
    val font  = TestFontSpecs.logical("Monospaced", 12f)
    val scene = TestMeasure.renderCaches().authoritativeScene.forState(state, ViewportSize(60, 12), font, font)
    FrameGeometry.of(state, scene, metrics, measuresText = false)

  private def showing(content: Rope, caret: Int, atomsAsText: Boolean = false): AccessibilitySnapshot =
    val value =
      AccessibleValue.DocumentText(content, atomsAsText, AccessibleValue.TextSelection(caret, caret), Some(PaneId(0)))
    AccessibilitySnapshot(
      List(AccessibleNode("pane:0", AccessibilityRole.Document, "novel", Some(value), false, true, pane)),
      Nil
    )

  /** What a screen reader is told, with each run named by its place in the text rather than by its number. */
  private def read(tree: ScreenReaderTree): (Vector[TextRun], Option[(Int, Int)]) =
    val nodes                                              = tree.whole.nodes.toMap
    val document                                           = nodes(tree.whole.focus)
    val place                                              = document.children.zipWithIndex.toMap
    def placed(id: Option[TreeNodeId]): Option[TreeNodeId] = id.map(found => TreeNodeId(place(found).toLong))
    val runs = document.children
      .flatMap(nodes(_).run)
      .map(run => run.copy(previousOnLine = placed(run.previousOnLine), nextOnLine = placed(run.nextOnLine)))
    runs -> document.selection.map(selection => place(selection.focus.run) -> selection.focus.character)

  private def inserted(content: Rope, at: Int, text: String): Rope =
    content.insert(at, text).getOrElse(fail(s"$at is outside the text"))

  final private case class Edited(content: Rope, caret: Int)

  private val pieces = Vector("a", "word ", "\n", "\n\n", "two\nlines", "e\u0301", "\ud83d\ude00", " ")

  private def edited(random: Random, from: Edited): Edited =
    val at    = random.nextInt(from.content.weight + 1)
    val text  = from.content.collect()
    val whole = at - (if at > 0 && at < text.length && Character.isLowSurrogate(text.charAt(at)) then 1 else 0)
    if random.nextBoolean() || whole == from.content.weight then
      val piece = pieces(random.nextInt(pieces.size))
      Edited(from.content.insert(whole, piece).getOrElse(from.content), whole + piece.length)
    else
      val end    = (whole + 1 + random.nextInt(12)).min(text.length)
      val wholly = if end < text.length && Character.isLowSurrogate(text.charAt(end)) then end + 1 else end
      Edited(from.content.delete(whole, wholly).getOrElse(from.content), whole)

  "A document edited many times" should "read as one built from scratch does, after every edit" in
    (1 to 40).foreach { seed =>
      val random = Random(seed)
      val start  = Edited(Rope(List.fill(seed % 9)("some words on a line").mkString("\n")), 0)
      val first  = ScreenReaderTree.empty.next(showing(start.content, 0), unpainted)
      val _ = (1 to 60).foldLeft((start, first.tree, first.update.nodes.toMap)) {
        case ((document, tree, held), n) =>
          val after = edited(random, document)
          val step  = tree.next(showing(after.content, after.caret), unpainted)
          val fresh = ScreenReaderTree.empty.next(showing(after.content, after.caret), unpainted).tree
          val told  = held ++ step.update.nodes
          withClue(s"seed $seed, edit $n: ") {
            read(step.tree) shouldBe read(fresh)
            step.tree.whole.nodes.foreach((id, node) => told(id) shouldBe node)
          }
          (after, step.tree, told)
      }
    }

  it should "read as one built from scratch does when only a section of it is given" in {
    val lines = (0 until 9000).map(n => f"line number $n%05d").mkString("\n")
    val start = Edited(Rope(lines), 90000)
    val first = ScreenReaderTree.empty.next(showing(start.content, start.caret), unpainted).tree
    val keys  = List("x", "\n", "\n", "yz", " ", "\n") ++ List.fill(6)("q")
    val (end, tree) = keys.foldLeft((start, first)) {
      case ((document, tree), key) =>
        val after = Edited(inserted(document.content, document.caret, key), document.caret + key.length)
        (after, tree.next(showing(after.content, after.caret), unpainted).tree)
    }
    val text = read(tree)._1.map(_.text).mkString
    val from = end.content.collect().indexOf(text)
    val section = ReadableSection.around(
      end.content,
      end.caret,
      Some(ReadableSection.around(start.content, start.caret, None, ReadableSection.Limits.Default)),
      ReadableSection.Limits.Default
    )
    (from, from + text.length) shouldBe (section.from, section.until)
  }

  it should "still have every line's own number when one is dropped or added at the end of the section" in {
    val content = Rope((0 until 9000).map(n => f"line number $n%05d").mkString("\n"))
    val shown   = ScreenReaderTree.empty.next(showing(content, 90000), unpainted)
    val broken  = shown.tree.next(showing(inserted(content, 90000, "\n"), 90001), unpainted)

    broken.update.nodes.size should be <= 5
  }

  private def typedInto(lines: Int): () => ScreenReaderTree.Step =
    val content = Rope(List.fill(lines)("the quick brown fox jumps over the lazy dog").mkString("\n"))
    val caret   = content.weight / 2
    val tree    = ScreenReaderTree.empty.next(showing(content, caret), unpainted).tree
    val typed   = showing(inserted(content, caret, "x"), caret + 1)
    () => tree.next(typed, unpainted)

  "A key typed into a long document" should "not cost what its lines hold" in {
    val (short, long)     = (500, 3500)
    val (fewer, more)     = SettledAllocation.perCallRequired(typedInto(short), typedInto(long))
    val bytesPerExtraLine = (more - fewer).toDouble / (long - short)
    withClue(s"$fewer bytes at $short lines, $more at $long: ")(bytesPerExtraLine should be < 24.0)
  }
