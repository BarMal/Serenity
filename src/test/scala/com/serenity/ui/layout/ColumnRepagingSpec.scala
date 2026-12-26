package com.serenity.ui.layout

import com.serenity.richtext.{ParagraphRole, RichTextDocument, RichTextPosition, RichTextRange}
import com.serenity.rope.{Balance, Rope}
import com.serenity.state.models.{Buffer, BufferId, TextVisualLine, Viewport}
import com.serenity.testkit.TestMeasure
import com.serenity.ui.fonts.FontLoader
import com.serenity.ui.layout.ColumnPaging.ColumnStart
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A page of columns laid out again after an edit keeps the columns the edit cannot reach, and lays out only from the
  * first one it can: a column is decided by the lines from the page's start to where the next column starts, so while
  * none of those lines changed, in text or in how its paragraph lays out, the column is the one it was. Every page here
  * must equal the page laid out from nothing.
  */
class ColumnRepagingSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(0)
  private val font     = FontLoader.previewCodeSpec(FontLoader.FontConfig())
  private val width    = 30
  private val columns  = 4
  private val topLine  = 20

  /** Lines that wrap to one to four rows of a 30-cell column. */
  private val text: String =
    (0 until 120).map(i => s"line $i " + ("word " * (i * 7 % 23))).mkString("\n")

  private def bufferOf(content: String): Buffer =
    Buffer
      .fromString(bufferId, content)
      .copy(viewport =
        Viewport(topLine = topLine, leftColumn = 0, visibleColumns = width, visibleLines = 10, topVisualLine = 0)
      )

  /** `buffer` with `content`, as an edit the document records. */
  private def edited(buffer: Buffer, content: String): Buffer =
    buffer.copy(document = buffer.document.replacedWith(Rope(content)))

  private def withRoles(buffer: Buffer, roles: Map[Int, ParagraphRole]): Buffer =
    val content = buffer.document.content.toString
    val document = roles.foldLeft(RichTextDocument.fromPlainText(content)) {
      case (doc, (line, role)) =>
        doc.setParagraphRole(RichTextRange(RichTextPosition(line, 0), RichTextPosition(line, 0)), role)
    }
    buffer.copy(richText = buffer.richText.copy(richTextDocument = Some(document)))

  private def page(buffer: Buffer, wrapCache: WrappedLineCache): Vector[Vector[TextVisualLine]] =
    TextLayoutSnapshot.columnChunksForBuffer(
      buffer,
      columnWidthPx = width,
      font = font,
      cellMetricsOverride = Some(CellMetrics.cellUnit),
      forceCellLayout = true,
      columnCount = columns,
      wrapCache = wrapCache
    )

  /** Lays every buffer out on one cache, as a pane does keystroke after keystroke, and each on a fresh one. */
  private def sameAsFromNothing(buffers: List[(String, Buffer)]): Unit =
    val kept = TestMeasure.wrapCache()
    buffers.foreach { (label, buffer) =>
      withClue(s"$label: ")(page(buffer, kept) shouldBe page(buffer, TestMeasure.wrapCache()))
    }

  private def lineOf(content: String, line: Int): Int =
    content.linesIterator.take(line).map(_.length + 1).sum

  private def insertedAt(content: String, line: Int, column: Int, inserted: String): String =
    val at = lineOf(content, line) + column
    content.take(at) + inserted + content.drop(at)

  private def removedLine(content: String, line: Int): String =
    val from = lineOf(content, line)
    val to   = lineOf(content, line + 1)
    content.take(from) + content.drop(to)

  "A page laid out after an edit" should "be the page laid out from nothing, wherever the edit is" in {
    val start = bufferOf(text)
    sameAsFromNothing(
      List(
        "the first page"                       -> start,
        "a word typed before the page"         -> edited(start, insertedAt(text, 5, 3, "more words here ")),
        "a word typed in the first column"     -> edited(start, insertedAt(text, topLine + 1, 4, "more words here ")),
        "a word typed in the third column"     -> edited(start, insertedAt(text, topLine + 14, 4, "word word ")),
        "a word typed in the last column"      -> edited(start, insertedAt(text, topLine + 22, 4, "word word word ")),
        "a word typed after the page"          -> edited(start, insertedAt(text, 110, 2, "word ")),
        "a line broken in the second column"   -> edited(start, insertedAt(text, topLine + 8, 6, "\n")),
        "a line removed in the second column"  -> edited(start, removedLine(text, topLine + 8)),
        "every line after the page start gone" -> edited(start, text.take(lineOf(text, topLine + 2)))
      )
    )
  }

  it should "be the page laid out from nothing while keystrokes follow one another" in {
    val random = new scala.util.Random(3102)
    val typed = (0 until 40).scanLeft(bufferOf(text)) { (buffer, _) =>
      val content = buffer.document.content.toString
      val line    = topLine + random.nextInt(30)
      val column  = random.nextInt(8)
      edited(buffer, insertedAt(content, line, column, if random.nextInt(5) == 0 then " " else "e"))
    }
    sameAsFromNothing(typed.zipWithIndex.map((buffer, index) => s"keystroke $index" -> buffer).toList)
  }

  it should "be the page laid out from nothing after an undo, a reload and the edit before them" in {
    val start  = bufferOf(text)
    val typed  = edited(start, insertedAt(text, topLine + 14, 4, "word word "))
    val undone = edited(typed, text)
    val reloaded =
      undone.copy(document = undone.document.withContent(Rope(insertedAt(text, topLine + 3, 0, "reloaded "))))
    sameAsFromNothing(List("the first page" -> start, "typed" -> typed, "undone" -> undone, "reloaded" -> reloaded))
  }

  it should "be the page laid out from nothing when a paragraph's role changes without its text" in {
    val start = withRoles(bufferOf(text), Map.empty)
    sameAsFromNothing(
      List(
        "the first page"                         -> start,
        "a heading made in the first column"     -> withRoles(start, Map(topLine + 1 -> ParagraphRole.Heading(1))),
        "the heading gone"                       -> withRoles(start, Map.empty),
        "a drop cap on the page's first line"    -> withRoles(start, Map(topLine -> ParagraphRole.dropCap())),
        "a heading made in a column kept before" -> withRoles(start, Map(topLine + 14 -> ParagraphRole.Heading(2)))
      )
    )
  }

  "Laying a page out after an edit" should "place none of the lines before the first column the edit reaches" in {
    val placedLines = java.util.concurrent.ConcurrentLinkedQueue[Int]()
    val counted     = TestMeasure.wrapCache()
    val buffer      = bufferOf(text)
    def pager(of: Buffer, counting: Boolean) =
      val inner = TextLayoutSnapshotColumnMode.pagerFor(
        of,
        width,
        font,
        of.viewport.visibleLines,
        Some(CellMetrics.cellUnit),
        forceCellLayout = true,
        wrapCache = counted
      )
      if counting then inner.countingPlacements(line => placedLines.add(line): Unit) else inner
    val start  = ColumnStart(topLine, 0)
    val before = pager(buffer, counting = false).page(start, columns)
    before.boundaries should have size (columns - 1).toLong
    // An edit in the last column: every column before it closed reading only lines the edit did not touch.
    val editLine = before.boundaries.last.line + 1
    val resumeAt = before.boundaries.last.line
    val after    = edited(buffer, insertedAt(text, editLine, 2, "word "))
    val repaged  = pager(after, counting = true).repage(before, firstDirtyLine = editLine)

    repaged.columns shouldBe pager(after, counting = false).page(start, columns).columns
    repaged.columns.take(columns - 1) shouldBe before.columns.take(columns - 1)
    import scala.jdk.CollectionConverters.*
    val placed = placedLines.asScala.toList
    placed should not be empty
    withClue(s"lines placed before line $resumeAt, where the last column closed: ")(
      placed.filter(_ < resumeAt) shouldBe empty
    )
  }

  /** A page whose second line is one long paragraph that runs from the first column into the second. */
  private val longParagraphText: String =
    (0 until 120)
      .map(i => if i == topLine + 1 then "long " + ("paragraph words " * 40) else s"line $i " + ("word " * (i % 5)))
      .mkString("\n")

  "Laying a page out after an edit inside a paragraph" should
    "keep the columns that closed on rows of it the edit cannot change" in {
      val placedLines = java.util.concurrent.ConcurrentLinkedQueue[Int]()
      val counted     = TestMeasure.wrapCache()
      val buffer      = bufferOf(longParagraphText)
      val dirtyLine   = topLine + 1
      def pager(of: Buffer, counting: Boolean) =
        val inner = TextLayoutSnapshotColumnMode.pagerFor(
          of,
          width,
          font,
          of.viewport.visibleLines,
          Some(CellMetrics.cellUnit),
          forceCellLayout = true,
          wrapCache = counted
        )
        if counting then inner.countingPlacements(line => placedLines.add(line): Unit) else inner
      val start  = ColumnStart(topLine, 0)
      val before = pager(buffer, counting = false).page(start, columns)
      before.boundaries.headOption.map(_.line) shouldBe Some(dirtyLine)
      // Typed near the paragraph's end, in the second column: its rows in the first column are what they were.
      val after   = edited(buffer, insertedAt(longParagraphText, dirtyLine, 600, "typed "))
      val fresh   = pager(after, counting = false).page(start, columns)
      val oldRows = before.columns.flatten.filter(_.bufferLine == dirtyLine)
      val newRows = fresh.columns.flatten.filter(_.bufferLine == dirtyLine)
      val kept    = math.max(0, oldRows.zip(newRows).takeWhile(_ == _).size - 1)
      kept should be > before.boundaries.head.row

      val repaged = pager(after, counting = true).repage(before, ColumnPaging.DirtyFrom(dirtyLine, kept))

      repaged.columns shouldBe fresh.columns
      repaged.columns.head shouldBe before.columns.head
      import scala.jdk.CollectionConverters.*
      withClue("lines placed before the dirty line: ")(placedLines.asScala.filter(_ < dirtyLine) shouldBe empty)
    }

  it should "lay out from the dirty line's start when none of its rows is known to be unchanged" in {
    val buffer = bufferOf(longParagraphText)
    val cache  = TestMeasure.wrapCache()
    def pager(of: Buffer) = TextLayoutSnapshotColumnMode.pagerFor(
      of,
      width,
      font,
      of.viewport.visibleLines,
      Some(CellMetrics.cellUnit),
      forceCellLayout = true,
      wrapCache = cache
    )
    val start  = ColumnStart(topLine, 0)
    val before = pager(buffer).page(start, columns)
    val after  = edited(buffer, insertedAt(longParagraphText, topLine + 1, 3, "typed "))
    pager(after).repage(before, ColumnPaging.DirtyFrom(topLine + 1, 0)).columns shouldBe
      pager(after).page(start, columns).columns
  }

  it should "be the page laid out from nothing when the paragraph has a drop cap" in {
    val dropCap = Map(topLine + 1 -> ParagraphRole.dropCap())
    val buffer  = withRoles(bufferOf(longParagraphText), dropCap)
    val cache   = TestMeasure.wrapCache()
    def pager(of: Buffer) = TextLayoutSnapshotColumnMode.pagerFor(
      of,
      width,
      font,
      of.viewport.visibleLines,
      Some(CellMetrics.cellUnit),
      forceCellLayout = true,
      wrapCache = cache
    )
    val start   = ColumnStart(topLine, 0)
    val before  = pager(buffer).page(start, columns)
    val after   = withRoles(edited(buffer, insertedAt(longParagraphText, topLine + 1, 600, "typed ")), dropCap)
    val fresh   = pager(after).page(start, columns)
    val oldRows = before.columns.flatten.filter(_.bufferLine == topLine + 1)
    val newRows = fresh.columns.flatten.filter(_.bufferLine == topLine + 1)
    val kept    = math.max(0, oldRows.zip(newRows).takeWhile(_ == _).size - 1)
    pager(after).repage(before, ColumnPaging.DirtyFrom(topLine + 1, kept)).columns shouldBe fresh.columns
  }

  "The pages a layout keeps" should "keep the columns closed on rows of the edited paragraph its wrap left alone" in {
    val placedLines = java.util.concurrent.ConcurrentLinkedQueue[Int]()
    val cache       = TestMeasure.wrapCache()
    val pages       = ColumnPages()
    val dirtyLine   = topLine + 1
    def pager(of: Buffer) = TextLayoutSnapshotColumnMode.pagerFor(
      of,
      width,
      font,
      of.viewport.visibleLines,
      Some(CellMetrics.cellUnit),
      forceCellLayout = true,
      wrapCache = cache
    )
    def pageOf(of: Buffer, laidOutBy: ColumnPager) =
      pages.pageFor(
        of,
        inputs,
        VisualLineIndexStore.stampOf(laidOutBy.richText),
        laidOutBy,
        ColumnStart(topLine, 0),
        columns
      )
    val buffer = bufferOf(longParagraphText)
    val before = pageOf(buffer, pager(buffer))
    before.boundaries.headOption.map(_.line) shouldBe Some(dirtyLine)
    val after = edited(buffer, insertedAt(longParagraphText, dirtyLine, 600, "typed "))

    val repaged = pageOf(after, pager(after).countingPlacements(line => placedLines.add(line): Unit))

    repaged.columns shouldBe pager(after).page(ColumnStart(topLine, 0), columns).columns
    import scala.jdk.CollectionConverters.*
    withClue("lines placed from the page's start: ")(placedLines.asScala.filter(_ < dirtyLine) shouldBe empty)
  }

  private val inputs = PageInputs(
    width,
    font,
    Some(CellMetrics.cellUnit),
    forceCellLayout = true,
    proseScale = 1.0f,
    dropCapsEnabled = true,
    tabSize = 4,
    headings = com.serenity.ui.theme.HeadingSettings.default,
    openings = com.serenity.ui.openings.OpeningSettings.default,
    dropCapGapEm = DropCapLayout.DefaultGapEm,
    fallback = com.serenity.ui.fonts.FontFallback.Default,
    visibleLines = 10
  )
