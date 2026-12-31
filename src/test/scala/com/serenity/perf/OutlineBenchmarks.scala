package com.serenity.perf

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.config.StatusSegment
import com.serenity.document.{BookOutlineReader, DocumentOutline, SectionWordCounts}
import com.serenity.lsp.config.LanguageId
import com.serenity.manuscript.ManuscriptProject
import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.manager.HeadingPicker
import com.serenity.state.models.{AppState, BookOutline, Buffer, BufferId, StatusLineText}
import com.serenity.text.SectionWordMemo
import com.serenity.ui.layout.Symbol

/** What the outline costs on a novel (#3225): a Markdown manuscript of about 120,000 words in 30 chapters of four
  * scenes. `parse` is the headings alone, what every outline refresh did before sections were counted. `section_words`
  * counts every section on top of headings already found: `cold` with nothing remembered, as on opening a document, and
  * `after_edit` with one scene changed since the last count, as on the refresh after a keystroke.
  *
  * `book` is the same novel as a book of 30 chapter files beside a `manuscript.conf`: `read.cold` reads and counts
  * every file, `read.unchanged` finds every file as it was read last, and `picker_open` opens Go to Heading over the
  * book with chapter one in the editor, as each open does once the book has been read. `status_goal` is the status
  * line's word goal segment over that book, which every frame that shows the status line renders.
  */
private[perf] object OutlineBenchmarks:

  given Balance = Balance.default

  private val Chapters         = 30
  private val ScenesPerChapter = 4
  private val WordsPerScene    = 1000

  private def chapter(number: Int): String =
    val sentence = "She walked to the window and watched the rain gather over the harbour. "
    val scene    = (sentence * (WordsPerScene / sentence.split(' ').count(_.nonEmpty))).trim
    s"# Chapter $number\n\n" + (1 to ScenesPerChapter).map(s => s"## Scene $s\n\n$scene\n").mkString("\n")

  private def markdown(text: String): Buffer =
    val buffer = Buffer.fromString(BufferId(1), text)
    buffer.copy(document = buffer.document.copy(language = Some(LanguageId.Markdown)))

  private def novel: Buffer = markdown((1 to Chapters).map(chapter).mkString("\n"))

  private def bookOnDisk(): ManuscriptProject =
    val dir = TestTemp.directory("outline-book")
    val sources = (1 to Chapters).toList.map(number =>
      Files.writeString(dir.resolve(f"$number%02d.md"), chapter(number), StandardCharsets.UTF_8)
    )
    ManuscriptProject(dir, sources)

  private def editingFirstChapter(project: ManuscriptProject, book: BookOutline): AppState =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val first              = project.sources.headOption.getOrElse(project.dir.resolve("01.md"))
    val fresh              = markdown(Files.readString(first, StandardCharsets.UTF_8))
    val buffer             = fresh.copy(id = bufferId, document = fresh.document.copy(filePath = Some(first)))
    val state = opened.copy(
      persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, buffer)),
      runtime = opened.runtime.copy(bookOutline = Some(book))
    )
    EditorState.focusBuffer(EditorState.rebalancePanes(state, Some(bufferId)), bufferId)

  private def pickerShown(state: AppState): Boolean =
    HeadingPicker.withPickerOpened(state).exists(HeadingPicker.isOpen)

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    lazy val buffer                 = novel
    lazy val headings: List[Symbol] = DocumentOutline.forBuffer(buffer)
    // One word typed into the last scene: the headings stay where they were.
    lazy val edited =
      buffer.document.content.insert(buffer.document.content.weight - 1, " again") match
        case Some(rope) => rope
        case None       => buffer.document.content
    lazy val memo = SectionWordMemo()
    List(
      BenchmarkRunner.Benchmark.building(buffer)(
        BenchmarkRunner.Benchmark(
          "outline.parse.novel_120k",
          20,
          40,
          () => assert(DocumentOutline.forBuffer(buffer).size == Chapters * (ScenesPerChapter + 1)),
          () => DocumentOutline.forBuffer(buffer)
        )
      ),
      BenchmarkRunner.Benchmark.building(headings)(
        BenchmarkRunner.Benchmark(
          "outline.section_words.cold.novel_120k",
          10,
          30,
          () => assert(SectionWordCounts.attach(buffer.document.content, headings).flatMap(_.words).sum > 100_000),
          () => SectionWordCounts.attach(buffer.document.content, headings, SectionWordMemo())
        )
      ),
      BenchmarkRunner.Benchmark.building((headings, edited, memo))(
        BenchmarkRunner.Benchmark(
          "outline.section_words.after_edit.novel_120k",
          50,
          200,
          () => assert((edited ne buffer.document.content) && SectionWordCounts.attach(edited, headings).nonEmpty),
          // Each run counts the text before the edit and then after it, so every count follows an edit.
          () =>
            val _ = SectionWordCounts.attach(buffer.document.content, headings, memo)
            SectionWordCounts.attach(edited, headings, memo)
          ,
          minBatch = 10
        )
      )
    ) ::: bookBenchmarks()

  private def bookBenchmarks(): List[BenchmarkRunner.Benchmark] =
    lazy val project                            = bookOnDisk()
    lazy val book                               = BookOutlineReader.read(project, None).unsafeRunSync()
    lazy val editing                            = editingFirstChapter(project, book)
    def readBook(previous: Option[BookOutline]) = BookOutlineReader.read(project, previous).unsafeRunSync()
    List(
      BenchmarkRunner.Benchmark.building(project)(
        BenchmarkRunner.Benchmark(
          "outline.book.read.cold.novel_30_files",
          5,
          20,
          () => assert(readBook(None).sources.flatMap(_.headings.toOption).flatten.size == Chapters * 5),
          () => readBook(None)
        )
      ),
      BenchmarkRunner.Benchmark.building(book)(
        BenchmarkRunner.Benchmark(
          "outline.book.read.unchanged.novel_30_files",
          20,
          100,
          () => assert(readBook(Some(book)).sources.zip(book.sources).forall(_ eq _)),
          () => readBook(Some(book))
        )
      ),
      BenchmarkRunner.Benchmark.building(editing)(
        BenchmarkRunner.Benchmark(
          "outline.book.picker_open.novel_30_files",
          20,
          100,
          () => assert(pickerShown(editing)),
          () => HeadingPicker.withPickerOpened(editing)
        )
      ),
      BenchmarkRunner.Benchmark.building(editing)(
        BenchmarkRunner.Benchmark(
          "outline.book.status_goal.novel_30_files",
          50,
          200,
          () => assert(StatusLineText.render(editing, List(StatusSegment.WordGoal)).exists(_.contains("in the book"))),
          () => StatusLineText.render(editing, List(StatusSegment.WordGoal)),
          minBatch = 10
        )
      )
    )
