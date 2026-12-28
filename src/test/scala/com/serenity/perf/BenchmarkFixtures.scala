package com.serenity.perf

import com.serenity.lsp.config.LanguageId
import com.serenity.richtext.{InlineMark, RichTextDocument, RichTextParagraph, RichTextRun, RichTextStyle}
import com.serenity.rope.Balance
import com.serenity.state.models.{
  AppState,
  Buffer,
  BufferId,
  CursorPosition,
  EditingState,
  EditorPane,
  PaneId,
  Viewport
}
import com.serenity.ui.layout.{Layout, ViewportSize}
import com.serenity.ui.theme.Theme
import com.serenity.{ChromeOn, TestWorkspaceTrees}

/** Documents and editor states the benchmarks run against, kept apart from the measurements so that adding a benchmark
  * and adding a fixture stay separate edits.
  */
private[perf] object BenchmarkFixtures:

  given Balance = Balance.default

  val viewportSize: ViewportSize = ViewportSize(120, 40)

  def editorState(content: String, language: Option[LanguageId]): AppState =
    val paneId     = PaneId(0)
    val bufferId   = BufferId(1)
    val baseBuffer = Buffer.fromString(bufferId, content)
    val buffer = baseBuffer
      .copy(
        document = baseBuffer.document.copy(language = language),
        viewport =
          Viewport(topLine = 0, leftColumn = 0, visibleColumns = viewportSize.width, visibleLines = viewportSize.height)
      )
    AppState.initial.copy(
      persisted = AppState.initial.persisted.copy(
        buffers = Map(bufferId -> buffer),
        bufferOrder = List(bufferId),
        layout = Layout(
          editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
          activeEditorPaneId = Some(paneId),
          workspaceTree = Some(TestWorkspaceTrees.linear(paneId))
        ),
        theme = Theme.light,
        config = ChromeOn.config.withLineNumbers(false).withoutStatusLine.withWordWrap(false)
      ),
      // AppState.initial seeds runtime.nextBufferId = BufferId(1) to follow its own initial buffer 0. This fixture
      // replaces the buffer map wholesale with a hand-picked BufferId(1), so nextBufferId must move past it too --
      // otherwise AppStateValidation.validationErrors (the validated-commit benchmark fixtures call
      // AppStateValidation.validated) reports "Next buffer ID collides with an existing
      // buffer: 1".
      runtime = AppState.initial.runtime.copy(nextBufferId = BufferId(bufferId.value + 1))
    )

  /** `count` buffers of `content` open at once, as tabs, with the first one shown in the pane. */
  /** `state` with buffer `id` read as `language`, as opening a file of that kind reads it. */
  private[perf] def inLanguage(id: BufferId, language: Option[LanguageId])(state: AppState): AppState =
    state.persisted.buffers.get(id).filter(_ => language.nonEmpty) match
      case Some(buffer) =>
        val read = buffer.copy(document = buffer.document.copy(language = language))
        state.copy(persisted = state.persisted.copy(buffers = state.persisted.buffers.updated(id, read)))
      case None => state

  def editorStateWithBuffers(count: Int, content: String): AppState =
    val base    = editorState(content, None)
    val opened  = (2 to count).map(id => BufferId(id) -> Buffer.fromString(BufferId(id), content)).toMap
    val buffers = base.persisted.buffers ++ opened
    base.copy(
      persisted = base.persisted.copy(buffers = buffers, bufferOrder = buffers.keys.toList.sortBy(_.value)),
      runtime = base.runtime.copy(nextBufferId = BufferId(count + 1))
    )

  def editorStateForRichDocument(document: RichTextDocument): AppState =
    val base = editorState(document.plainText, None)
    base.copy(persisted =
      base.persisted.copy(buffers =
        base.persisted.buffers.view
          .mapValues(buffer => buffer.copy(richText = buffer.richText.copy(richTextDocument = Some(document))))
          .toMap
      )
    )

  def deepViewport: Viewport =
    Viewport(topLine = 10_000, leftColumn = 0, visibleColumns = viewportSize.width, visibleLines = viewportSize.height)

  def scrolledToDeepViewport(state: AppState): AppState =
    state.copy(persisted =
      state.persisted.copy(buffers = state.persisted.buffers.view.mapValues(_.copy(viewport = deepViewport)).toMap)
    )

  def largeSingleLineJson(entries: Int): String =
    (1 to entries).map(i => s""""k$i":$i""").mkString("{", ",", "}")

  def largeMultilineDocument(lines: Int): String =
    (1 to lines)
      .map(i => s"Line $i with enough text to exercise wrapping, comments, and cursor movement.")
      .mkString("\n")

  private val loremWords = Vector(
    "lorem",
    "ipsum",
    "dolor",
    "sit",
    "amet",
    "consectetur",
    "adipiscing",
    "elit",
    "sed",
    "do",
    "eiusmod",
    "tempor",
    "incididunt",
    "ut",
    "labore",
    "et",
    "dolore",
    "magna",
    "aliqua",
    "enim",
    "ad",
    "minim",
    "veniam",
    "quis",
    "nostrud",
    "exercitation",
    "ullamco",
    "laboris",
    "nisi",
    "aliquip",
    "ex",
    "ea",
    "commodo",
    "consequat"
  )

  /** Deterministic lorem ipsum: paragraphs of 40-120 words separated by blank lines, like prose a writer keeps. */
  def loremIpsumProse(paragraphs: Int): String =
    val random = new scala.util.Random(1798L)
    (1 to paragraphs)
      .map { _ =>
        val sentence = Vector.fill(40 + random.nextInt(81))(loremWords(random.nextInt(loremWords.size))).mkString(" ")
        sentence.capitalize + "."
      }
      .mkString("\n\n")

  /** One paragraph of exactly `chars` characters: the lorem words in order, single-spaced, never ending on a space. */
  def longParagraph(chars: Int): String =
    val text = LazyList.continually(loremWords).flatten.flatMap(word => ' ' +: word).drop(1).take(chars).mkString
    if text.endsWith(" ") then text.dropRight(1) + "." else text

  /** Seeded lowercase letters with about one in six a space, so typed text never repeats the way a..z cycling does. */
  def randomLetters(seed: Long): Iterator[Char] =
    val random = new scala.util.Random(seed)
    Iterator.continually(if random.nextInt(6) == 0 then ' ' else ('a' + random.nextInt(26)).toChar)

  def largeFindDocument(matches: Int): String =
    (1 to matches).map(index => s"needle $index with replacement candidate").mkString("\n")

  def largeMarkdownDocument(sections: Int): Vector[String] =
    (1 to sections).toVector.flatMap { section =>
      Vector(
        s"## Section $section",
        "",
        s"Paragraph with **bold** text, `code`, and [a link](https://example.com/$section).",
        "",
        "| Name | Value |",
        "| --- | ---: |",
        s"| item-$section | $section |",
        ""
      )
    }

  def largeRichTextDocument(lines: Int): RichTextDocument =
    RichTextDocument(
      (1 to lines).map { line =>
        RichTextParagraph(
          List(
            RichTextRun(s"Rich paragraph $line ", RichTextStyle.empty.withMark(InlineMark.Bold)),
            RichTextRun("with styled content")
          )
        )
      }.toList
    )

  def withCursorsOnConsecutiveLines(state: AppState, count: Int, fromLine: Int, column: Int): AppState =
    val cursors = (0 until count).toList.map(row => CursorPosition(fromLine + row, column))
    state.copy(persisted =
      state.persisted.copy(buffers =
        state.persisted.buffers.view
          .mapValues(buffer => buffer.copy(editing = EditingState(cursors)))
          .toMap
      )
    )

end BenchmarkFixtures
