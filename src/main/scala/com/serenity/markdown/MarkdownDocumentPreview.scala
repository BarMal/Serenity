package com.serenity.markdown

import com.serenity.rope.Rope

object MarkdownDocumentPreview:

  final case class InlinePreviewLine(sourceLine: Option[Int], text: String)

  final private[markdown] case class InlinePreviewIndex(
      previewLines: Vector[InlinePreviewLine]
  )

  def renderInlineLine(source: String): String =
    val trimmed = source.trim
    val Heading = """^(#{1,6})\s+(.+)$""".r
    trimmed match
      case Heading(_, text) =>
        MarkdownInlineNormalizer.normalizeInline(text).trim
      case text if text.startsWith(">") =>
        s"| ${MarkdownInlineNormalizer.normalizeInline(text.drop(1)).trim}"
      case text =>
        MarkdownInlineNormalizer.normalizeInline(text)

  def renderInlineLines(sourceLines: Vector[String], cache: MarkdownPreviewCache): Vector[String] =
    renderInlineDocument(sourceLines, cache).map(_.text)

  /** The first `rowCount` preview lines of `content` that are not blank -- what a docked preview panel shows. The
    * document's text is read only when this `Rope` has not been resolved at this height before.
    */
  def panelPreviewRows(content: Rope, rowCount: Int, cache: MarkdownPreviewCache): Vector[String] =
    cache.cachedPreviewRows(content, rowCount) {
      renderInlineLines(content.collect().linesIterator.toVector, cache).take(rowCount).filter(_.trim.nonEmpty)
    }

  def renderInlineDocument(sourceLines: Vector[String], cache: MarkdownPreviewCache): Vector[InlinePreviewLine] =
    inlinePreviewIndex(sourceLines, cache).previewLines

  private def inlinePreviewIndex(sourceLines: Vector[String], cache: MarkdownPreviewCache): InlinePreviewIndex =
    val key = MarkdownPreviewCache.InlineDocumentCacheKey(MarkdownPreviewCache.SourceLinesFingerprint.from(sourceLines))
    cache.cachedInlineDocument(key) {
      buildInlinePreviewIndex(sourceLines)
    }

  private def buildInlinePreviewIndex(sourceLines: Vector[String]): InlinePreviewIndex =
    InlinePreviewIndex(renderInlineDocumentUncached(sourceLines))

  private def renderInlineDocumentUncached(sourceLines: Vector[String]): Vector[InlinePreviewLine] =
    @annotation.tailrec
    def loop(index: Int, acc: Vector[InlinePreviewLine]): Vector[InlinePreviewLine] =
      if index >= sourceLines.length then acc
      else
        MarkdownInlineTablePreview.tableBlockAt(sourceLines, index) match
          case Some(tableBlock) =>
            loop(tableBlock.endIndex + 1, acc ++ tableBlock.previewLines)
          case None =>
            loop(index + 1, acc :+ InlinePreviewLine(Some(index), renderInlineLine(sourceLines(index))))

    loop(0, Vector.empty)

end MarkdownDocumentPreview
