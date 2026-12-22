package com.serenity.markdown

import java.lang.ref.WeakReference
import java.util.LinkedHashMap
import java.util.concurrent.atomic.AtomicReference

import scala.util.hashing.MurmurHash3

import com.serenity.rope.Rope

/** Bounded render caches backing [[MarkdownDocumentPreview]], split out so the rendering logic itself isn't buried
  * under cache bookkeeping. Every cache here is a plain size-bounded LRU (`LinkedHashMap` in access-order mode), keyed
  * on a fingerprint of its input rather than the input itself, so repeated renders of unchanged content are free.
  *
  * `LinkedHashMap` + `synchronized` rather than `Ref[IO, ...]`: every reader/writer of these maps
  * (`MarkdownDocumentPreview.renderInlineDocument`/`panelPreviewRows`) is a plain synchronous `def` called from the
  * renderer's paint path, not from inside an IO fiber, so a `Ref`-backed cache would just have every call site force
  * its `IO` via `unsafeRunSync` right back into the synchronous signature these callers need -- hiding a plain mutable
  * map behind an effect type nothing here ever suspends on. This is the same tradeoff already settled for
  * [[com.serenity.ui.renderer.RendererFrameState.BoundedRefCache]] (#1431/#1434) and `ThemeManager`'s highlight/lex
  * caches (#1412/#1431/#1434). Unlike those two `AtomicReference`-backed caches, each map here is mutated in place
  * rather than swapped by reference (there is no immutable snapshot to compare-and-set between), so `synchronized`
  * around each `get`/`put` is the direct equivalent for a mutable `LinkedHashMap` -- the critical sections are short,
  * so contention is not a concern in this rendering hot path.
  *
  * Instance-scoped (issue #1677): one instance is created per render-owning entity (held on
  * [[com.serenity.state.manager.RenderCaches]], threaded through [[com.serenity.ui.renderer.RenderContext]] and
  * [[MarkdownDocumentPreview]]'s own entry points to every caller) rather than a JVM-wide singleton `object`, so two
  * independently constructed instances share no cache state.
  */
final class MarkdownPreviewCache private[markdown] ():
  import MarkdownPreviewCache.*

  private val inlineDocumentCache =
    new LinkedHashMap[InlineDocumentCacheKey, MarkdownDocumentPreview.InlinePreviewIndex](
      MaxCachedInlineDocuments,
      0.75f,
      true
    ):
      override def removeEldestEntry(
        eldest: java.util.Map.Entry[InlineDocumentCacheKey, MarkdownDocumentPreview.InlinePreviewIndex]
      ): Boolean =
        size() > MaxCachedInlineDocuments

  private val previewRowsMemo = AtomicReference(List.empty[PreviewRowsEntry])

  /** The preview rows of the few most recently shown documents, found again by the identity of the document's `Rope`
    * rather than by its text: a `Rope` is persistent, so an unedited document is the same object on every frame and
    * recognising it costs nothing, where fingerprinting its text means reading all of it. Identity is used instead of
    * `Document.contentVersion` because undo restores an older document with its older version number, after which a
    * fresh edit can reach a version that already named different text. The weak reference lets a closed document's
    * `Rope` be collected.
    */
  private[markdown] def cachedPreviewRows(content: Rope, rowCount: Int)(render: => Vector[String]): Vector[String] =
    previewRowsMemo.get.find(_.matches(content, rowCount)).map(_.rows).getOrElse {
      val rendered = render
      val _ = previewRowsMemo.updateAndGet(current =>
        (PreviewRowsEntry(WeakReference(content), rowCount, rendered) :: current
          .filter(entry => Option(entry.content.get).isDefined)).take(MaxCachedPreviewRowSets)
      )
      rendered
    }

  private[markdown] def cachedInlineDocument(key: InlineDocumentCacheKey)(
    build: => MarkdownDocumentPreview.InlinePreviewIndex
  ): MarkdownDocumentPreview.InlinePreviewIndex =
    inlineDocumentCache.synchronized(Option(inlineDocumentCache.get(key))).getOrElse {
      val index = build
      inlineDocumentCache.synchronized {
        val _ = inlineDocumentCache.put(key, index)
      }
      index
    }

object MarkdownPreviewCache:

  def apply(): MarkdownPreviewCache = new MarkdownPreviewCache()

  private val MaxCachedInlineDocuments = 32
  private val MaxCachedPreviewRowSets  = 4

  final private case class PreviewRowsEntry(content: WeakReference[Rope], rowCount: Int, rows: Vector[String]):
    def matches(candidate: Rope, candidateRowCount: Int): Boolean =
      rowCount == candidateRowCount && Option(content.get).exists(_ eq candidate)

  final case class SourceLinesFingerprint(lineCount: Int, totalLength: Int, hash: Int)

  object SourceLinesFingerprint:

    def from(sourceLines: Vector[String]): SourceLinesFingerprint =
      SourceLinesFingerprint(
        lineCount = sourceLines.length,
        totalLength = sourceLines.map(_.length).sum,
        hash = MurmurHash3.orderedHash(sourceLines)
      )

  final case class InlineDocumentCacheKey(source: SourceLinesFingerprint)
