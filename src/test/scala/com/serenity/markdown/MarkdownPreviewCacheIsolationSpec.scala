package com.serenity.markdown

import cats.effect.IO
import cats.effect.syntax.all.*
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #1677: `MarkdownPreviewCache` (the inline-document and preview-row caches backing [[MarkdownDocumentPreview]]) used
  * to live as a JVM-wide singleton `object`, shared by every caller and every concurrently-running spec in the same
  * JVM. It is instance-scoped now -- one instance per render-owning entity, held on
  * [[com.serenity.state.manager.RenderCaches]] alongside the render/mouse-hit-testing caches
  * `RenderCachesIsolationSpec` already covers -- so this pins the same acceptance criterion for this cache
  * specifically: two independently constructed instances share no state, including under concurrent access, and a
  * single instance still behaves like the old cache did for its own repeated calls.
  */
class MarkdownPreviewCacheIsolationSpec extends AnyFlatSpec with Matchers:

  private def render(source: String, cache: MarkdownPreviewCache): Vector[MarkdownDocumentPreview.InlinePreviewLine] =
    MarkdownDocumentPreview.renderInlineDocument(source.linesIterator.toVector, cache)

  "Two independently constructed MarkdownPreviewCache instances" should
    "never let one answer a lookup the other cached" in {
      val cacheA = MarkdownPreviewCache()
      val cacheB = MarkdownPreviewCache()

      val first  = render("# Cached", cacheA)
      val second = render("# Cached", cacheB)

      // Same input, but a fresh render on `cacheB` -- a shared JVM-wide cache would have returned `first` unchanged.
      second should not be theSameInstanceAs(first)
      second shouldBe first
    }

  "A single MarkdownPreviewCache instance" should "still reuse a rendered inline document across repeated calls" in {
    val cache  = MarkdownPreviewCache()
    val source = "# Cached\n\nBody"

    val first  = render(source, cache)
    val second = render(source, cache)

    second should be theSameInstanceAs first
  }

  it should "never let one manager's cached render answer for another's under concurrent access" in {
    def renderAndCheck(cache: MarkdownPreviewCache, tag: Int): IO[Unit] = IO {
      val source = s"# Doc $tag"
      val first  = render(source, cache)
      val second = render(source, cache)
      second should be theSameInstanceAs first
      second.map(_.text) should contain(s"Doc $tag")
    }

    val cacheA = MarkdownPreviewCache()
    val cacheB = MarkdownPreviewCache()

    val program =
      (0 until 40).toList.parTraverseN(16) { i =>
        if i % 2 == 0 then renderAndCheck(cacheA, i) else renderAndCheck(cacheB, i)
      }

    program.unsafeRunSync()
  }
end MarkdownPreviewCacheIsolationSpec
