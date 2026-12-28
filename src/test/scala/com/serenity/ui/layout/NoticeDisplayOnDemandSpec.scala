package com.serenity.ui.layout

import com.serenity.state.models.{BufferId, Notice, NoticeLevel, SurfaceContent}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a notice shows of its focus key and queue is read only to resolve a notice (#2445, D2a): a frame resolves a tab
  * bar or any other surface without working it out.
  */
class NoticeDisplayOnDemandSpec extends AnyFlatSpec with Matchers:

  private val rect = LayoutRect(0, 0, 60, 6)

  private val notNotices = List(
    SurfaceContent.QuickInfo("two\nlines"),
    SurfaceContent.MarkdownPreview(BufferId(1), "notes.md"),
    SurfaceContent.TabBar(Nil, None)
  )

  "A surface that is not a notice" should "resolve without reading the notice display" in
    notNotices.foreach { content =>
      noException should be thrownBy
        SurfaceContentResolver.resolve(
          content,
          rect,
          SurfaceRenderMode.Floating,
          noticeDisplay = fail(s"the notice display was read for $content")
        )
    }

  "A notice" should "resolve with the display it is given, focused or not, with or without a queue" in {
    val notice = Notice(NoticeLevel.Error, "Couldn't save notes.md: the disk is full.", hint = Some("esc dismiss"))
    List(
      NoticeContent.NoticeDisplay(focused = false, focusKey = Some("F6"), queued = 0),
      NoticeContent.NoticeDisplay(focused = true, focusKey = Some("Ctrl+F6"), queued = 2),
      NoticeContent.NoticeDisplay(focused = false, focusKey = None, queued = 1)
    ).foreach { display =>
      SurfaceContentResolver.resolve(
        SurfaceContent.Notice(notice, None),
        rect,
        SurfaceRenderMode.Floating,
        noticeDisplay = display
      ) shouldBe NoticeContent.resolve(notice, rect, display)
    }
  }
