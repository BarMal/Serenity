package com.serenity.ui.renderer

import com.serenity.state.models.{Notice, NoticeLevel}
import com.serenity.ui.layout.{LayoutRect, NoticeContent, OverlayTone}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** One label style for every level on the notice strip (#2570 item 9, owner review 5): the label is the level's own
  * colour on the strip's background, with no box behind it for any level.
  */
class NoticeLabelStyleSpec extends AnyFlatSpec with Matchers:

  private val frame = LayoutRect(0, 0, 100, 3)

  private def labelTone(level: NoticeLevel): OverlayTone =
    val content = NoticeContent.resolve(Notice(level, "Saved."), frame)
    content.rows.headOption
      .flatMap(_.segments.headOption)
      .map(_.tone)
      .getOrElse(fail(s"no label painted for $level"))

  "The label of a notice" should "be painted in its level's colour, for every level and theme" in {
    for theme <- List(Theme.dark, Theme.light); level <- NoticeLevel.values do
      OverlaySegmentRowRenderer.toneForeground(labelTone(level), theme) shouldBe Some(NoticeTinting.hue(theme, level))
  }

  it should "have no background of its own for any level" in {
    for theme <- List(Theme.dark, Theme.light); level <- NoticeLevel.values do
      withClue(s"$level: ")(OverlaySegmentRowRenderer.toneBackground(labelTone(level), theme) shouldBe None)
  }
