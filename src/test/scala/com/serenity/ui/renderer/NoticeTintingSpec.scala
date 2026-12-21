package com.serenity.ui.renderer

import com.serenity.config.NoticeTint
import com.serenity.state.models.NoticeLevel
import com.serenity.ui.color.RenderColor
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The strip's tint by level (#2570 item 9, owner addition 8): the hue comes from the theme's own level colours, a
  * stronger tint moves further from the panel, and the text on it stays readable in every theme and at every strength.
  */
class NoticeTintingSpec extends AnyFlatSpec with Matchers:

  private val themes = List("dark" -> Theme.dark, "light" -> Theme.light)
  private val tinted = List(NoticeTint.Subtle, NoticeTint.Strong)

  private def distance(a: RenderColor, b: RenderColor): Int =
    math.abs(a.red - b.red) + math.abs(a.green - b.green) + math.abs(a.blue - b.blue)

  "No tint" should "leave the panel's own background" in {
    for (_, theme) <- themes; level <- NoticeLevel.values do
      NoticeTinting.background(theme, level, NoticeTint.Off) shouldBe theme.panel.background
  }

  "A tint" should "move the background off the panel's, for every level" in {
    for (name, theme) <- themes; level <- NoticeLevel.values; tint <- tinted do
      withClue(s"$name $level $tint: ")(
        distance(NoticeTinting.background(theme, level, tint), theme.panel.background) should be > 0
      )
  }

  it should "be further from the panel when stronger" in {
    for (name, theme) <- themes; level <- NoticeLevel.values do
      withClue(s"$name $level: ") {
        val subtle = distance(NoticeTinting.background(theme, level, NoticeTint.Subtle), theme.panel.background)
        val strong = distance(NoticeTinting.background(theme, level, NoticeTint.Strong), theme.panel.background)
        strong should be > subtle
      }
  }

  it should "differ between the levels" in {
    for (name, theme) <- themes; tint <- tinted do
      withClue(s"$name $tint: ") {
        val backgrounds = NoticeLevel.values.toList.map(NoticeTinting.background(theme, _, tint))
        backgrounds.distinct.size shouldBe backgrounds.size
      }
  }

  it should "keep the panel's text readable, in every theme, level and strength" in {
    for (name, theme) <- themes; level <- NoticeLevel.values; tint <- tinted do
      withClue(s"$name $level $tint: ")(
        Theme.contrastRatio(theme.panel.foreground, NoticeTinting.background(theme, level, tint)) should be >= 4.5
      )
  }

  "A level's hue" should "be the theme's own colour for it, with a blue of its own for info" in {
    for (_, theme) <- themes do
      NoticeTinting.hue(theme, NoticeLevel.Error) shouldBe theme.error.foreground
      NoticeTinting.hue(theme, NoticeLevel.Warning) shouldBe theme.warning.foreground
      NoticeTinting.hue(theme, NoticeLevel.Info) shouldBe theme.info.foreground
      NoticeTinting.hue(theme, NoticeLevel.Info) should not be theme.accent
  }

  it should "differ in hue between the three levels, in dark and light" in {
    def hueOf(color: RenderColor): Float =
      java.awt.Color.RGBtoHSB(color.red, color.green, color.blue, null).head
    def apart(a: RenderColor, b: RenderColor): Float =
      val difference = math.abs(hueOf(a) - hueOf(b))
      math.min(difference, 1.0f - difference)
    for (name, theme) <- themes do
      val hues = NoticeLevel.values.toList.map(NoticeTinting.hue(theme, _))
      for (first, index) <- hues.zipWithIndex; second <- hues.drop(index + 1) do
        withClue(s"$name: ")(apart(first, second) should be > 0.08f)
  }
