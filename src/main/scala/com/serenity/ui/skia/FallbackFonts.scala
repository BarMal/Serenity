package com.serenity.ui.skia

import java.lang.invoke.{MethodHandles, MethodType}
import java.util.concurrent.ConcurrentHashMap

import scala.util.Try

import org.jetbrains.skia.{Font, FontMgr, Typeface}

/** Which installed font stands in for a character a base font lacks, as Skiko's `TextLine` would pick it: the system
  * font manager's `matchFamilyStyleCharacter` with the base font's style and no family, so the manager's own default
  * family decides (asking for the base font's family picks a different font, e.g. FreeSerif for DejaVu Serif).
  *
  * A question takes 0.3 to 0.5 ms, so for the blocks with thousands of characters, and kana, the font of the commonest
  * one answers for all it has. That is the font the manager prefers for the block, whichever character is met first. It
  * is not the one it prefers for the script's characters elsewhere: Windows has another for halfwidth Korean.
  *
  * Each answer is remembered for the life of this owner, so a font installed after a character was first met is not
  * seen until the owner is made again; `TextLine` would see it at once.
  */
final class FallbackFonts private (
    matcher: Option[FallbackFonts.Matcher],
    byScript: Boolean = true,
    val bundledEmojiFirst: Boolean = false
):
  import FallbackFonts.*

  private val chosen   = new ConcurrentHashMap[(Int, Int), Option[Typeface]]()
  private val ofScript = new ConcurrentHashMap[(Int, Int), Option[Typeface]]()

  /** These fonts, with emoji in the bundled face wherever that has them, which `TextLine` would not choose. */
  def withBundledEmoji: FallbackFonts = new FallbackFonts(matcher, byScript, bundledEmojiFirst = true)

  /** `None` when the character cannot be matched, either because there is no match call here or no font has it. */
  def typefaceFor(base: Typeface, character: Int): Option[Typeface] =
    matcher.flatMap { find =>
      val key = (base.getUniqueId, character)
      Option(chosen.get(key)).getOrElse {
        if chosen.size >= MaxRemembered then chosen.clear()
        val answer = scriptFont(find, base, character).orElse(find(base, character))
        val _      = chosen.put(key, answer)
        answer
      }
    }

  private def scriptFont(find: Matcher, base: Typeface, character: Int): Option[Typeface] =
    Option.when(byScript)(commonestBeside(character)).flatten.flatMap { common =>
      val key = (base.getUniqueId, common)
      Option(ofScript.get(key))
        .getOrElse {
          val answer = find(base, common)
          val _      = ofScript.put(key, answer)
          answer
        }
        .filter(_.getUTF32Glyph(character) != 0)
    }

  /** The font that draws `character` in place of `base`: the matched typeface with the base's size and rendering. */
  def fontFor(base: Font, character: Int): Option[Font] =
    typefaceFor(base.getTypeface, character).map(derived(base, _))

object FallbackFonts:

  type Matcher = (Typeface, Int) => Option[Typeface]

  private val MaxRemembered = 4096

  /** `typeface` at `base`'s size and rendering. */
  private[skia] def derived(base: Font, typeface: Typeface): Font =
    val font = new Font(typeface, base.getSize)
    font.setSubpixel(base.isSubpixel)
    font.setLinearMetrics(base.isLinearMetrics)
    font.setHinting(base.getHinting)
    font.setEdging(base.getEdging)
    font.setEmboldened(base.isEmboldened)
    font.setScaleX(base.getScaleX)
    font.setSkewX(base.getSkewX)
    font

  /** A character every font of the block has. */
  private val commonest: Map[Character.UnicodeBlock, Int] = Map(
    Character.UnicodeBlock.CJK_UNIFIED_IDEOGRAPHS -> 0x4e00,
    Character.UnicodeBlock.HANGUL_SYLLABLES       -> 0xac00,
    Character.UnicodeBlock.HIRAGANA               -> 0x3042,
    Character.UnicodeBlock.KATAKANA               -> 0x30a2
  )

  private def commonestBeside(character: Int): Option[Int] =
    Option(Character.UnicodeBlock.of(character)).flatMap(commonest.get)

  /** With no match call, every character with a missing glyph is left to `TextLine`. */
  def unavailable: FallbackFonts = new FallbackFonts(None)

  def matching(find: Matcher): FallbackFonts = new FallbackFonts(Some(find))

  /** The system's font manager asked about every character by itself, for a check to compare with. */
  private[skia] def askingForEach: FallbackFonts = new FallbackFonts(SystemMatcher, byScript = false)

  /** The system's font manager, with a memory of its own: each owner of a shaping cache makes one. Its style parameter
    * is an inline class, so the JVM names carry a hash that Scala cannot write; they are looked up by name, and if a
    * Skiko release changes them there is no match call and `TextLine` keeps shaping these characters, which draws the
    * same pixels.
    */
  def system: FallbackFonts = new FallbackFonts(SystemMatcher)

  /** As [[system]] but asking for the base font's own family, which is how AWT's logical fonts reach their fallbacks
    * (FreeSerif, not DejaVu Sans, for Hebrew in DejaVu Serif): for text `TextLine` is not asked to draw, right to left
    * text shaped in bidi runs.
    */
  def systemByFamily: FallbackFonts = new FallbackFonts(SystemMatcherByFamily)

  /** The request names no family. */
  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  private val noFamily: String = null

  private val SystemMatcher: Option[Matcher] = systemMatcher(askForFamily = false)

  private val SystemMatcherByFamily: Option[Matcher] = systemMatcher(askForFamily = true)

  private def systemMatcher(askForFamily: Boolean): Option[Matcher] =
    Try {
      val lookup  = MethodHandles.publicLookup()
      val styleOf = lookup.findVirtual(classOf[Typeface], "getFontStyle-Owqf3f4", MethodType.methodType(classOf[Int]))
      val matchCharacter = lookup.findVirtual(
        classOf[FontMgr],
        "matchFamilyStyleCharacter-QWSbI2s",
        MethodType.methodType(classOf[Typeface], classOf[String], classOf[Int], classOf[Array[String]], classOf[Int])
      )
      val manager = FontMgr.Companion.getDefault()
      val find: Matcher = (base, character) =>
        styleOf.invoke(base) match
          case style: java.lang.Integer =>
            val family        = if askForFamily then base.getFamilyName else noFamily
            val found: Object = matchCharacter.invoke(manager, family, style.intValue, Array.empty[String], character)
            Option(found).collect { case typeface: Typeface => typeface }
          case _ => None
      find
    }.toOption
