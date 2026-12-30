package com.serenity.ui.layout

import java.text.NumberFormat
import java.util.Locale

/** How a word count reads wherever the outline and its pickers show one (#3225): thousands grouped, the same in every
  * locale so a count never changes shape with the machine.
  */
object WordCountLabel:

  def formatted(words: Int): String = NumberFormat.getIntegerInstance(Locale.ROOT).format(words.toLong)

  def described(words: Int): String = s"${formatted(words)} ${if words == 1 then "word" else "words"}"
