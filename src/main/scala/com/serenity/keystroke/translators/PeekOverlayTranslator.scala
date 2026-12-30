package com.serenity.keystroke.translators

import com.serenity.config.AppConfig
import com.serenity.keystroke.events.PeekInputEvent
import com.serenity.keystroke.events.PeekInputEvent.*
import com.serenity.keystroke.{InputKey, KeyStrokeInfo}

/** `lettersChoose` keeps a typed letter for a surface that chooses by it, where a peek only needs to know a key came.
  */
class PeekOverlayTranslator(appConfig: AppConfig = AppConfig.default, lettersChoose: Boolean = false)
    extends Translator[PeekInputEvent]:

  override lazy val converters =
    List(
      LocalKeymapConverters.converter(appConfig.inputConfig.focusedKeymapConfig.peek.bindings),
      peekCharacterConverter
    )

  private val peekCharacterConverter: PartialFunction[KeyStrokeInfo, PeekInputEvent] = {
    case KeyStrokeInfo(InputKey.Character, Some(char), modifiers)
        if TextCharacterConverters.isPlainOrShiftOnly(modifiers) =>
      if lettersChoose then Letter(char) else OtherInput
  }
