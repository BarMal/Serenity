package com.serenity.config

/** The cursor readout (#3225): whether it shows, and how long the caret rests, in milliseconds, before it does. */
final case class ReadoutConfig(enabled: Boolean = false, restMillis: Long = 600L)
