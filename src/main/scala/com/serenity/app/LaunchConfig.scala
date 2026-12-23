package com.serenity.app

import com.serenity.config.AppConfig

/** The config a launch runs on: the loaded one with what the command line adds to it. */
object LaunchConfig:

  /** Eco and alpha share no field, so their order does not matter; both come before the text scale so that it sees them
    * like any loaded setting.
    */
  def resolved(loaded: AppConfig, options: LaunchOptions): AppConfig =
    val launched = AlphaMode.applyIfRequested(EcoMode.applyIfRequested(loaded, options), options)
    launched.withFontConfig(launched.editorConfig.fontConfig.resolvedTextScale)
