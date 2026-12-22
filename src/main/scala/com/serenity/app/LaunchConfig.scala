package com.serenity.app

import com.serenity.config.AppConfig
import com.serenity.ui.display.DisplayScale

/** The config a launch runs on: the loaded one with what the command line and the screen add to it. */
object LaunchConfig:

  private val TerminalScale = 1.0

  /** Eco and alpha share no field, so their order does not matter; both come before the text scale so that it sees them
    * like any loaded setting. Only a window asks for `screenScale`: asking starts the window system, and a terminal has
    * no use for either.
    */
  def resolved(
    loaded: AppConfig,
    options: LaunchOptions,
    display: GraphicsStartup.Display,
    screenScale: () => Double = () => DisplayScale.defaultDeviceScale.textScale
  ): AppConfig =
    withTextScale(
      AlphaMode.applyIfRequested(EcoMode.applyIfRequested(loaded, options), options),
      display.route(_ => screenScale(), TerminalScale)
    )

  def withTextScale(config: AppConfig, screenScale: Double): AppConfig =
    config.withFontConfig(config.editorConfig.fontConfig.resolveAutoTextScale(screenScale))
