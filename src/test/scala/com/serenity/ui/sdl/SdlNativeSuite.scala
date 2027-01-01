package com.serenity.ui.sdl

import org.scalatest.Sequential

/** Every spec that loads the real libSDL3, run one after another: SDL keeps its video state in the process, so two
  * specs initialising, choosing a driver and quitting at once would break each other. Each spec is hidden from
  * discovery and runs only through here.
  */
class SdlNativeSuite
    extends Sequential(
      new SdlBindingSpec,
      new SdlGlBindingSpec,
      new SdlGlWindowSpec,
      new SdlGlThreadsNativeSpec,
      new SdlWindowControlNativeSpec,
      new SdlWindowChromeNativeSpec,
      new SdlWindowMoveNativeSpec,
      new SdlFileDialogsNativeSpec,
      new SdlClipboardNativeSpec,
      new SdlKeyboardLayoutsNativeSpec,
      new SdlTrialHostNativeSpec,
      new SdlBenchmarkWindowsNativeSpec,
      new SdlScreenInfoNativeSpec,
      new com.serenity.ui.skia.SkiaGlContextNativeSpec,
      new com.serenity.ui.skia.SkiaGlTargetsNativeSpec,
      new com.serenity.ui.skia.SkiaGlFramesNativeSpec,
      new com.serenity.ui.skia.SkiaGlPresenterNativeSpec,
      new com.serenity.ui.skia.SkiaGlPartialPresentNativeSpec,
      new com.serenity.ui.skia.SkiaGlMovingPanelNativeSpec,
      new com.serenity.ui.skia.SkiaGlParityNativeSpec,
      new com.serenity.app.SdlFramePainterNativeSpec,
      new com.serenity.app.SdlGuiWindowNativeSpec,
      new com.serenity.app.GuiWindowSelectionNativeSpec,
      new com.serenity.app.SdlLaunchWithoutAwtNativeSpec,
      new com.serenity.perf.SdlPresentedFramesNativeSpec,
      new com.serenity.perf.SdlPresentWindowNativeSpec,
      new com.serenity.perf.SdlKeyToSwapNativeSpec,
      new com.serenity.perf.GlFrameCountNativeSpec,
      new com.serenity.perf.GlPartialPresentNativeSpec,
      new com.serenity.perf.SkiaGlMoveNativeSpec
    )
