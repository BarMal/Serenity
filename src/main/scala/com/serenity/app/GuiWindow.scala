package com.serenity.app

import com.serenity.ui.host.WindowHost

/** A window the GUI can run in: its host, and the painter that puts the application's frames in it. */
final case class GuiWindow(host: WindowHost, painter: FramePainter)
