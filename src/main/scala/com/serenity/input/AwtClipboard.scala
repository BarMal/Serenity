package com.serenity.input

import java.awt.Toolkit
import java.awt.datatransfer.{DataFlavor, StringSelection}

import cats.effect.Sync

/** The OS clipboard through AWT's toolkit. Kept apart from [[SystemClipboard]] so that only a launch that picks it
  * links `java.awt`: on the SDL host no AWT class may load.
  */
object AwtClipboard:

  def apply[F[_] : Sync]: SystemClipboard[F] =
    SystemClipboard.guarded(
      read = Sync[F].blocking {
        val clipboard = Toolkit.getDefaultToolkit.getSystemClipboard
        if clipboard.isDataFlavorAvailable(DataFlavor.stringFlavor) then
          Option(clipboard.getData(DataFlavor.stringFlavor)).map(_.toString)
        else None
      },
      write = text =>
        Sync[F].blocking {
          val clipboard = Toolkit.getDefaultToolkit.getSystemClipboard
          // No owner-notification behavior is needed here, so this is a no-op ClipboardOwner rather than
          // the null the AWT API also accepts.
          clipboard.setContents(StringSelection(text), (_, _) => ())
        }
    )
