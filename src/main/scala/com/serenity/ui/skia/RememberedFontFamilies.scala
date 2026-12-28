package com.serenity.ui.skia

import cats.effect.IO
import com.serenity.ui.fonts.FontFamilyCatalog
import org.typelevel.log4cats.Logger

/** The families the GUI offers, classified once and remembered in `store` from then on. */
final class RememberedFontFamilies private[skia] (store: FontFamilyStore, fonts: InstalledFonts):

  private lazy val known: FontFamilyRecord = store.readBlocking()

  private lazy val current: FontFamilyRecord = fonts.recorded(known)

  val catalogue: FontFamilyCatalog = SkiaFontCatalogue.offering(current.offered)

  /** Reads the list, so that whoever asks for it next finds it ready, and stores what is new in it. */
  def remember(using logger: Logger[IO]): IO[Unit] =
    IO.blocking(Option.when(current != known)(current))
      .flatMap(_.fold(IO.unit)(store.write))
      .handleErrorWith(error => logger.warn(error)("[FONTS] The installed font list could not be remembered"))

  /** Never joined: it ends by itself, and a list asked for meanwhile waits for the same read. */
  def rememberInBackground(using Logger[IO]): IO[Unit] = remember.start.void

object RememberedFontFamilies:

  def in(store: FontFamilyStore): RememberedFontFamilies = RememberedFontFamilies(store, SkiaInstalledFonts)
