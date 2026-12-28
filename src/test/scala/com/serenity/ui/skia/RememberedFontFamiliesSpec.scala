package com.serenity.ui.skia

import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.ui.fonts.FontFamilyCatalog
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

final class RememberedFontFamiliesSpec extends AnyFlatSpec with Matchers:

  private given Logger[IO] = NoOpLogger[IO]

  final private class CountedFonts extends InstalledFonts:
    private val faces    = AtomicInteger(0)
    private val listings = AtomicInteger(0)
    def opened: Int      = faces.get
    def listed: Int      = listings.get

    def names: List[String] =
      listings.incrementAndGet()
      SkiaInstalledFonts.names

    def classify(index: Int): Option[FontFamilyRecord.Offered] =
      faces.incrementAndGet()
      SkiaInstalledFonts.classify(index)

  private def withStore[A](check: Path => A): A =
    val folder = Files.createTempDirectory("font-families")
    try check(folder.resolve("home").resolve("font-families.json"))
    finally
      Files.walk(folder).sorted(java.util.Comparator.reverseOrder()).forEach(path => Files.delete(path))

  private def remember(path: Path): CountedFonts =
    val fonts = CountedFonts()
    RememberedFontFamilies(FontFamilyStore(path), fonts).remember.unsafeRunSync()
    fonts

  private def shouldListAsClassified(catalogue: FontFamilyCatalog) =
    catalogue.monospace shouldBe SkiaFontCatalogue.catalogue.monospace
    catalogue.text shouldBe SkiaFontCatalogue.catalogue.text
    catalogue.ui shouldBe SkiaFontCatalogue.catalogue.ui

  "Remembered font families" should "list nothing until a list is asked for" in withStore { path =>
    val fonts     = CountedFonts()
    val catalogue = RememberedFontFamilies(FontFamilyStore(path), fonts).catalogue
    fonts.listed shouldBe 0
    shouldListAsClassified(catalogue)
    fonts.listed shouldBe 1
  }

  it should "open no face in the session after the one that classified them" in withStore { path =>
    remember(path).opened should be > 0

    val fonts     = CountedFonts()
    val catalogue = RememberedFontFamilies(FontFamilyStore(path), fonts).catalogue
    shouldListAsClassified(catalogue)
    fonts.opened shouldBe 0
  }

  it should "write only when what it knows has changed" in withStore { path =>
    remember(path)
    val written = Files.getLastModifiedTime(path)
    Files.setLastModifiedTime(path, java.nio.file.attribute.FileTime.fromMillis(written.toMillis - 60_000))
    val before = Files.getLastModifiedTime(path)
    remember(path)
    Files.getLastModifiedTime(path) shouldBe before
  }

  List(
    "is not JSON"                       -> "{ not json",
    "is empty"                          -> "",
    "comes from another rule's version" -> """{"version":0,"families":{}}"""
  ).foreach { (case_, content) =>
    it should s"classify every family again, and replace the file, when it $case_" in withStore { path =>
      Files.createDirectories(path.getParent)
      Files.writeString(path, content)
      val fonts      = CountedFonts()
      val remembered = RememberedFontFamilies(FontFamilyStore(path), fonts)
      shouldListAsClassified(remembered.catalogue)
      fonts.opened shouldBe SkiaInstalledFonts.names.size
      remembered.remember.unsafeRunSync()
      remember(path).opened shouldBe 0
    }
  }

  it should "still list the families when the file cannot be written" in withStore { path =>
    Files.writeString(path.getParent, "a file where the folder should be")
    val remembered = RememberedFontFamilies(FontFamilyStore(path), CountedFonts())
    remembered.remember.unsafeRunSync()
    shouldListAsClassified(remembered.catalogue)
  }
