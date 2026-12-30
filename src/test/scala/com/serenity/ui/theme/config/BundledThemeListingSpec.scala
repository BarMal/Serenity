package com.serenity.ui.theme.config

import java.io.FileOutputStream
import java.nio.file.{Files, Path, Paths}
import java.util.jar.{JarEntry, JarOutputStream}

import scala.util.Using

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The theme chooser's list of bundled themes, which the packaged app reads from inside its jar. */
class BundledThemeListingSpec extends AnyFlatSpec with Matchers:

  "The bundled themes" should "be listed the same from a jar, as in the packaged app, as from a folder" in {
    val folder = Paths.get(getClass.getClassLoader.getResource("themes").toURI)

    ThemeConfigLoader.themeNamesIn(folder.getParent, "themes") should contain allOf ("dark", "light", "high-contrast")
    ThemeConfigLoader.themeNamesIn(jarOf(folder), "themes") shouldBe
      ThemeConfigLoader.themeNamesIn(folder.getParent, "themes")
  }

  it should "be found where the application was loaded from" in {
    ThemeConfigLoader().listBundledThemes.unsafeRunSync() should contain allOf ("dark", "light", "high-contrast")
  }

  private def jarOf(folder: Path): Path =
    val jar = TestTemp.file("serenity-themes", ".jar")
    Using.resources(new JarOutputStream(new FileOutputStream(jar.toFile)), Files.list(folder)) { (out, files) =>
      out.putNextEntry(new JarEntry("themes/"))
      files.forEach { file =>
        out.putNextEntry(new JarEntry(s"themes/${file.getFileName}"))
        out.write(Files.readAllBytes(file))
      }
    }
    jar
