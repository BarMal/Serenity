package com.serenity.ui.fonts

import java.awt.{Font, GraphicsEnvironment}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.state.models.TypographyRole
import com.serenity.testkit.AwtFonts
import com.serenity.ui.fonts.FontLoader.FontConfig
import com.serenity.ui.renderer.FontSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** The role fonts the loader names, built from the configuration's own data, are the ones it names by building an AWT
  * font and reading it (#2660, the last AWT font dependency, PR 3): the same family, size, weight, slant, ligatures and
  * strikethrough over every kind of family a configuration can name. `faceName` is left out: nothing reads it but the
  * spec's own equality, and a face's name is a fact about a file that data built from a configuration does not have.
  *
  * One difference is intended (PR 5): AWT made a family it does not list `Dialog`, and a family now keeps its name for
  * Skia to find (a bundled one, or an installed one AWT does not list; one nothing supplies is drawn in `Dialog`'s
  * face), so the AWT spec stands for the data one with that family put back.
  */
class RoleFontSpecParitySpec extends AnyFlatSpec with Matchers:

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  // The loader registers its bundled faces with AWT on first use, which changes which families AWT lists.
  locally(FontLoader.emojiFontFamily)
  locally(FontLoader.toolbarIconFont(14f))

  private val installed =
    GraphicsEnvironment.getLocalGraphicsEnvironment.getAvailableFontFamilyNames.toList.filterNot(_.contains("Mono"))

  /** What AWT's font reads as, with the family a configuration names put back where AWT did not list it. */
  private def awtView(read: FontSpec, configured: String): String =
    val named = LogicalFontFamilies.system.resolve(configured)
    view(if read.family == "Dialog" then read.copy(family = named) else read)

  private def view(spec: FontSpec): String =
    s"${spec.family} ${spec.sizePt} bold=${spec.bold} italic=${spec.italic} ligatures=${spec.ligatures} " +
      s"strike=${spec.strikethrough}"

  private val configs: List[(String, FontConfig)] = List(
    "default"                      -> FontConfig(),
    "bundled code, no ligatures"   -> FontConfig(enableLigatures = false),
    "sizes 18.5 / 15 / 9"          -> FontConfig(fontSize = 18.5f, textFontSize = 15f, uiFontSize = 9f),
    "scaled 2x"                    -> FontConfig(textScaleMultiplier = 2.0),
    "logical code family"          -> FontConfig(codeFontFamily = Font.MONOSPACED),
    "bundled family named as text" -> FontConfig(textFontFamily = "Courier Prime", uiFontFamily = "Monaspace Neon"),
    "missing families" -> FontConfig(
      codeFontFamily = "NoSuchFont",
      textFontFamily = "NoSuchFont",
      uiFontFamily = "NoSuchFont"
    ),
    "installed families" -> FontConfig(
      codeFontFamily = installed.head,
      textFontFamily = installed.last,
      uiFontFamily = installed.head
    ),
    "ligatures on every role"  -> FontConfig(enableLigatures = true, textLigatures = true, uiLigatures = true),
    "ligatures off every role" -> FontConfig(enableLigatures = false, textLigatures = false, uiLigatures = false)
  )

  private def configuredFamily(config: FontConfig, role: TypographyRole): String =
    role match
      case TypographyRole.Code => config.codeFontFamily
      case TypographyRole.Ui   => config.uiFontFamily
      case _                   => config.textFontFamily

  "The role fonts built from a configuration's data" should "be the ones read from the AWT fonts, for every configuration" in {
    val wrong = for
      (name, config) <- configs
      (role, fromData, fromAwt, configured) <- List(
        (
          "code",
          FontLoader.previewCodeSpec(config),
          AwtFonts.spec(FontLoader.previewCodeFont(config)),
          config.codeFontFamily
        ),
        (
          "text",
          FontLoader.previewTextSpec(config),
          AwtFonts.spec(FontLoader.previewTextFont(config)),
          config.textFontFamily
        ),
        ("ui", FontLoader.previewUiSpec(config), AwtFonts.spec(FontLoader.previewUiFont(config)), config.uiFontFamily)
      )
      if view(fromData) != awtView(fromAwt, configured)
    yield s"$name / $role\n    AWT:  ${awtView(fromAwt, configured)}\n    data: ${view(fromData)}"
    withClue(s"${wrong.size} differ:\n${wrong.mkString("\n")}\n")(wrong shouldBe Nil)
  }

  it should "give each typography role the font its configuration names" in {
    val wrong = for
      (name, config) <- configs
      role           <- TypographyRole.values.toList
      fromData   = FontLoader.previewSpecForRole(config, role)
      fromAwt    = AwtFonts.spec(FontLoader.previewFontForRole(config, role))
      configured = configuredFamily(config, role)
      if view(fromData) != awtView(fromAwt, configured)
    yield s"$name / $role: AWT ${awtView(fromAwt, configured)}, data ${view(fromData)}"
    wrong shouldBe Nil
  }

  it should "be what the loader's effects hand the runtime" in
    configs.foreach { (name, config) =>
      withClue(s"$name: ") {
        view(FontLoader.loadCodeSpec(config).unsafeRunSync()) shouldBe awtView(
          AwtFonts.spec(FontLoader.loadCodeFont(config).unsafeRunSync()),
          config.codeFontFamily
        )
        view(FontLoader.loadTextSpec(config).unsafeRunSync()) shouldBe awtView(
          AwtFonts.spec(FontLoader.loadTextFont(config).unsafeRunSync()),
          config.textFontFamily
        )
        view(FontLoader.loadUiSpec(config).unsafeRunSync()) shouldBe awtView(
          AwtFonts.spec(FontLoader.loadUiFont(config).unsafeRunSync()),
          config.uiFontFamily
        )
      }
    }

  it should "keep the name of a bundled family a configuration names as a font, which AWT made Dialog" in {
    val config = FontConfig(textFontFamily = "Courier Prime", uiFontFamily = "Monaspace Neon")
    FontLoader.previewTextSpec(config).family shouldBe "Courier Prime"
    FontLoader.previewUiSpec(config).family shouldBe "Monaspace Neon"
    AwtFonts.spec(FontLoader.previewTextFont(config)).family shouldBe "Dialog"
  }

  "A logical font spec" should "be the one read from the logical AWT font, at every size" in {
    val wrong = for
      family <- List("Monospaced", "SansSerif", "Serif", "Dialog", "DialogInput")
      size   <- List(9f, 12f, 13.5f, 24f)
      fromData = FontLoader.logicalSpec(family, size)
      fromAwt  = AwtFonts.spec(FontLoader.logicalFont(family, size))
      if view(fromData) != view(fromAwt)
    yield s"$family $size: AWT ${view(fromAwt)}, data ${view(fromData)}"
    wrong shouldBe Nil
  }
