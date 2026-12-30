package com.serenity.config

import java.nio.file.{Files, Path}

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import com.serenity.rope.Balance
import com.serenity.session.SessionState
import com.serenity.session.given
import com.serenity.state.models.AppState
import io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The app wrote the old zero text margin into every whole config file and session, so one written before the minimal
  * layout had a margin is read as having made no choice.
  */
class TextMarginMigrationSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val before  = ConfigVersion(5)
  private val layouts = (Gutter.Cells(2), Gutter.Cells(2))

  private def fileWith(version: ConfigVersion, lines: String*): Path =
    val file = TestTemp.file("serenity-text-margin-migration", ".conf")
    Files.writeString(file, (s"config.version = ${version.value}" +: lines).mkString("", "\n", "\n"))
    file

  private def load(file: Path): ConfigLoadResult =
    ConfigManagerTestSupport.loadConfigResult(Some(file.toString), ConfigManagerTestSupport.linuxPlan)

  private def sides(config: AppConfig): (Gutter, Gutter) =
    (config.surfaceConfig.textAreaInsets.left, config.surfaceConfig.textAreaInsets.right)

  private def written(left: String, right: String): List[String] =
    List(s"editor.text_area.left = $left", s"editor.text_area.right = $right") ++ aboveAndBelow

  private val aboveAndBelow = List("editor.text_area.top = 0.0", "editor.text_area.bottom = 0.0")
  private val zeroMargins   = written("0.0", "0.0")

  "A config file written before the minimal layout had a margin" should "take the margin, and say how to undo it" in {
    val result = load(fileWith(before, zeroMargins*))
    val note   = result.report.migrationNotes.map(_.message).mkString

    sides(result.config) shouldBe layouts
    note should include("editor.text_area.left and editor.text_area.right to 0")
  }

  it should "take it under an older spelling of the key too" in {
    val older = List("text_area.left.percent = 0.0", "text_area.right.percent = 0.0") ++ aboveAndBelow

    sides(load(fileWith(before, older*)).config) shouldBe layouts
    sides(load(fileWith(ConfigVersion.Current, older*)).config) shouldBe (Gutter.Zero, Gutter.Zero)
  }

  it should "keep a margin someone set, and move only the side left at zero" in {
    val result = load(fileWith(before, written("0.0", "10.0")*))

    sides(result.config) shouldBe (Gutter.Cells(2), Gutter.Percent(0.1))
    result.report.migrationNotes.map(_.message).mkString should not include "editor.text_area.right"
  }

  it should "keep a zero in a file written by hand, which names only the sides it means to set" in {
    val result = load(fileWith(before, "editor.text_area.left = 0", "editor.text_area.right = 0"))

    sides(result.config) shouldBe (Gutter.Zero, Gutter.Zero)
    result.report.migrationNotes shouldBe Nil
  }

  it should "stay as it is on the conventional layout, and say nothing" in {
    val result = load(fileWith(before, "ui.layout = conventional" :: zeroMargins*))

    sides(result.config) shouldBe (Gutter.Zero, Gutter.Zero)
    result.report.migrationNotes shouldBe Nil
  }

  it should "be upgraded on disk without the zero margins" in {
    val file = fileWith(before, zeroMargins*)

    ConfigManager.upgradeOnDiskIO(file, load(file)).unsafeRunSync().isRight shouldBe true

    sides(load(file).config) shouldBe layouts
    load(file).report.migratedFrom shouldBe None
  }

  "A config file written since" should "keep a zero margin as the choice it is" in {
    val result = load(fileWith(ConfigVersion.Current, zeroMargins*))

    sides(result.config) shouldBe (Gutter.Zero, Gutter.Zero)
    result.report.migrationNotes shouldBe Nil
  }

  private def restored(config: AppConfig, schemaVersion: Int): Either[io.circe.Error, (Gutter, Gutter)] =
    val current = SessionState.fromAppState(AppState.initial(config)).asJson
    current
      .deepMerge(io.circe.Json.obj("schemaVersion" -> schemaVersion.asJson))
      .as[SessionState]
      .map(s => sides(s.config))

  "A session saved with zero margins" should "take the layout's when it was saved before there were any" in {
    val edgeToEdge = AppConfig.default.withTextAreaInsets(TextAreaInsets())

    restored(edgeToEdge, schemaVersion = 7) shouldBe Right(layouts)
    restored(edgeToEdge, schemaVersion = 8) shouldBe Right((Gutter.Zero, Gutter.Zero))
    restored(AppConfig.conventional, schemaVersion = 7) shouldBe Right((Gutter.Zero, Gutter.Zero))
  }
