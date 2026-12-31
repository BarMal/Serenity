package com.serenity.config

import com.serenity.testkit.ConfigGenerators
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** A kind is a claim about what a setting accepts, so every claim is checked against the setting's own parser and
  * setter rather than against a list written out here.
  */
class SettingKindSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  /** One half of a window size cannot be set before there is a size, so these start from a config that has one. */
  private val base: AppConfig = AppConfig.default.withPreferredWindowSize(PreferredWindowSize.Default)

  private def everyKind[K](pick: PartialFunction[SettingKind, K]): List[(ConfigField[?], K)] =
    ConfigRegistry.fields.flatMap(field => pick.lift(field.codec.kind.present).map(field -> _))

  private val numbers: List[(ConfigField[?], SettingKind.Number)] = everyKind {
    case number: SettingKind.Number =>
      number
  }

  /** What the setting holds after being given `text`, as the config file would write it. */
  private def held(field: ConfigField[?], text: String, start: AppConfig = base): Option[String] =
    field.read(start, text).map(config => field.setting(config)._2.rendered)

  private def heldNumber(field: ConfigField[?], value: BigDecimal): Option[BigDecimal] =
    held(field, value.bigDecimal.toPlainString).map(BigDecimal(_))

  "A setting's kind" should "list only values the setting accepts, spelled as the config file writes them" in {
    val choices = everyKind { case SettingKind.Choice(values) => values }

    choices.map(_._1.key) should contain allOf ("ui.density", "ui.layout", "editor.cursor.mode", "openings.letter")
    choices.foreach { (field, values) =>
      withClue(s"${field.key}: ") {
        values should not be empty
        values.distinct shouldBe values
        values.map(held(field, _)) shouldBe values.map(value => Some(HoconValue.string(value).rendered))
      }
    }
  }

  it should "list every value a choice can hold" in
    forAll(ConfigGenerators.genAppConfig) { config =>
      everyKind { case SettingKind.Choice(values) => values }.foreach { (field, values) =>
        withClue(s"${field.key}: ") {
          val marker = field.codec.kind.absentMarker.toList
          (values ++ marker).map(HoconValue.string(_).rendered) should contain(field.setting(config)._2.rendered)
        }
      }
    }

  it should "offer only on and off for a toggle" in {
    val toggles = everyKind { case SettingKind.Toggle => () }

    toggles.map(_._1.key) should contain allOf ("editor.word_wrap", "headings.damping", "headings.h1.bold")
    toggles.foreach { (field, _) =>
      withClue(s"${field.key}: ") {
        List("true", "false").flatMap(held(field, _)) shouldBe List("true", "false")
      }
    }
  }

  it should "accept both ends of a number's range" in {
    numbers.map(_._1.key) should contain allOf ("ui.corner_radius", "editor.tab_size", "typography.scale.factor")
    numbers.foreach { (field, number) =>
      (number.min.toList ++ number.max).foreach { bound =>
        withClue(s"${field.key} at $bound: ") {
          heldNumber(field, bound) shouldBe Some(bound)
        }
      }
    }
  }

  it should "say so whenever a number is refused or pulled back" in
    numbers.foreach { (field, number) =>
      val below = number.min.fold(BigDecimal(-1000000))(_ - 1)
      val above = number.max.fold(BigDecimal(1000000))(_ + 1)
      withClue(s"${field.key} at $below: ") {
        heldNumber(field, below) shouldBe (if number.min.isEmpty then Some(below)
                                           else heldNumber(field, below).filter(number.min.contains))
      }
      withClue(s"${field.key} at $above: ") {
        heldNumber(field, above) shouldBe (if number.max.isEmpty then Some(above)
                                           else heldNumber(field, above).filter(number.max.contains))
      }
    }

  it should "say whether a number has to be whole" in
    numbers.foreach { (field, number) =>
      val between = number.min.orElse(number.max.map(_ - 1)).getOrElse(BigDecimal(1)) + BigDecimal("0.5")
      withClue(s"${field.key} at $between: ") {
        heldNumber(field, between).contains(between) shouldBe !number.whole
      }
    }

  it should "name the word that leaves an optional setting unset" in {
    val optional = ConfigRegistry.fields.flatMap(field => field.codec.kind.absentMarker.map(field -> _))

    optional.map((field, marker) => field.key -> marker) should contain allOf (
      "ui.element_gap"             -> "auto",
      "editor.cursor.active_color" -> ""
    )
    optional.foreach { (field, marker) =>
      withClue(s"${field.key}: ") {
        held(field, marker, AppConfig.default) shouldBe Some(HoconValue.string(marker).rendered)
      }
    }
  }

  it should "accept each name it offers in place of a colour" in {
    val colours = everyKind { case SettingKind.Colour(names) => names }

    colours.map(_._1.key) should contain allOf ("status.foreground_color", "document.drop_cap_colour")
    colours.foreach { (field, names) =>
      withClue(s"${field.key}: ") {
        held(field, "#102030") should not be empty
        names.map(held(field, _)) shouldBe names.map(name => Some(HoconValue.string(name).rendered))
      }
    }
  }

  it should "offer every item a list can hold" in {
    val lists = everyKind { case SettingKind.Several(items) => items }

    lists.map(_._1.key) shouldBe List("status.segments")
    lists.foreach { (field, items) =>
      withClue(s"${field.key}: ") {
        items.map(held(field, _)) shouldBe items.map(item => Some(HoconValue.string(item).rendered))
      }
    }
  }

  it should "describe the spelling of every text value that is not free text" in {
    val described = everyKind { case SettingKind.Text(Some(accepts)) => accepts }

    described.map(_._1.key) should contain allOf ("editor.wrap_column", "editor.text_area.left", "ui.summon.lock")
    val undescribed = everyKind { case SettingKind.Text(None) => () }
    // Every one of these keeps whatever it is given.
    undescribed.foreach { (field, _) =>
      withClue(s"${field.key}: ") {
        held(field, "Some Text") shouldBe Some(HoconValue.string("Some Text").rendered)
      }
    }
  }
