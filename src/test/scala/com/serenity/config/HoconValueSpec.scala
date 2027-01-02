package com.serenity.config

import com.serenity.testkit.ConfigGenerators
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class HoconValueSpec extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks:

  "A setting's text" should "be what the loader reads from its config value" in
    forAll(ConfigGenerators.genAppConfig) { config =>
      ConfigRegistry.fields.foreach { field =>
        val value = field.setting(config)._2
        withClue(s"${field.key}: ")(value.text shouldBe FieldCodec.flatten(value.config))
      }
    }

  it should "be what the loader reads from any number, text or list" in
    forAll { (double: Double, float: Float, long: Long, text: String, items: List[String]) =>
      List(
        HoconValue.number(double),
        HoconValue.number(float),
        HoconValue.number(long),
        HoconValue.string(text),
        HoconValue.list(items)
      ).foreach(value => value.text shouldBe FieldCodec.flatten(value.config))
    }

  it should "read a decimal with nothing after the point as a whole number" in {
    List(59.0, -0.0, 4e9, 1e300, 0.5)
      .map(HoconValue.number(_).text) shouldBe List("59", "0", "4000000000", "1.0E300", "0.5")
  }

  "Two values" should "be equal when the file would hold the same for both" in {
    HoconValue.string("off") shouldBe HoconValue.string("off")
    HoconValue.number(2) should not be HoconValue.number(3)
    HoconValue.number(2) shouldBe HoconValue.string("2")
  }
