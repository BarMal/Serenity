package com.serenity.ui.skia

import java.util.concurrent.atomic.AtomicReference

import com.serenity.ui.skia.FontFamilyRecord.Offered
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class FontFamilyRecordSpec extends AnyFlatSpec with Matchers:

  private val answers = Map(
    "Zed Mono"     -> Some(Offered("Zed Mono", fixedPitch = true)),
    "Alpha Serif"  -> Some(Offered("Alpha Serif", fixedPitch = false)),
    "Alpha Alias"  -> Some(Offered("alpha serif", fixedPitch = false)),
    "Emoji"        -> None,
    "New Arrival"  -> Some(Offered("New Arrival", fixedPitch = false)),
    "No Real Name" -> Some(Offered(" ", fixedPitch = false))
  )

  final private class Classifier:
    private val asked        = AtomicReference(List.empty[String])
    def opened: List[String] = asked.get.reverse

    def apply(name: String): Option[Offered] =
      asked.updateAndGet(name :: _)
      answers(name)

  private def classified(names: String*): FontFamilyRecord =
    FontFamilyRecord.empty.updated(names.toList)((new Classifier).apply)

  "A font family record" should "ask about every family when it knows none" in {
    val classifier = new Classifier
    FontFamilyRecord.empty.updated(List("Zed Mono", "Emoji"))(classifier.apply)
    classifier.opened shouldBe List("Zed Mono", "Emoji")
  }

  it should "ask about none it already knows, the ones it does not offer included" in {
    val known      = classified("Zed Mono", "Alpha Serif", "Emoji")
    val classifier = new Classifier
    known.updated(List("Zed Mono", "Alpha Serif", "Emoji"))(classifier.apply) shouldBe known
    classifier.opened shouldBe Nil
  }

  it should "ask only about a newly installed family, and forget one that is gone" in {
    val classifier = new Classifier
    val updated    = classified("Zed Mono", "Alpha Serif").updated(List("Alpha Serif", "New Arrival"))(classifier.apply)
    classifier.opened shouldBe List("New Arrival")
    updated shouldBe classified("Alpha Serif", "New Arrival")
  }

  it should "offer each family once, by name, under the name its face reports" in {
    classified("Zed Mono", "Alpha Serif", "Alpha Alias", "Emoji", "No Real Name").offered shouldBe
      List(Offered("Alpha Serif", fixedPitch = false), Offered("Zed Mono", fixedPitch = true))
  }
