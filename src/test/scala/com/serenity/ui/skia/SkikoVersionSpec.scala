package com.serenity.ui.skia

import java.nio.file.{Files, Paths}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Skiko and Skia builds on the class path are the ones `ci/skiko/pins.env` pins, as Skiko itself reports them. */
class SkikoVersionSpec extends AnyFlatSpec with Matchers:

  private def pinned(key: String): Option[String] =
    s"(?m)^$key=(\\S+)".r.findFirstMatchIn(Files.readString(Paths.get("ci", "skiko", "pins.env"))).map(_.group(1))

  "The Skiko version" should "be the pinned Skiko release" in {
    SkikoVersion.current shouldBe pinned("SKIKO_VERSION")
  }

  "The Skia version" should "be the pinned Skia build" in {
    SkikoVersion.skia shouldBe pinned("SKIA_TAG")
  }
