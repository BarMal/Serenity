package com.serenity.input

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The opt-in IME evidence log (issue #2008): what it reads from a flag. */
class ImeDiagnosticsSpec extends AnyFlatSpec with Matchers:

  "ImeDiagnostics.enabled" should "be off when the variable is absent" in {
    ImeDiagnostics.enabled(Map.empty) shouldBe false
  }

  it should "be on for 1 and true and off for anything else" in {
    ImeDiagnostics.enabled(Map(ImeDiagnostics.EnvVar -> "1")) shouldBe true
    ImeDiagnostics.enabled(Map(ImeDiagnostics.EnvVar -> "true")) shouldBe true
    ImeDiagnostics.enabled(Map(ImeDiagnostics.EnvVar -> "0")) shouldBe false
    ImeDiagnostics.enabled(Map(ImeDiagnostics.EnvVar -> "")) shouldBe false
  }
