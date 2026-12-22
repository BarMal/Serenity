package com.serenity.io

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class WindowsShellSpec extends AnyFlatSpec with Matchers:

  "ShellExecuteW's result" should "mean success only above 32, as Win32 documents it" in {
    WindowsShell.outcome(33L) shouldBe Right(())
    WindowsShell.outcome(42L) shouldBe Right(())
    WindowsShell.outcome(32L) shouldBe Left("ShellExecuteW returned 32")
    WindowsShell.outcome(2L) shouldBe Left("ShellExecuteW returned 2")
  }

  "WindowsShell.open" should "reach ShellExecuteW, which reports a missing file as error 2" in {
    assume(System.getProperty("os.name", "").toLowerCase.contains("windows"), "ShellExecuteW exists on Windows only")
    WindowsShell
      .open("C:\\serenity-spec\\definitely-missing.serenity-spec")
      .attempt
      .unsafeRunSync()
      .left
      .map(_.getMessage) shouldBe
      Left("ShellExecuteW returned 2")
  }
