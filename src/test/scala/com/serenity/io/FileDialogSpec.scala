package com.serenity.io

import cats.effect.IO
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FileDialogSpec extends AnyFlatSpec with Matchers:

  "The file dialog log line" should "name the dialog the window chose, in its own words" in {
    val dialog = FileDialog("SDL's dialog", _ => IO.pure(None), (_, _) => IO.pure(None), _ => IO.pure(None))
    FileDialog.logLine(Some(dialog)) shouldBe "[FILE_DIALOG] SDL's dialog"
  }

  it should "name the in-app forms when the window has none" in {
    FileDialog.logLine(None) shouldBe "[FILE_DIALOG] in-app forms"
  }
