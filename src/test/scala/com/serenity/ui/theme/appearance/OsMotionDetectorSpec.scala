package com.serenity.ui.theme.appearance

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Each parser is fed what the real command prints; what Windows and macOS print was read off both. */
class OsMotionDetectorSpec extends AnyFlatSpec with Matchers:

  private def ok(stdout: String) = Some(ProcessOutput(0, stdout))
  private val failed             = Some(ProcessOutput(1, ""))

  private def windowsMask(mask: String) =
    ok(s"\r\nHKEY_CURRENT_USER\\Control Panel\\Desktop\r\n    UserPreferencesMask    REG_BINARY    $mask\r\n\r\n")

  "macOS" should "reduce motion when its setting is on, which is absent until it is used" in {
    OsMotionParsers.macOs(ok("1\n")) shouldBe Some(true)
    OsMotionParsers.macOs(ok("0\n")) shouldBe Some(false)
    OsMotionParsers.macOs(failed) shouldBe Some(false)
    OsMotionParsers.macOs(None) shouldBe None
  }

  "Windows" should "reduce motion when its animation effects are off" in {
    OsMotionParsers.windows(windowsMask("9012038010000000")) shouldBe Some(true)
    OsMotionParsers.windows(windowsMask("9012038012000000")) shouldBe Some(false)
    OsMotionParsers.windows(windowsMask("9012")) shouldBe None
    OsMotionParsers.windows(failed) shouldBe None
    OsMotionParsers.windows(None) shouldBe None
  }

  "The desktop portal" should "reduce motion for 1 alone, as it says to take any other value for no preference" in {
    OsMotionParsers.portal(ok("(<uint32 1>,)\n")) shouldBe Some(true)
    OsMotionParsers.portal(ok("(<uint32 0>,)\n")) shouldBe Some(false)
    OsMotionParsers.portal(ok("(<uint32 12>,)\n")) shouldBe Some(false)
    OsMotionParsers.portal(failed) shouldBe None
  }

  "GNOME" should "reduce motion when its animations are off" in {
    OsMotionParsers.gnome(ok("false\n")) shouldBe Some(true)
    OsMotionParsers.gnome(ok("true\n")) shouldBe Some(false)
    OsMotionParsers.gnome(failed) shouldBe None
  }

  "KDE" should "reduce motion when its animations are instant, however slow or fast they are otherwise" in {
    OsMotionParsers.kde(ok("0\n")) shouldBe Some(true)
    OsMotionParsers.kde(ok("0.0\n")) shouldBe Some(true)
    OsMotionParsers.kde(ok("0.25\n")) shouldBe Some(false)
    OsMotionParsers.kde(ok("\n")) shouldBe None
    OsMotionParsers.kde(failed) shouldBe None
  }

  private def detected(osName: String)(answer: PartialFunction[String, String]): (Boolean, List[String]) =
    (for
      asked <- Ref.of[IO, List[String]](Nil)
      answers = (command: List[String]) =>
        asked.update(_ :+ command.head).as(answer.lift(command.mkString(" ")).map(ProcessOutput(0, _)))
      reduces <- OsMotionDetector.forOs(osName, answers).detect.map(_.reduces)
      names   <- asked.get
    yield (reduces, names)).unsafeRunSync()

  "The detector" should "ask macOS and Windows for the one value each keeps" in {
    detected("Mac OS X") { case "defaults read com.apple.universalaccess reduceMotion" => "1\n" } shouldBe
      (true, List("defaults"))
    detected("Windows 11") {
      case "reg query HKCU\\Control Panel\\Desktop /v UserPreferencesMask" =>
        "    UserPreferencesMask    REG_BINARY    9012038010000000\r\n"
    } shouldBe (true, List("reg"))
  }

  it should "take any of the Linux desktops' settings that reduces motion, and ask no further" in {
    detected("Linux") { case command if command.startsWith("gdbus") => "(<uint32 1>,)\n" } shouldBe
      (true, List("gdbus"))
    detected("Linux") {
      case command if command.startsWith("gdbus")     => "(<uint32 0>,)\n"
      case command if command.startsWith("gsettings") => "false\n"
    } shouldBe (true, List("gdbus", "gsettings"))
    detected("Linux") { case command if command.startsWith("kreadconfig6") => "0\n" } shouldBe
      (true, List("gdbus", "gsettings", "kreadconfig6"))
  }

  it should "leave motion as it is when nothing answers, and on a system it has no question for" in {
    detected("Linux")(PartialFunction.empty)._1 shouldBe false
    detected("Plan 9")(PartialFunction.empty) shouldBe (false, Nil)
    OsMotionDetector
      .forOs("Mac OS X", _ => IO.raiseError(new java.io.IOException("no")))
      .detect
      .map(_.reduces)
      .unsafeRunSync() shouldBe false
  }

  "What it found" should "say which source asked for less, and which were asked before it" in {
    def described(osName: String)(answer: PartialFunction[String, String]): String =
      OsMotionDetector
        .forOs(osName, command => IO.pure(answer.lift(command.head).map(ProcessOutput(0, _))))
        .detect
        .unsafeRunSync()
        .describe

    described("Linux") { case "gsettings" => "false\n" } shouldBe
      "reduced (the desktop portal gives no answer, GNOME asks for less)"
    described("Linux") {
      case "gdbus"     => "(<uint32 0>,)\n"
      case "gsettings" => "true\n"
    } shouldBe "full (the desktop portal does not ask for less, GNOME does not ask for less, KDE gives no answer)"
    described("Plan 9")(PartialFunction.empty) shouldBe "full (nothing to ask)"
  }
