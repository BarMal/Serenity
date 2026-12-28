package com.serenity.ui.terminal

import java.awt.GraphicsEnvironment
import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.util.concurrent.TimeUnit

import com.serenity.TestTemp
import com.serenity.testkit.DisplayExclusive
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Linux docks, window switchers and desktop entries know a window by its class. AWT names it after the thread that
  * first loads its toolkit, so only a whole launch, in a JVM of its own, shows which name a user's desktop sees.
  */
class WindowClassSpec extends AnyFlatSpec with Matchers:

  "The Swing window" should "be known to a Linux desktop as serenity" in {
    assume(System.getProperty("os.name").toLowerCase.contains("linux"), "Only X11 windows have a class")
    assume(!GraphicsEnvironment.isHeadless, "A window needs a display")

    launched.filter(_.startsWith("window class:")) shouldBe List("window class: serenity")
  }

  // The child's window is on the shared display until it exits, so the display is held until then.
  private def launched: List[String] = DisplayExclusive:
    val process = new ProcessBuilder(
      Paths.get(System.getProperty("java.home"), "bin", "java").toString,
      "--add-opens=java.desktop/sun.awt.X11=ALL-UNNAMED",
      "--enable-native-access=ALL-UNNAMED",
      "-Dawt.toolkit.name=XToolkit",
      s"-Duser.home=${TestTemp.directory("serenity-window-class-home")}",
      "-cp",
      testClasspath,
      "WindowClassChild",
      "--gui",
      "--smoke-test"
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).linesIterator.toList
    if !process.waitFor(120, TimeUnit.SECONDS) then
      val _ = process.destroyForcibly()
    output

  private def testClasspath: String =
    val stream = Option(getClass.getResourceAsStream("/crash/test-classpath.txt"))
      .getOrElse(fail("build.sbt did not generate crash/test-classpath.txt"))
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8).trim
    finally stream.close()
