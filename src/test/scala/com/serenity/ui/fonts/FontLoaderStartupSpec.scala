package com.serenity.ui.fonts

import java.util.concurrent.atomic.AtomicReference

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.ui.fonts.FontLoader.FontConfig
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Resolving a role's family can ask fontconfig, which spawns a process: the start-up font specs do that when their
  * `IO` runs, and on a thread made for blocking work, never while the `IO` is only being built.
  */
class FontLoaderStartupSpec extends AnyFlatSpec with Matchers:

  private def recordingResolve(threads: AtomicReference[List[String]]): String => String =
    family =>
      val _ = threads.updateAndGet(Thread.currentThread.getName :: _)
      family

  private val loads: List[(String, (FontConfig, String => String) => IO[?])] = List(
    "code" -> ((config, resolve) => FontLoader.loadCodeSpec(config, resolve)),
    "text" -> ((config, resolve) => FontLoader.loadTextSpec(config, resolve)),
    "UI"   -> ((config, resolve) => FontLoader.loadUiSpec(config, resolve))
  )

  loads.foreach { (role, load) =>
    s"Loading the $role font spec" should "resolve nothing until it runs, then resolve on a blocking thread" in {
      val threads = new AtomicReference(List.empty[String])
      // A named family, not the bundled code font, so every role asks the resolver.
      val config = FontConfig().copy(codeFontFamily = LogicalFontFamilies.Monospaced)
      val io     = load(config, recordingResolve(threads))

      threads.get shouldBe Nil
      val _ = io.unsafeRunSync()
      threads.get should not be empty
      all(threads.get) should include("blocker")
    }
  }
