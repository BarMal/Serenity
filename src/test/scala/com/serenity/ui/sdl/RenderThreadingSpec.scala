package com.serenity.ui.sdl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Frames get a render thread of their own unless the GL renderer is a software one (#2380): on a laptop GPU the render
  * thread took a burst's slowest key 17% sooner, while on four cores saturated by Mesa's software renderer it
  * lengthened the tail. `-Dserenity.sdl.renderThread` settles it either way.
  */
class RenderThreadingSpec extends AnyFlatSpec with Matchers:

  "The renderer's threading" should "share the window's thread on Mesa's software renderers" in {
    RenderThreading.forRenderer("llvmpipe (LLVM 20.1.2, 256 bits)") shouldBe RenderThreading.Shared
    RenderThreading.forRenderer("softpipe") shouldBe RenderThreading.Shared
    RenderThreading.forRenderer("swrast") shouldBe RenderThreading.Shared
    RenderThreading.forRenderer("Software Rasterizer") shouldBe RenderThreading.Shared
    RenderThreading.forRenderer("LLVMPIPE") shouldBe RenderThreading.Shared
  }

  it should "give frames a thread of their own on a GPU, or when the renderer is unknown" in {
    RenderThreading.forRenderer("Mesa Intel(R) UHD Graphics 620 (KBL GT2)") shouldBe RenderThreading.Separate
    RenderThreading.forRenderer("AMD Radeon Graphics (radeonsi, renoir, LLVM 18.1.8, DRM 3.59)") shouldBe
      RenderThreading.Separate
    RenderThreading.forRenderer("") shouldBe RenderThreading.Separate
    RenderThreading.forRenderer("unknown") shouldBe RenderThreading.Separate
  }

  "The threading asked for" should "be the renderer's when nothing asks otherwise" in {
    RenderThreading.choice(Map.empty) shouldBe RenderThreading.Choice.ForRenderer
  }

  it should "be forced by -Dserenity.sdl.renderThread=separate or shared" in {
    RenderThreading.choice(Map("serenity.sdl.renderThread" -> "separate")) shouldBe
      RenderThreading.Choice.Forced(RenderThreading.Separate)
    RenderThreading.choice(Map("serenity.sdl.renderThread" -> "shared")) shouldBe
      RenderThreading.Choice.Forced(RenderThreading.Shared)
  }

  it should "be the renderer's for a value it does not know" in {
    RenderThreading.choice(Map("serenity.sdl.renderThread" -> "sideways")) shouldBe RenderThreading.Choice.ForRenderer
  }

  "A forced threading" should "win over the renderer's, either way" in {
    RenderThreading.Choice.Forced(RenderThreading.Separate).resolve("llvmpipe (LLVM 20.1.2, 256 bits)") shouldBe
      RenderThreading.Separate
    RenderThreading.Choice.Forced(RenderThreading.Shared).resolve("Mesa Intel(R) UHD Graphics 620 (KBL GT2)") shouldBe
      RenderThreading.Shared
  }

  "The renderer's choice" should "resolve to what the renderer calls for" in {
    RenderThreading.Choice.ForRenderer.resolve("llvmpipe (LLVM 20.1.2, 256 bits)") shouldBe RenderThreading.Shared
    RenderThreading.Choice.ForRenderer.resolve("Mesa Intel(R) UHD Graphics 620 (KBL GT2)") shouldBe
      RenderThreading.Separate
  }
