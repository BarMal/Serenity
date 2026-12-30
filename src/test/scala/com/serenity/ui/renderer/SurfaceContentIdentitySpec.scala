package com.serenity.ui.renderer

import com.serenity.state.models.PaneId
import org.jetbrains.skia.Surface
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A surface's identity is the object's own, fixed for as long as anything remembers it. A Skia `Surface` compares and
  * hashes by its native handle, which closing it sets to zero, so a key that was its equality moved inside every map
  * holding it, and the frame state's bounded caches failed to find their own oldest key (#2881).
  */
class SurfaceContentIdentitySpec extends AnyFlatSpec with Matchers:

  "The identity of a surface" should "be the same before and after the surface is closed" in {
    val surface = Surface.Companion.makeRasterN32Premul(4, 4)
    val key     = SurfaceContentIdentity(surface)
    val hash    = key.hashCode
    surface.close()
    key.hashCode shouldBe hash
    key shouldBe SurfaceContentIdentity(surface)
  }

  it should "tell two surfaces apart, whatever they compare as" in {
    val surface = Surface.Companion.makeRasterN32Premul(4, 4)
    SurfaceContentIdentity(surface) should not be SurfaceContentIdentity(Surface.Companion.makeRasterN32Premul(4, 4))
    SurfaceContentIdentity(surface) shouldBe SurfaceContentIdentity(surface)
  }

  "The frame state of a surface that was closed" should "still be found, and leave the cache's eviction working" in {
    val capacity = 4
    val state    = RendererFrameState(capacity)
    val surface  = Surface.Companion.makeRasterN32Premul(4, 4)
    val key      = SurfaceContentIdentity(surface)
    val ghosts   = Map(PaneId(0) -> Vector(Some(RowOverlay.Ghost("ghost"))))
    state.rememberRowGhosts(key, ghosts)
    surface.close()
    state.previousRowGhostsFor(key) shouldBe ghosts
    (1 to capacity + 1).foreach(index =>
      state.rememberRowGhosts(SurfaceContentIdentity(Integer.valueOf(index)), Map.empty)
    )
    state.previousRowGhostsFor(key) shouldBe Map.empty
  }
