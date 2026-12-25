package com.serenity.app

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.ui.renderer.{FrameSurfaceFactory, FrameSurfaceRequest, RenderSurface}
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SurfaceCatalogueSpec extends AnyFlatSpec with Matchers:

  private val skiaFactory: FrameSurfaceFactory = new FrameSurfaceFactory:
    def create(request: FrameSurfaceRequest): RenderSurface = SkiaRasterSurfaceFactory.create(request)

  private val rasterFactory: FrameSurfaceFactory = new FrameSurfaceFactory:
    def create(request: FrameSurfaceRequest): RenderSurface = SkiaRasterSurfaceFactory.create(request)

  final private class Built:
    val skia: AtomicInteger   = new AtomicInteger(0)
    val raster: AtomicInteger = new AtomicInteger(0)

    val catalogue: SurfaceCatalogue = SurfaceCatalogue(
      () =>
        skia.incrementAndGet()
        skiaFactory
      ,
      () =>
        raster.incrementAndGet()
        rasterFactory
    )

  "SurfaceCatalogue.factoryFor" should "offer nothing for the terminal" in {
    val built = new Built
    built.catalogue.factoryFor(RenderBackend.Terminal) shouldBe None
    (built.skia.get, built.raster.get) shouldBe (0, 0)
  }

  it should "offer the Skia factory for Skia, building it only when the window asks" in {
    val built   = new Built
    val offered = built.catalogue.factoryFor(RenderBackend.Skia)
    (built.skia.get, built.raster.get) shouldBe (0, 0)
    offered.map(_()) shouldBe Some(skiaFactory)
    (built.skia.get, built.raster.get) shouldBe (1, 0)
  }

  it should "offer the raster factory for the raster backend, building it only when the window asks" in {
    val built   = new Built
    val offered = built.catalogue.factoryFor(RenderBackend.SkiaRaster)
    (built.skia.get, built.raster.get) shouldBe (0, 0)
    offered.map(_()) shouldBe Some(rasterFactory)
    (built.skia.get, built.raster.get) shouldBe (0, 1)
  }

  it should "offer both Skia factories in the catalogue a release uses" in {
    SurfaceCatalogue.Available.factoryFor(RenderBackend.Skia).map(_()) shouldBe
      Some(com.serenity.ui.skia.SkiaLayerSurfaceFactory)
    SurfaceCatalogue.Available.factoryFor(RenderBackend.SkiaRaster).map(_()) shouldBe
      Some(com.serenity.ui.skia.SkiaRasterSurfaceFactory)
  }

end SurfaceCatalogueSpec
