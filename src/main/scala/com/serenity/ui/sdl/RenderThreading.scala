package com.serenity.ui.sdl

/** Whether a window's frames are drawn and swapped on a thread of their own or on the window's thread (#2380). */
enum RenderThreading:
  /** A render thread, so the window's thread goes on taking events while a frame is drawn. */
  case Separate

  /** The window's thread: events wait for a frame being drawn. */
  case Shared

object RenderThreading:

  val Property = "serenity.sdl.renderThread"

  /** What a window asks for before it knows its renderer: a threading forced by `-Dserenity.sdl.renderThread`, or the
    * one its renderer calls for.
    */
  enum Choice:
    case Forced(threading: RenderThreading)
    case ForRenderer

    def resolve(renderer: String): RenderThreading = this match
      case Forced(threading) => threading
      case ForRenderer       => forRenderer(renderer)

  def choice(properties: Map[String, String]): Choice =
    properties.get(Property) match
      case Some("separate") => Choice.Forced(Separate)
      case Some("shared")   => Choice.Forced(Shared)
      case _                => Choice.ForRenderer

  // Mesa's names for its software renderers; "Software Rasterizer" is what swrast reports.
  private val SoftwareRenderers = List("llvmpipe", "softpipe", "swrast", "software rasterizer")

  /** [[Shared]] on a software renderer, [[Separate]] otherwise. On a laptop GPU the render thread took a burst's
    * slowest key 17% sooner and its last key 12% sooner; on four cores saturated by Mesa's software renderer it added
    * up to 12 ms at the 95th percentile, competing with the rasteriser for cores (bench/README.md).
    */
  def forRenderer(renderer: String): RenderThreading =
    val name = renderer.toLowerCase
    if SoftwareRenderers.exists(name.contains) then Shared else Separate
