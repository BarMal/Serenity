package com.serenity.app

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.DurationInt

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.app.RenderBackendSelection.Probe
import com.serenity.config.{RenderBackendSetting, RenderStartupSettings, SkiaFrames, WaylandRender}
import com.serenity.ui.renderer.FrameSurfaceFactory
import com.serenity.ui.skia.SkiaRasterSurfaceFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GraphicsStartupSpec extends AnyFlatSpec with Matchers:

  private val jbr = Map("java.vendor" -> "JetBrains s.r.o.", "java.vm.vendor" -> "JetBrains s.r.o.")

  private val x11Env = ToolkitSelection.Environment("Linux", Map.empty, Map("DISPLAY" -> ":0"), false, None)

  private val waylandEnv = ToolkitSelection.Environment(
    "Linux",
    jbr,
    Map("DISPLAY" -> ":0", "WAYLAND_DISPLAY" -> "wayland-1"),
    waylandToolkitAvailable = true,
    waylandSocketProblem = None
  )

  final private class Counters:
    val probes: AtomicInteger = new AtomicInteger(0)
    val peeks: AtomicInteger  = new AtomicInteger(0)
    val built: AtomicInteger  = new AtomicInteger(0)

  private def resolve(
    counters: Counters,
    launch: GraphicsStartup.Launch = GraphicsStartup.Launch(windowed = true, safeMode = false),
    environment: ToolkitSelection.Environment = x11Env,
    configured: RenderStartupSettings = RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster),
    probe: Probe = Probe.Loaded
  ): GraphicsStartup.Resolved =
    def factory(): FrameSurfaceFactory =
      counters.built.incrementAndGet()
      SkiaRasterSurfaceFactory
    GraphicsStartup
      .resolve(
        launch,
        environment,
        SurfaceCatalogue(() => factory(), () => factory()),
        IO(counters.peeks.incrementAndGet()).as(configured),
        IO(counters.probes.incrementAndGet()).as(probe)
      )
      .unsafeRunSync()

  private def settings(backend: RenderBackendSetting, wayland: WaylandRender): RenderStartupSettings =
    RenderStartupSettings(backend, wayland)

  "GraphicsStartup.resolve" should "choose Skia, leaving its factory for the window to build, when everything allows it" in {
    val counters = new Counters
    val resolved = resolve(counters)
    resolved.backend.backend shouldBe RenderBackend.Skia
    resolved.display shouldBe a[GraphicsStartup.Display.Window]
    counters.probes.get shouldBe 1
    withClue("a window host with its own surfaces, as SDL's is, must not have the Swing factory built: ")(
      counters.built.get shouldBe 0
    )
    resolved.display.route(surfaces => surfaces(), fail("the terminal branch ran"))
    counters.built.get shouldBe 1
  }

  it should "choose Skia under auto, probing once and building no factory" in {
    val counters = new Counters
    val resolved =
      resolve(counters, configured = RenderStartupSettings(RenderBackendSetting.Auto, WaylandRender.SkiaRaster))
    resolved.backend shouldBe RenderBackendSelection.Decision(RenderBackend.Skia, "native probe passed")
    counters.probes.get shouldBe 1
    counters.built.get shouldBe 0
  }

  it should "fall back to the terminal under auto when the probe fails, naming the cause and building nothing" in {
    val counters = new Counters
    val resolved = resolve(
      counters,
      configured = RenderStartupSettings(RenderBackendSetting.Auto, WaylandRender.SkiaRaster),
      probe = Probe.Failed("no libGL")
    )
    resolved.backend.backend shouldBe RenderBackend.Terminal
    resolved.backend.reason should include("no libGL")
    resolved.backend.skiaFailure shouldBe Some("no libGL")
    resolved.display shouldBe GraphicsStartup.Display.Terminal
    resolved.windowed shouldBe false
    counters.built.get shouldBe 0
  }

  it should "fail a window launch with no terminal when the probe fails, naming the cause" in {
    val counters = new Counters
    val launch   = GraphicsStartup.Launch(windowed = true, safeMode = false, terminalAvailable = false)
    val failure =
      intercept[GraphicsStartup.SkiaUnavailable](resolve(counters, launch = launch, probe = Probe.Failed("no libGL")))
    failure.getMessage should (include("Skia could not load") and include("no libGL"))
    counters.built.get shouldBe 0
  }

  it should "fail a forced window, whatever the terminal, when the probe fails" in {
    for terminal <- List(true, false) do
      val launch =
        GraphicsStartup.Launch(windowed = true, safeMode = false, forcedWindow = true, terminalAvailable = terminal)
      intercept[GraphicsStartup.SkiaUnavailable](
        resolve(new Counters, launch = launch, probe = Probe.Failed("no libGL"))
      )
  }

  it should "give a forced window its Skia surfaces when the probe loads" in {
    val launch = GraphicsStartup.Launch(windowed = true, safeMode = false, forcedWindow = true)
    resolve(new Counters, launch = launch).display shouldBe a[GraphicsStartup.Display.Window]
  }

  it should "keep a terminal launch on the terminal whatever the probe would say" in {
    val counters = new Counters
    val launch   = GraphicsStartup.Launch(windowed = false, safeMode = false, terminalAvailable = false)
    resolve(counters, launch = launch, probe = Probe.Failed("no libGL")).display shouldBe
      GraphicsStartup.Display.Terminal
    counters.probes.get shouldBe 0
  }

  it should "carry the configured Skia vsync, off by default, for a windowed launch" in {
    resolve(new Counters).skiaVsync shouldBe false
    resolve(
      new Counters,
      configured = RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster, skiaVsync = true)
    ).skiaVsync shouldBe true
  }

  it should "carry the configured Skia frame form, images by default, for a windowed launch" in {
    resolve(new Counters).skiaFrames shouldBe SkiaFrames.Image
    resolve(
      new Counters,
      configured =
        RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster, skiaFrames = SkiaFrames.Picture)
    ).skiaFrames shouldBe SkiaFrames.Picture
  }

  it should "leave the Skia frame form at images for a terminal or safe-mode launch whatever the config says" in {
    val pictures =
      RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster, skiaFrames = SkiaFrames.Picture)
    resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = false, safeMode = false),
      configured = pictures
    ).skiaFrames shouldBe SkiaFrames.Image
    resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = true, safeMode = true),
      configured = pictures
    ).skiaFrames shouldBe SkiaFrames.Image
  }

  it should "leave Skia vsync off for a terminal or safe-mode launch whatever the config says" in {
    val on = RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster, skiaVsync = true)
    resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = false, safeMode = false),
      configured = on
    ).skiaVsync shouldBe false
    resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = true, safeMode = true),
      configured = on
    ).skiaVsync shouldBe false
  }

  it should "not probe, read the config or build Skia for a terminal launch" in {
    val counters = new Counters
    val resolved = resolve(counters, launch = GraphicsStartup.Launch(windowed = false, safeMode = false))
    resolved.backend.backend shouldBe RenderBackend.Terminal
    resolved.display shouldBe GraphicsStartup.Display.Terminal
    (counters.probes.get, counters.peeks.get, counters.built.get) shouldBe (0, 0, 0)
  }

  it should "still settle the toolkit for a terminal launch" in {
    val resolved = resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = false, safeMode = false),
      environment = waylandEnv
    )
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
  }

  it should "probe Skia in safe mode like any window launch, without reading the config" in {
    val counters = new Counters
    val resolved = resolve(counters, launch = GraphicsStartup.Launch(windowed = true, safeMode = true))
    resolved.backend.backend shouldBe RenderBackend.Skia
    resolved.display shouldBe a[GraphicsStartup.Display.Window]
    (counters.probes.get, counters.peeks.get) shouldBe (1, 0)
  }

  it should "fall back to the terminal in safe mode when the probe fails" in {
    resolve(
      new Counters,
      launch = GraphicsStartup.Launch(windowed = true, safeMode = true),
      probe = Probe.Failed("no libGL")
    ).display shouldBe GraphicsStartup.Display.Terminal
  }

  it should "use the raster surface, probing once, when there is no X11 display" in {
    val counters = new Counters
    val resolved = resolve(counters, environment = x11Env.copy(env = Map.empty))
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
    counters.probes.get shouldBe 1
  }

  it should "fall back to the terminal when the probe fails" in {
    val counters = new Counters
    val resolved = resolve(counters, probe = Probe.Failed("no libGL"))
    resolved.backend.backend shouldBe RenderBackend.Terminal
    resolved.backend.reason should include("no libGL")
    counters.built.get shouldBe 0
  }

  it should "let the environment variable beat the configured setting" in {
    val env = x11Env.copy(env = x11Env.env + (RenderBackendSelection.OverrideVariable -> "skia-raster"))
    resolve(new Counters, environment = env).backend.backend shouldBe RenderBackend.SkiaRaster
  }

  it should "let the --renderer flag beat the environment variable" in {
    val env    = x11Env.copy(env = x11Env.env + (RenderBackendSelection.OverrideVariable -> "skia-raster"))
    val launch = GraphicsStartup.Launch(windowed = true, safeMode = false, renderer = Some(RenderBackendSetting.Skia))
    resolve(new Counters, launch = launch, environment = env).backend.backend shouldBe RenderBackend.Skia
  }

  "GraphicsStartup.resolve on a Wayland session" should "keep WLToolkit and paint with the Skia raster for ui.render.wayland=skia-raster, probing once" in {
    val counters = new Counters
    val resolved = resolve(counters, environment = waylandEnv)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
    counters.probes.get shouldBe 1
  }

  it should "name ui.render.wayland as the reason for the raster under WLToolkit, whatever the backend setting" in {
    val explicit = settings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster)
    resolve(new Counters, environment = waylandEnv, configured = explicit).backend.reason shouldBe
      "ui.render.wayland=skia-raster"
  }

  it should "force XToolkit before AWT and choose Skia for ui.render.wayland=xwayland" in {
    val counters = new Counters
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val resolved = resolve(counters, environment = waylandEnv, configured = xwayland)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.X11
    resolved.backend.backend shouldBe RenderBackend.Skia
    counters.probes.get shouldBe 1
  }

  it should "force XToolkit from the --wayland-render flag and the environment variable too" in {
    val flag = GraphicsStartup.Launch(windowed = true, safeMode = false, waylandRender = Some(WaylandRender.XWayland))
    resolve(new Counters, launch = flag, environment = waylandEnv).toolkit.choice shouldBe ToolkitSelection.Choice.X11
    val env = waylandEnv.copy(env = waylandEnv.env + (RenderBackendSelection.WaylandOverrideVariable -> "xwayland"))
    resolve(new Counters, environment = env).toolkit.choice shouldBe ToolkitSelection.Choice.X11
  }

  it should "let --wayland-render=skia-raster beat an xwayland setting and keep WLToolkit" in {
    val flag =
      GraphicsStartup.Launch(windowed = true, safeMode = false, waylandRender = Some(WaylandRender.SkiaRaster))
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val resolved = resolve(new Counters, launch = flag, environment = waylandEnv, configured = xwayland)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
  }

  it should "leave the toolkit on Wayland when the xwayland probe fails" in {
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val resolved = resolve(new Counters, environment = waylandEnv, configured = xwayland, probe = Probe.Failed("x"))
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
    resolved.backend.backend shouldBe RenderBackend.Terminal
  }

  it should "not force XToolkit without an X11 display" in {
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val noX11    = waylandEnv.copy(env = Map("WAYLAND_DISPLAY" -> "wayland-1"))
    resolve(new Counters, environment = noX11, configured = xwayland).toolkit.choice shouldBe
      ToolkitSelection.Choice.Wayland
  }

  it should "let SERENITY_TOOLKIT=wayland win over xwayland, falling back to the Skia raster" in {
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val env      = waylandEnv.copy(env = waylandEnv.env + ("SERENITY_TOOLKIT" -> "wayland"))
    val resolved = resolve(new Counters, environment = env, configured = xwayland)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
  }

  it should "let a toolkit named on the command line win over xwayland" in {
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.XWayland)
    val env      = waylandEnv.copy(properties = jbr + (ToolkitSelection.ToolkitProperty -> "WLToolkit"))
    val resolved = resolve(new Counters, environment = env, configured = xwayland)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.PlatformDefault
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
  }

  it should "keep WLToolkit and choose the raster backend for skia-raster when a raster factory exists" in {
    val counters = new Counters
    val raster   = settings(RenderBackendSetting.Auto, WaylandRender.SkiaRaster)
    val resolved = resolve(counters, environment = waylandEnv, configured = raster)
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.Wayland
    resolved.backend.backend shouldBe RenderBackend.SkiaRaster
    counters.built.get shouldBe 0
  }

  it should "ignore the wayland render on a session that is not on WLToolkit" in {
    val stockJdk = waylandEnv.copy(properties = Map.empty, waylandToolkitAvailable = false)
    val xwayland = settings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster)
    val resolved = resolve(new Counters, environment = stockJdk, configured = xwayland)
    resolved.backend.backend shouldBe RenderBackend.Skia
    resolved.toolkit.choice shouldBe ToolkitSelection.Choice.PlatformDefault
  }

  "GraphicsStartup.Display.route" should "run only the window branch for a window, handing it the surfaces" in {
    val surfaces = SkiaRasterSurfaceFactory
    GraphicsStartup.Display
      .Window(() => surfaces)
      .route(handed => handed() eq surfaces, fail("the terminal branch ran")) shouldBe
      true
  }

  it should "run only the terminal branch for the terminal" in {
    GraphicsStartup.Display.Terminal.route(_ => fail("the window branch ran"), "terminal") shouldBe "terminal"
  }

  "GraphicsStartup.launchOf" should "force the window for --gui, --smoke-test and --startup-probe, and for nothing else" in {
    for options <- List(LaunchOptions(gui = true), LaunchOptions(smokeTest = true), LaunchOptions(startupProbe = true))
    do GraphicsStartup.launchOf(options, stdoutIsTty = true).forcedWindow shouldBe true
    for options <- List(LaunchOptions(), LaunchOptions(tui = true), LaunchOptions(safeMode = true)) do
      GraphicsStartup.launchOf(options, stdoutIsTty = true).forcedWindow shouldBe false
  }

  it should "force the window for a named window host, so one that cannot open is a failure" in {
    val named  = LaunchOptions(windowHost = WindowHostChoice.Sdl3, windowHostNamed = true)
    val launch = GraphicsStartup.launchOf(named, stdoutIsTty = true)
    (launch.windowed, launch.forcedWindow) shouldBe (true, true)
  }

  it should "not force the window for the host the platform opens by default" in {
    val launch = GraphicsStartup.launchOf(LaunchOptions(windowHost = WindowHostChoice.Sdl3), stdoutIsTty = true)
    launch.forcedWindow shouldBe false
  }

  it should "report whether there is a terminal to fall back to" in {
    GraphicsStartup.launchOf(LaunchOptions(), stdoutIsTty = true).terminalAvailable shouldBe true
    GraphicsStartup.launchOf(LaunchOptions(), stdoutIsTty = false).terminalAvailable shouldBe false
  }

  it should "keep asking for the window or the terminal as the command line does" in {
    GraphicsStartup.launchOf(LaunchOptions(tui = true), stdoutIsTty = true).windowed shouldBe false
    GraphicsStartup.launchOf(LaunchOptions(gui = true), stdoutIsTty = true).windowed shouldBe true
  }

  it should "probe a window launch once whatever the render settings say, so the probe can start before they are read" in {
    val all =
      for
        backend <- RenderBackendSetting.values.toList
        wayland <- WaylandRender.values.toList
        vsync   <- List(false, true)
        frames  <- SkiaFrames.values.toList
        env     <- List(x11Env, waylandEnv)
        probe   <- List(Probe.Loaded, Probe.Failed("no libGL"))
      yield (RenderStartupSettings(backend, wayland, vsync, frames), env, probe)
    all.foreach { (settings, env, probe) =>
      val counters = new Counters
      val launch   = GraphicsStartup.Launch(windowed = true, safeMode = false, terminalAvailable = true)
      withClue((settings, env.env, probe)) {
        GraphicsStartup
          .resolve(
            launch,
            env,
            SurfaceCatalogue(() => SkiaRasterSurfaceFactory, () => SkiaRasterSurfaceFactory),
            IO(counters.peeks.incrementAndGet()).as(settings),
            IO(counters.probes.incrementAndGet()).as(probe)
          )
          .attempt
          .unsafeRunSync()
        (counters.probes.get, counters.peeks.get) shouldBe (1, 1)
      }
    }
  }

  it should "probe Skia beside reading the render settings, not after it" in {
    val resolved =
      Deferred[IO, Unit]
        .flatMap { probing =>
          GraphicsStartup.resolve(
            GraphicsStartup.Launch(windowed = true, safeMode = false),
            x11Env,
            SurfaceCatalogue(() => SkiaRasterSurfaceFactory, () => SkiaRasterSurfaceFactory),
            probing.get.as(RenderStartupSettings(RenderBackendSetting.Skia, WaylandRender.SkiaRaster)),
            probing.complete(()).as(Probe.Loaded)
          )
        }
        .timeout(10.seconds)
        .unsafeRunSync()
    resolved.backend.backend shouldBe RenderBackend.Skia
  }
