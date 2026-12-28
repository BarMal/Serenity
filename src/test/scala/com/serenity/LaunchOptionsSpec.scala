package com.serenity

import java.nio.file.Path

import com.serenity.app.RendererChoice.Candidate
import com.serenity.app.{LaunchOptions, WindowHostChoice}
import com.serenity.config.{RenderBackendSetting, WaylandRender}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LaunchOptionsSpec extends AnyFlatSpec with Matchers:

  /** The parse succeeded, or the test fails with the parser's own message rather than a NoSuchElementException. */
  private def parsed(args: List[String]): LaunchOptions =
    LaunchOptions.parse(args).fold(help => fail(s"expected a successful parse, got:\n$help"), identity)

  private def parsedOn(osName: String, args: List[String]): LaunchOptions =
    LaunchOptions.parse(args, osName).fold(help => fail(s"expected a successful parse, got:\n$help"), identity)

  "LaunchOptions.parse" should "accept an explicit open path" in {
    parsed(List("--open", "notes.md")).openPath shouldBe Some(Path.of("notes.md"))
  }

  it should "accept a file alias" in {
    parsed(List("--file", "notes.md")).openPath shouldBe Some(Path.of("notes.md"))
  }

  it should "accept a bare launch path" in {
    parsed(List("notes.md")).openPath shouldBe Some(Path.of("notes.md"))
  }

  it should "open nothing when no path is given" in {
    parsed(Nil).openPaths shouldBe Nil
    parsed(Nil).openPath shouldBe None
  }

  it should "accept several bare paths, as a file manager launches with a multi-file selection" in {
    parsed(List("a.md", "b.md", "c.md")).openPaths shouldBe List("a.md", "b.md", "c.md").map(Path.of(_))
  }

  it should "put the --open and --file path ahead of the bare paths" in {
    parsed(List("--open", "a.md", "b.md", "c.md")).openPaths shouldBe List("a.md", "b.md", "c.md").map(Path.of(_))
    parsed(List("b.md", "--file", "a.md")).openPaths shouldBe List("a.md", "b.md").map(Path.of(_))
  }

  it should "keep flags working alongside several paths" in {
    val options = parsed(List("a.md", "--tui", "b.md", "--eco"))
    options.openPaths shouldBe List("a.md", "b.md").map(Path.of(_))
    options.tui shouldBe true
    options.eco shouldBe true
  }

  it should "open the first path as part of startup and leave the rest as extra" in {
    val options = parsed(List("a.md", "b.md"))
    options.openPath shouldBe Some(Path.of("a.md"))
    options.extraOpenPaths shouldBe List(Path.of("b.md"))
  }

  it should "open every file behind the first frame when the start page comes first" in {
    val options = parsed(List("a.md", "b.md")).copy(startPageFirst = true)

    options.openPath shouldBe None
    options.extraOpenPaths shouldBe List(Path.of("a.md"), Path.of("b.md"))
  }

  it should "reject an unrecognised flag rather than silently discarding the arguments after it" in {
    // Previously this returned openPath = None: the unknown flag was not filtered, landed at the head of the
    // match, and took `notes.md` down with it. Silently opening nothing looks like a broken editor (#1280).
    val result = LaunchOptions.parse(List("--unknown", "notes.md"))
    result.isLeft shouldBe true
    result.left.toOption.map(_.errors).getOrElse(Nil) should not be empty
  }

  it should "reject --open with no path rather than starting with no file" in {
    val result = LaunchOptions.parse(List("--open"))
    result.isLeft shouldBe true
    result.left.toOption.map(_.errors).getOrElse(Nil) should not be empty
  }

  it should "treat --help as a request rather than an error" in {
    val result = LaunchOptions.parse(List("--help"))
    result.isLeft shouldBe true
    result.left.toOption.map(_.errors).getOrElse(List("unexpected")) shouldBe empty
  }

  it should "accept --version" in {
    parsed(List("--version")).showVersion shouldBe true
  }

  it should "not set showVersion when it is absent" in {
    parsed(List("notes.md")).showVersion shouldBe false
  }

  it should "recognise --smoke-test and leave it off by default" in {
    parsed(List("--smoke-test")).smokeTest shouldBe true
    parsed(List("notes.md")).smokeTest shouldBe false
  }

  it should "use the window for --smoke-test even where the terminal would be chosen" in {
    val options = parsed(List("--smoke-test"))
    LaunchOptions.resolveTuiMode(options, env = Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe false
  }

  it should "recognise --startup-probe and leave it off by default" in {
    parsed(List("--startup-probe")).startupProbe shouldBe true
    parsed(List("notes.md")).startupProbe shouldBe false
  }

  it should "use the window for --startup-probe even where the terminal would be chosen" in {
    val options = parsed(List("--startup-probe"))
    LaunchOptions.resolveTuiMode(options, env = Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe false
  }

  it should "keep --startup-probe out of --help, as it is a benchmark hook and not a feature" in {
    LaunchOptions.command.showHelp.toString should not include "startup-probe"
  }

  it should "open SDL's window on Linux and Swing's elsewhere, unless --window-host names one" in {
    parsedOn("Linux", List("notes.md")).windowHost shouldBe WindowHostChoice.Sdl3
    parsedOn("Windows 11", List("notes.md")).windowHost shouldBe WindowHostChoice.Swing
    parsedOn("Mac OS X", List("notes.md")).windowHost shouldBe WindowHostChoice.Swing
    parsedOn("Linux", List("--window-host=swing")).windowHost shouldBe WindowHostChoice.Swing
    parsedOn("Windows 11", List("--window-host=sdl3", "notes.md")).windowHost shouldBe WindowHostChoice.Sdl3
  }

  it should "say whether --window-host named the window host" in {
    parsedOn("Linux", List("notes.md")).windowHostNamed shouldBe false
    parsedOn("Linux", List("--window-host=sdl3")).windowHostNamed shouldBe true
    parsedOn("Linux", List("--window-host=swing")).windowHostNamed shouldBe true
  }

  it should "force a window only when --window-host was given, not for the host a platform opens by default" in {
    parsedOn("Linux", List("notes.md")).forcesWindow shouldBe false
    parsedOn("Linux", List("--window-host=sdl3")).forcesWindow shouldBe true
    parsedOn("Linux", List("--window-host=swing")).forcesWindow shouldBe true
  }

  it should "still choose the terminal on Linux with no display, though SDL's window is the default there" in {
    val options = parsedOn("Linux", List("notes.md"))
    LaunchOptions.resolveTuiMode(options, env = Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe true
  }

  it should "refuse a window host it does not know, naming the ones it does" in
    LaunchOptions
      .parse(List("--window-host=gtk"))
      .left
      .map(_.toString)
      .fold(
        _ should (include("'gtk'") and include("swing, sdl3")),
        _ => fail("--window-host=gtk should be refused")
      )

  it should "use a window when a window host is named, even where the terminal would be chosen" in {
    val options = parsed(List("--window-host=sdl3", "--tui"))
    LaunchOptions.resolveTuiMode(options, env = Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe false
  }

  it should "list --window-host in --help, as the way back to the Swing window that the fallback notice names" in {
    val help = LaunchOptions.command.showHelp.toString
    help should include("--window-host <swing|sdl3>")
    help should include("swing")
  }

  it should "recognise --optimize-renderer, with --thorough and --apply, and leave them off by default" in {
    val all = parsed(List("--optimize-renderer", "--thorough", "--apply"))
    (all.optimizeRenderer, all.thorough, all.apply) shouldBe (true, true, true)
    val plain = parsed(List("--optimize-renderer"))
    (plain.optimizeRenderer, plain.thorough, plain.apply) shouldBe (true, false, false)
    val none = parsed(List("notes.md"))
    (none.optimizeRenderer, none.thorough, none.apply) shouldBe (false, false, false)
  }

  it should "refuse --thorough and --apply without --optimize-renderer, naming the flag they need" in
    List("--thorough", "--apply").foreach { flag =>
      LaunchOptions.parse(List(flag)).left.map(_.toString) match
        case Left(text) => text should (include(flag) and include("--optimize-renderer"))
        case Right(_)   => fail(s"$flag alone should be refused")
    }

  it should "describe --optimize-renderer in --help, with how long it takes and that it types into a window" in {
    val help = LaunchOptions.command.showHelp.toString
    help should (include("--optimize-renderer") and include("--thorough") and include("--apply"))
  }

  it should "recognise the hidden --renderer-trial=<mode> and leave it off by default" in {
    parsed(List("--renderer-trial=layer+image")).rendererTrial shouldBe Some(Candidate.LayerImage)
    parsed(List("--renderer-trial=skia-raster", "--safe-mode")).rendererTrial shouldBe Some(Candidate.SkiaRaster)
    parsed(List("--renderer-trial=layer+picture")).rendererTrial shouldBe Some(Candidate.LayerPicture)
    parsed(List("notes.md")).rendererTrial shouldBe None
  }

  it should "refuse --renderer-trial with a mode it does not know, and list the modes" in {
    LaunchOptions.parse(List("--renderer-trial=java2d")).left.map(_.toString) match
      case Left(text) => text should (include("java2d") and include("layer+image") and include("skia-raster"))
      case Right(_)   => fail("an unknown mode should be refused")
  }

  it should "use the window for --renderer-trial, and keep it out of --help as a hook and not a feature" in {
    val options = parsed(List("--renderer-trial=layer+image"))
    LaunchOptions.resolveTuiMode(options, env = Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe false
    LaunchOptions.command.showHelp.toString should not include "renderer-trial"
  }

  it should "start normally, without safe mode or any reset, when none is asked for" in {
    val options = parsed(List("notes.md"))
    (options.safeMode, options.resetConfig, options.resetSession) shouldBe (false, false, false)
  }

  it should "recognise --safe-mode and its --safe alias" in {
    parsed(List("--safe-mode")).safeMode shouldBe true
    parsed(List("--safe")).safeMode shouldBe true
  }

  it should "recognise --reset-config and --reset-session independently" in {
    parsed(List("--reset-config")) shouldBe LaunchOptions(resetConfig = true)
    parsed(List("--reset-session")) shouldBe LaunchOptions(resetSession = true)
    parsed(List("--reset-config", "--reset-session", "--safe-mode", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      safeMode = true,
      resetConfig = true,
      resetSession = true
    )
  }

  it should "document safe mode and both resets in --help" in {
    val help = LaunchOptions.parse(List("--help")).left.toOption.map(_.toString).getOrElse("")
    help should include("--safe-mode")
    help should include("--reset-config")
    help should include("--reset-session")
    help should include("did not finish starting")
  }

  it should "default eco to false" in {
    parsed(List("notes.md")).eco shouldBe false
  }

  it should "recognise a bare --eco flag" in {
    parsed(List("--eco")).eco shouldBe true
  }

  it should "recognise --eco alongside an open path, regardless of order" in {
    parsed(List("--eco", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      eco = true
    )
    parsed(List("notes.md", "--eco")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      eco = true
    )
  }

  it should "recognise --eco alongside --open" in {
    parsed(List("--eco", "--open", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      eco = true
    )
  }

  it should "default tui and gui to false" in {
    val options = parsed(List("notes.md"))
    options.tui shouldBe false
    options.gui shouldBe false
  }

  it should "recognise a bare --tui flag" in {
    parsed(List("--tui")).tui shouldBe true
  }

  it should "recognise a bare --gui flag" in {
    parsed(List("--gui")).gui shouldBe true
  }

  it should "recognise --tui alongside an open path, regardless of order" in {
    parsed(List("--tui", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      tui = true
    )
    parsed(List("notes.md", "--tui")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      tui = true
    )
  }

  it should "recognise --gui alongside --open" in {
    parsed(List("--gui", "--open", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      gui = true
    )
  }

  it should "recognise --tui, --gui, and --eco together" in {
    parsed(List("--tui", "--gui", "--eco", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      eco = true,
      tui = true,
      gui = true
    )
  }

  it should "default alpha to false" in {
    parsed(List("notes.md")).alpha shouldBe false
  }

  it should "recognise a bare --alpha flag" in {
    parsed(List("--alpha")).alpha shouldBe true
  }

  it should "recognise --alpha alongside an open path, regardless of order" in {
    parsed(List("--alpha", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      alpha = true
    )
    parsed(List("notes.md", "--alpha")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      alpha = true
    )
  }

  it should "recognise --alpha alongside --open" in {
    parsed(List("--alpha", "--open", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      alpha = true
    )
  }

  it should "recognise --tui, --gui, --eco, and --alpha together" in {
    parsed(List("--tui", "--gui", "--eco", "--alpha", "notes.md")) shouldBe LaunchOptions(
      openPaths = List(Path.of("notes.md")),
      eco = true,
      tui = true,
      gui = true,
      alpha = true
    )
  }

  "LaunchOptions.resolveTuiMode" should "force the GUI path when --gui is passed, even with no display" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(gui = true),
      env = Map.empty,
      stdoutIsTty = true
    ) shouldBe false
  }

  it should "let --gui win when both --tui and --gui are passed" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(tui = true, gui = true),
      env = Map("DISPLAY" -> ":0"),
      stdoutIsTty = true
    ) shouldBe false
  }

  it should "force the TUI path when --tui is passed, even with a display reachable" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(tui = true),
      env = Map("DISPLAY" -> ":0"),
      stdoutIsTty = false
    ) shouldBe true
  }

  it should "default to the GUI path when a display is reachable via $DISPLAY (Linux)" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map("DISPLAY" -> ":0"),
      stdoutIsTty = true,
      osName = "Linux"
    ) shouldBe false
  }

  it should "default to the GUI path when a display is reachable via $WAYLAND_DISPLAY (Linux)" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map("WAYLAND_DISPLAY" -> "wayland-0"),
      stdoutIsTty = true,
      osName = "Linux"
    ) shouldBe false
  }

  it should "default to the TUI path when no display is reachable and stdout is a real terminal (Linux)" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map.empty,
      stdoutIsTty = true,
      osName = "Linux"
    ) shouldBe true
  }

  it should "default to the GUI path when no display is reachable but stdout is not a terminal (Linux)" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map.empty,
      stdoutIsTty = false,
      osName = "Linux"
    ) shouldBe false
  }

  it should "treat blank DISPLAY/WAYLAND_DISPLAY values as unreachable (Linux)" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map("DISPLAY" -> "", "WAYLAND_DISPLAY" -> ""),
      stdoutIsTty = true,
      osName = "Linux"
    ) shouldBe true
  }

  it should "default to the GUI path on Windows regardless of X11/Wayland env vars" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map.empty,
      stdoutIsTty = true,
      osName = "Windows 11"
    ) shouldBe false
  }

  it should "default to the GUI path on macOS regardless of X11/Wayland env vars" in {
    LaunchOptions.resolveTuiMode(
      LaunchOptions(),
      env = Map.empty,
      stdoutIsTty = true,
      osName = "Mac OS X"
    ) shouldBe false
  }

  "LaunchOptions.detectTuiByDefault" should "be a pure function of env, stdout-tty-ness, and OS" in {
    LaunchOptions.detectTuiByDefault(Map.empty, stdoutIsTty = true, osName = "Linux") shouldBe true
    LaunchOptions.detectTuiByDefault(Map("DISPLAY" -> ":0"), stdoutIsTty = true, osName = "Linux") shouldBe false
    LaunchOptions.detectTuiByDefault(Map.empty, stdoutIsTty = false, osName = "Linux") shouldBe false
    LaunchOptions.detectTuiByDefault(Map.empty, stdoutIsTty = true, osName = "Windows 11") shouldBe false
  }

  it should "leave the renderer and wayland render unset when no flag is given" in {
    parsed(Nil).renderer shouldBe None
    parsed(Nil).waylandRender shouldBe None
  }

  it should "accept --renderer=<value> in both spellings of the flag" in {
    parsed(List("--renderer=skia")).renderer shouldBe Some(RenderBackendSetting.Skia)
    parsed(List("--renderer", "skia-raster")).renderer shouldBe Some(RenderBackendSetting.SkiaRaster)
    parsed(List("--renderer=auto", "notes.md")).renderer shouldBe Some(RenderBackendSetting.Auto)
  }

  it should "accept --renderer=skia-raster" in {
    parsed(List("--renderer=skia-raster")).renderer shouldBe Some(RenderBackendSetting.SkiaRaster)
  }

  it should "accept --wayland-render=<value>" in {
    parsed(List("--wayland-render=xwayland")).waylandRender shouldBe Some(WaylandRender.XWayland)
    parsed(List("--wayland-render=skia-raster")).waylandRender shouldBe Some(WaylandRender.SkiaRaster)
  }

  it should "fail fast on an invalid renderer, naming the value and the choices" in {
    val result = LaunchOptions.parse(List("--renderer=vulkan"))
    val errors = result.left.toOption.map(_.errors).getOrElse(Nil)
    errors should not be empty
    errors.mkString(" ") should (include("vulkan") and include("auto") and include("skia-raster"))
  }

  it should "reject java2d as a renderer with the message any unknown value gets" in {
    LaunchOptions.parse(List("--renderer=java2d")).left.toOption.map(_.errors) shouldBe
      Some(List("Unknown renderer 'java2d'; expected auto, skia or skia-raster."))
  }

  it should "reject java2d as a wayland render with the message any unknown value gets" in {
    LaunchOptions.parse(List("--wayland-render=java2d")).left.toOption.map(_.errors) shouldBe
      Some(List("Unknown Wayland render 'java2d'; expected skia-raster or xwayland."))
  }

  it should "fail fast on an invalid wayland render, naming the value and the choices" in {
    val result = LaunchOptions.parse(List("--wayland-render=wl"))
    val errors = result.left.toOption.map(_.errors).getOrElse(Nil)
    errors should not be empty
    errors.mkString(" ") should (include("wl") and include("skia-raster") and include("xwayland"))
  }

  it should "describe both flags in --help" in {
    val help = LaunchOptions.parse(List("--help")).left.toOption.map(_.toString).getOrElse("")
    help should (include("--renderer") and include("--wayland-render"))
  }
