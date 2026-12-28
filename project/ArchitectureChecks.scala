import sbt.*

import scala.io.Source

/** Structural checks the compiler and WartRemover cannot express.
  *
  * Both checks are ratchets rather than fixed thresholds. A baseline file records every location that exceeds the
  * target today; the check fails when a file gets worse, when a new file starts out over target, or when a baseline
  * entry has been fixed but not removed. Existing debt therefore never blocks unrelated work, while the list can only
  * shrink.
  *
  * The number itself is the arbitrary part -- the ratchet is what makes it meaningful.
  */
object ArchitectureChecks {

  /** A method longer than this is doing more than one thing. Chosen to sit just above the 98.5% of methods already
    * under 40 lines, so it catches the tail without churning healthy code.
    */
  val MaxMethodLines = 80

  /** A backstop for file sprawl. Deliberately generous: the method check is the real signal. */
  val MaxFileLines = 600

  /** One forbidden-import rule: `pkg` gates which files it applies to (a substring of the relativised path),
    * `forbidden` is what a matching file may not reference, and `mainOnly` narrows that further to `src/main` --
    * for a rule whose target is reducer/model *production* purity, a `src/test` spec driving the same
    * effect-boundary helpers to simulate the full post-reduce pipeline in test setup is not the violation the
    * rule exists to catch (#1676).
    */
  final case class ImportRule(pkg: String, forbidden: Seq[String], reason: String, mainOnly: Boolean = false)

  /** Layering rules the package structure implies but nothing enforces.
    *
    * Reducers are pure state transitions. Reaching into AWT or the layout engine from one is what
    * docs/coding-standards.md forbids and what issue #862 exists to undo; this stops it coming back.
    */
  /** The clipboard and browser reach the OS without AWT: native tools, Win32 through FFM, and OSC 52. The startup-failure
    * dialog's copy is exempt: that dialog is itself Swing, so its AWT clipboard adds no dependency (#2660 replaces it).
    */
  val AwtFreeFiles: Seq[String] =
    Seq(
      "ClipboardEventSync",
      "ClipboardFailure",
      "ClipboardStrategy",
      "ExternalClipboardTool",
      "ExternalToolClipboard",
      "InProcessClipboard",
      "Osc52Clipboard",
      "SystemClipboard",
      "SystemClipboards",
      "WindowsClipboard"
    ).map(name => s"com/serenity/input/$name.scala") ++
      Seq("ExternalBrowser", "WindowsShell").map(name => s"com/serenity/io/$name.scala")

  val ForbiddenImports: Seq[ImportRule] = Seq(
    ImportRule(
      "com/serenity/state/reducers",
      Seq(
        "java.awt",
        "com.serenity.ui.fonts",
        "com.serenity.ui.layout.LayoutEngine",
        "com.serenity.ui.renderer",
        "com.serenity.state.manager"
      ),
      "reducers must stay pure: take measured geometry as a parameter instead of reaching for AWT, the layout " +
        "engine or the effect-boundary manager -- a fully-qualified reference is still a reference (#1676)",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/state/reducers",
      Seq("cats.effect"),
      "reducers are pure transitions (#1697): emit an AppEffect for the shell to run instead of an IO"
    ),
    ImportRule(
      "com/serenity/state/models",
      Seq("java.awt.Graphics", "com.serenity.ui.renderer", "com.serenity.state.manager"),
      "state models describe data, not painting or effect-boundary orchestration",
      mainOnly = true
    ),
    // Issue #1669: the state layer and the command layer read `Runtime.capabilities`/`FrontendCapabilities`, never a
    // concrete frontend's own implementation package -- `com.serenity.ui.tui` (the TUI frontend: `TerminalShell`,
    // `TuiRuntime`, the terminal render surface) or `com.serenity.ui.terminal` (the GUI frontend's Swing window and
    // canvas -- there is no literal `ui.swing` package in this codebase, so this is that boundary's closest real
    // equivalent). `Main` is deliberately exempt: it is the one place a `Frontend` is selected and constructed, and
    // must reference both implementation packages to do so.
    ImportRule(
      "com/serenity/state",
      Seq("com.serenity.ui.tui", "com.serenity.ui.terminal"),
      "the state layer must stay frontend-agnostic (issue #1669): read Runtime.capabilities instead of reaching into " +
        "a concrete frontend's own implementation package",
      mainOnly = true
    ),
    // #1206: the manuscript model, compiler and writers are pure; reading sources, dialogs and the disk belong to the
    // shell, and the future paginator must not measure through AWT.
    ImportRule(
      "com/serenity/manuscript",
      Seq("java.awt", "org.apache.pdfbox", "org.apache.fontbox", "cats.effect", "com.serenity.state"),
      "the manuscript package is the pure export core: take sources and settings as values, and leave IO, AWT, " +
        "font parsing and the editor state to the shell",
      mainOnly = true
    ),
    // S5: the exporting package is the effectful edge of that core (font loading, later the PDF painter); it reads the
    // manuscript model but never the editor state, and never AWT, so measurement and painting stay on one font file.
    ImportRule(
      "com/serenity/exporting/",
      Seq("java.awt", "com.serenity.state"),
      "the exporting package measures and paints from the bundled font files through FontBox/PDFBox: no AWT, and the " +
        "editor state reaches it only as values",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/command",
      Seq("com.serenity.ui.tui", "com.serenity.ui.terminal"),
      "the command layer must stay frontend-agnostic (issue #1669): read FrontendCapabilities instead of reaching " +
        "into a concrete frontend's own implementation package",
      mainOnly = true
    ),
    // #2380: the renderer paints into a RenderTarget and the host seam hands the application a window by capability;
    // a Swing component is the Swing window's own business, so a second window system (SDL3) can plug in beside it.
    ImportRule(
      "com/serenity/ui/renderer",
      Seq("javax.swing", "java.awt", "com.serenity.ui.terminal"),
      "the renderer paints into a RenderTarget and reads its size and scale from it (#2380): a Swing component " +
        "belongs to the Swing window in ui.terminal, and its frames, colours and rects are FrameImage, RenderColor " +
        "and PixelRect (#2660)",
      mainOnly = true
    ),
    // #2660: Skia paints into a FrameImage; only the Swing window that shows one makes an AWT image of it.
    ImportRule(
      "com/serenity/ui/skia",
      Seq("java.awt.image", "javax.imageio"),
      "Skia's frames are FrameImage values (#2660): the Swing window in ui.terminal wraps one to show it",
      mainOnly = true
    ),
    // R3 (#2522): the server host runs in a process of its own, with no editor in it. Its pure core reads and writes
    // values; the editor's state, windows and configuration are what a host must never need to load.
    ImportRule(
      "com/serenity/host",
      Seq(
        "java.awt",
        "javax.swing",
        "com.serenity.state",
        "com.serenity.ui",
        "com.serenity.app",
        "com.serenity.config",
        "com.serenity.command",
        "com.serenity.session",
        "com.serenity.document",
        "com.serenity.frontend"
      ),
      "the server host is a headless process (#2522 R3): it must not load the editor, a window or its configuration",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/facts",
      Seq(
        "com.serenity.state",
        "com.serenity.ui",
        "com.serenity.config",
        "com.serenity.command",
        "com.serenity.app",
        "com.serenity.session",
        "com.serenity.document",
        "com.serenity.frontend",
        "com.serenity.lsp"
      ),
      "the fact store sits low and knows no languages (#2531 R2): producers are handed to it, it reaches for nothing",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/ui/host",
      Seq("javax.swing", "java.awt.Component", "java.awt.Window", "java.awt.Frame", "java.awt.Toolkit", "ui.terminal"),
      "the window-host seam names capabilities, not a window system (#2380): its Swing implementation lives in " +
        "ui.terminal",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/frontend",
      Seq("java.awt", "javax.swing"),
      "a frontend is described without its window system (#2660): what needs the window comes through " +
        "ui.host.WindowHost",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/diagnostics",
      Seq("java.awt", "javax.swing"),
      "diagnostics also run in a terminal launch (#2660): the window host supplies what only its window system can say",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/ui/benchmark",
      Seq("java.awt", "javax.swing", "com.serenity.ui.terminal"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/RendererTrial",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/RendererWorkload",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/TrialHost",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/TrialWindowSize",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/InAppTrialWindow",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    ImportRule(
      "com/serenity/app/PixelClock",
      Seq("java.awt", "javax.swing"),
      "the trial and benchmark tools drive whichever window host is measured (#2660 J): the Swing window's driver, " +
        "screen reader and benchmark windows live in ui.terminal, behind TrialHost and BenchmarkWindows",
      mainOnly = true
    ),
    // #2660 PR 5: Markdown is previewed in a docked panel of the editor's own cells, in the GUI and the terminal alike.
    ImportRule(
      "com/serenity/markdown",
      Seq("java.awt", "javax.swing", "javax.imageio", "org.xhtmlrenderer"),
      "the Markdown preview is rows of text in a docked panel: it draws no image, opens no window and loads no AWT",
      mainOnly = true
    )
  ) ++ AwtFreeFiles.map(file =>
    ImportRule(
      file,
      Seq("java.awt"),
      "the clipboard and browser reach the OS without AWT; use SystemClipboards or ExternalBrowser",
      mainOnly = true
    )
  ) ++ RenderColorOnlyPackages.map(pkg =>
    // #2660: a colour outside the Swing window is a RenderColor; `ui.terminal.AwtColours` converts at a Swing call.
    ImportRule(
      pkg,
      Seq("java.awt.Color"),
      "colours here are RenderColor values (#2660): ui.terminal.AwtColours converts one where a Swing API needs it",
      mainOnly = true
    )
  )

  private lazy val RenderColorOnlyPackages: Seq[String] =
    Seq(
      "com/serenity/config",
      "com/serenity/session",
      "com/serenity/ui/color",
      "com/serenity/ui/theme",
      "com/serenity/ui/tui"
    )

  /** #1911: the files that decide an event on the state dispatcher do no I/O. Disk work goes to a lane job in a file of
    * its own and comes back as an `EffectResult`, so a key never waits behind a read or a write.
    */
  val DispatcherPathFiles: Seq[String] = Seq(
    "main/scala/com/serenity/state/manager/StateManagerEventPipeline.scala",
    "main/scala/com/serenity/state/manager/EventPipelineTransitions.scala"
  )

  val DispatcherBlockingCalls: Seq[String] = Seq("IO.blocking", "IO.interruptible", "Files.", "FileUtils.")

  val DispatcherBlockingReason: String =
    "the dispatcher path does no I/O (#1911): hand disk work to a lane job and take its answer as an EffectResult"

  /** Blocking/synchronous escape hatches out of `IO` that #1434 removed from src/main. Test code legitimately
    * calls these to drive `IO` synchronously in specs, so this is scoped to `main/` only -- the same split
    * `Test / scalacOptions ~= (_.filterNot(...))` already draws in build.sbt for WartRemover.
    *
    * `.unsafeRunAndForget` is deliberately not listed: it is asynchronous (fire-and-forget via a `Dispatcher`,
    * as in AppRuntime and TerminalShell) rather than the blocking anti-pattern #1434 was about.
    */
  val ForbiddenCalls: Seq[(String, Seq[String], String)] = Seq(
    (
      "main/",
      Seq(".unsafeRunSync", ".unsafeRunTimed"),
      "runs an IO synchronously outside the Cats Effect runtime (#1434) -- use IOApp, a Resource/Dispatcher " +
        "boundary, or push the IO to the edge instead"
    )
  ) ++ DispatcherPathFiles.map(file => (file, DispatcherBlockingCalls, DispatcherBlockingReason))

  /** State ownership (#1697): only the dispatcher/ModelCommit layer holds the model `Ref`. Capabilities read state
    * through an `IO[AppState]` and write it only through `ModelCommit`'s validated commits, so a raw `Ref` -- or a
    * `Ref.lens` view of one -- anywhere else is a write path that can skip validation.
    *
    * `StateManager` allocates the model ref and `StateManagerRuntime` carries it to `StateManagerOperationBoundary`,
    * which owns the dispatcher and builds the one `ModelCommit` over it.
    */
  val StateOwnership: Seq[(scala.util.matching.Regex, Set[String], String)] = Seq(
    (
      """Ref(?:\.lens|\.of)?\[\s*(?:cats\.effect\.)?IO\s*,\s*(?:Model\s*,\s*)?AppState\s*\]""".r,
      Set(
        "main/scala/com/serenity/state/manager/ModelCommit.scala",
        "main/scala/com/serenity/state/manager/StateManagerDispatcher.scala"
      ),
      "Ref[IO, AppState] outside the dispatcher/ModelCommit layer -- read an IO[AppState], write through ModelCommit"
    ),
    (
      """Ref(?:\.of)?\[\s*(?:cats\.effect\.)?IO\s*,\s*Model\s*\]""".r,
      Set(
        "main/scala/com/serenity/state/manager/ModelCommit.scala",
        "main/scala/com/serenity/state/manager/StateManagerDispatcher.scala",
        "main/scala/com/serenity/state/manager/StateManagerOperationBoundary.scala",
        "main/scala/com/serenity/state/manager/StateManagerRuntime.scala",
        "main/scala/com/serenity/state/manager/StateManager.scala"
      ),
      "Ref[IO, Model] outside the dispatcher/ModelCommit layer -- take a ModelCommit instead"
    )
  )

  /** #1935: a document's `content` changes only through `Document.withContent` (directly, or through `Buffer`'s
    * edit helpers), which advances `contentVersion` -- the stamp `Buffer.richTextInSync` and the debounced outline
    * re-parse trust instead of re-comparing text. A `document.copy(content = ...)` skips that bump, so it is refused in
    * `src/main` outside the file that defines the sanctioned path. Matched over the whole file rather than per line,
    * since a formatted `copy(` often puts `content =` on a later line.
    */
  val DocumentContentOwner: String = "main/scala/com/serenity/state/models/Buffer.scala"

  private val DocumentCopy = """\bdocument\s*\.\s*copy\s*\(""".r
  private val ContentArgument = """(^|[(,\s])content\s*=(?!=)""".r

  /** The text between the `(` that ends at `start` and its matching `)`. */
  private def balancedArguments(text: String, start: Int): String = {
    var depth = 1
    var i = start
    while (i < text.length && depth > 0) {
      text.charAt(i) match {
        case '(' => depth += 1
        case ')' => depth -= 1
        case _   => ()
      }
      i += 1
    }
    text.substring(start, math.max(start, i - 1))
  }

  private def documentContentViolations(path: String, lines: Vector[String]): Seq[Violation] =
    if (!path.startsWith("main/") || path == DocumentContentOwner) Nil
    else {
      val text = lines.map { line =>
        val trimmed = line.trim
        if (trimmed.startsWith("//") || trimmed.startsWith("*") || trimmed.startsWith("/*")) "" else line
      }.mkString("\n")
      DocumentCopy.findAllMatchIn(text).toSeq.flatMap { found =>
        if (ContentArgument.findFirstIn(balancedArguments(text, found.end)).isEmpty) Nil
        else {
          val line = text.substring(0, found.start).count(_ == '\n') + 1
          Seq(
            Violation(
              path,
              s"document content assigned at line $line: use Document.withContent so contentVersion advances (#1935)",
              1
            )
          )
        }
      }
    }

  /** #1690: a raw C0 control byte (NUL, ESC, ...) in a source file is invisible in review and breaks diffs, greps and
    * some editors. Tab is the one allowed; line breaks never reach a line. Write the byte as an escape instead.
    */
  private def controlByteViolations(path: String, lines: Vector[String]): Seq[Violation] =
    lines.zipWithIndex.flatMap { case (line, index) =>
      val bytes = line.filter(c => c < ' ' && c != '\t')
      bytes.headOption.map { first =>
        Violation(
          path,
          f"raw control byte 0x${first.toInt}%02X at line ${index + 1}: write it as a unicode escape (#1690)",
          bytes.length
        )
      }
    }

  final case class Violation(path: String, detail: String, measured: Int) {
    def key: String = s"$path\t$detail"
    def render: String = s"$key\t$measured"
  }

  private val MethodStart =
    """^(\s*)((?:override|private|protected|final|inline|transparent|implicit)\s+|\[[^\]]*\]\s+)*def\s+(\w+)""".r

  private def readLines(file: File): Vector[String] = {
    val source = Source.fromFile(file, "UTF-8")
    try source.getLines().toVector
    finally source.close()
  }

  private def scalaFiles(base: File): Seq[File] =
    (base ** "*.scala").get().sortBy(_.getPath)

  private def relativise(base: File, file: File): String =
    base.toPath.relativize(file.toPath).toString.replace('\\', '/')

  /** Lines from `start` until indentation returns to `indent` or shallower, ignoring blanks and comments. */
  private def bodyLength(lines: Vector[String], start: Int, indent: Int): Int = {
    var end = lines.length
    var i = start + 1
    var found = false
    while (i < lines.length && !found) {
      val line = lines(i)
      val trimmed = line.trim
      if (trimmed.nonEmpty && !trimmed.startsWith("//")) {
        val current = line.indexWhere(!_.isWhitespace)
        if (current <= indent) { end = i; found = true }
      }
      i += 1
    }
    end - start
  }

  private def methodViolations(path: String, lines: Vector[String]): Seq[Violation] =
    lines.zipWithIndex.collect {
      case (line, index) if MethodStart.findPrefixMatchOf(line).isDefined =>
        val indent = line.indexWhere(!_.isWhitespace)
        val name = MethodStart.findPrefixMatchOf(line).map(_.group(3)).getOrElse("?")
        (index, indent, name)
    }.flatMap { case (index, indent, name) =>
      val length = bodyLength(lines, index, indent)
      if (length > MaxMethodLines) Some(Violation(path, s"method $name", length)) else None
    }

  /** Matches a forbidden package/class anywhere in a non-comment line, not only on an `import` line -- a
    * fully-qualified reference (`com.serenity.state.manager.EditorGeometryProducer.forPane(...)`) reaches the
    * same forbidden code an `import` would, and evades a check that only looks at `import` lines (#1676). Doc
    * comments that merely mention a forbidden package by name (as this file's own header does) are excluded the
    * same way [[callViolations]] already excludes them.
    */
  private def importViolations(path: String, lines: Vector[String]): Seq[Violation] =
    ForbiddenImports.flatMap { rule =>
      if (!path.contains(rule.pkg) || (rule.mainOnly && !path.startsWith("main/"))) Nil
      else
        lines.zipWithIndex.collect {
          case (line, index)
              if !line.trim.startsWith("//") && !line.trim.startsWith("*") &&
                rule.forbidden.exists(f => line.contains(f)) =>
            Violation(path, s"forbidden reference at line ${index + 1}: ${rule.reason}", 1)
        }
    }

  private def callViolations(path: String, lines: Vector[String]): Seq[Violation] =
    ForbiddenCalls.flatMap { case (scope, forbidden, reason) =>
      if (!path.contains(scope)) Nil
      else
        lines.zipWithIndex.collect {
          case (line, index)
              if !line.trim.startsWith("*") && !line.trim.startsWith("//") &&
                forbidden.exists(f => line.contains(f)) =>
            Violation(path, s"forbidden call at line ${index + 1}: $reason", 1)
        }
    }

  private def stateOwnershipViolations(path: String, lines: Vector[String]): Seq[Violation] =
    if (!path.startsWith("main/")) Nil
    else
      StateOwnership.flatMap { case (pattern, allowed, reason) =>
        if (allowed.contains(path)) Nil
        else
          lines.zipWithIndex.collect {
            case (line, index)
                if !line.trim.startsWith("*") && !line.trim.startsWith("//") &&
                  pattern.findFirstIn(line).isDefined =>
              Violation(path, s"state ownership at line ${index + 1}: $reason", 1)
          }
      }

  /** #2508: every external process starts through the process service, which owns the launch, the stop, the tree kill
    * and the live list. The one file allowed to name the JDK's, fs2's or Scala's process API is the service's launcher.
    *
    * The tokens are deliberately narrow: `.exec(` alone would catch fs2's `Stream.exec`, and `ProcessHandle` would
    * catch the repo's own trait of that name. `main/` only, as the other call rules are: specs start child JVMs.
    */
  val ProcessLauncherFile: String = "main/scala/com/serenity/process/ProcessLauncher.scala"

  val ProcessTokens: Seq[String] =
    Seq("ProcessBuilder", "Runtime.getRuntime.exec", "getRuntime().exec", "sys.process")

  /** One violation per file and token, measured in the lines that hit, so a line shift is not a new violation. */
  private def processOwnershipViolations(path: String, lines: Vector[String]): Seq[Violation] =
    if (!path.startsWith("main/") || path == ProcessLauncherFile) Nil
    else {
      val code = lines.filterNot(line => line.trim.startsWith("//") || line.trim.startsWith("*"))
      ProcessTokens.flatMap { token =>
        val hits = code.count(_.contains(token))
        if (hits == 0) None
        else Some(Violation(path, s"process ownership: `$token` outside the process service (#2508)", hits))
      }
    }

  /** #3133: a spec owns a `Resource` only through `ReleasesStateManagers`, which releases what a test allocated once
    * the test ends, failing or not. An `.allocated` anywhere else in `test/` is a resource nothing is bound to release:
    * a state manager left holding its effect lanes and their fibers for the rest of the run.
    */
  val ResourceOwnerFile: String = "test/scala/com/serenity/testkit/ReleasesStateManagers.scala"

  val ResourceAllocationAllowed: Map[String, String] = Map(
    "test/scala/com/serenity/ui/renderer/PaintExecutionContextSpec.scala" ->
      "releases the executor itself, at once, because the release is what it observes",
    "test/scala/com/serenity/lsp/LspConnectionHungServerSpec.scala" ->
      "releases the connection itself and times the release, which is what it bounds",
    "test/scala/com/serenity/lsp/LspConnectionRealSocketIntegrationSpec.scala" ->
      "releases the connection itself once the server has seen its first request"
  )

  private val ResourceAllocation = """\.allocated(?:Case)?\b""".r

  private def resourceOwnershipViolations(path: String, lines: Vector[String]): Seq[Violation] =
    if (!path.startsWith("test/") || path == ResourceOwnerFile || ResourceAllocationAllowed.contains(path)) Nil
    else {
      val hits = lines.count { line =>
        val text = line.trim
        !text.startsWith("//") && !text.startsWith("*") && ResourceAllocation.findFirstIn(line).isDefined
      }
      if (hits == 0) Nil
      else Seq(Violation(path, "resource ownership: `.allocated` outside ReleasesStateManagers (#3133)", hits))
    }

  /** The process service is a leaf: it may be used from anywhere, so it must not depend on the code that uses it. */
  private def processLeafViolations(path: String, lines: Vector[String]): Seq[Violation] =
    if (!path.startsWith("main/scala/com/serenity/process/")) Nil
    else {
      val hits = lines.count { line =>
        val text = line.trim
        text.startsWith("import com.serenity.") && !text.startsWith("import com.serenity.process")
      }
      if (hits == 0) Nil
      else Seq(Violation(path, "process service depends on other Serenity packages (#2508)", hits))
    }

  /** Declarations that can never move out of an object, each with the reason. Kept apart from the baseline: the
    * baseline only shrinks as code is fixed, while an entry here is removed by a redesign, argued in
    * docs/allowlist-review.md. An entry that no longer matches a declaration fails [[check]], so this list cannot rot.
    */
  val PurityAllowlist: Seq[PurityChecks.Allowed] = Seq(
    PurityChecks.Allowed(
      "main/scala/com/serenity/text/TextCounts.scala",
      "TextCounts.threadLocalWords",
      "A `BreakIterator` is neither thread-safe nor cheap to build, so each thread keeps one as scratch; thread-confined, never shared, and the answers are pure in the text. Kept by owner decision (#2350): a fresh iterator per `TextCounts.of` made `text.counts.rope_build` allocate 5.9x (867 KB to 5.13 MB, time +7%) and `rope_edit` 13x (9.7 KB to 125 KB, time +15%). The only caller path is `Rope`'s parameterless `lazy val textSummary`, so a scratch would need the whole rope API (docs/allowlist-review.md, L4)."
    ),
    PurityChecks.Allowed(
      "main/scala/com/serenity/text/TextCounts.scala",
      "TextCounts.threadLocalCharacters",
      "Thread-confined `BreakIterator` scratch, the character-instance twin of `threadLocalWords`; kept with it by owner decision (#2350), same measurements (docs/allowlist-review.md, L5)."
    ),
    PurityChecks.Allowed(
      "main/scala/com/serenity/text/TextEditing.scala",
      "TextEditing.threadLocalBreakIterator",
      "Thread-confined `BreakIterator` scratch plus the identity of the text last set on it, which spares each boundary question a `setText`. Kept by owner decision (#2350): with no caching, `text.boundary.word_motion` was 2.45x slower, `grapheme_motion` 4.98x, `keystroke_after_edit` 1.97x, and `find_whole_word` 1.26x with 12x the allocation, and about 16 files on the reducer path have no natural owner for a scratch (docs/allowlist-review.md, L1)."
    ),
    PurityChecks.Allowed(
      "main/scala/com/serenity/text/TextEditing.scala",
      "TextEditing.threadLocalWordBreakIterator",
      "The word-boundary twin of `threadLocalBreakIterator`, kept separate so word motion's grapheme questions do not evict its text; kept with it by owner decision (#2350), same measurements (docs/allowlist-review.md, L2)."
    ),
    PurityChecks.Allowed(
      "main/scala/com/serenity/rope/RopeCharacterSource.scala",
      "RopeCharacterSource.lastUsed",
      "Per-thread memo of the last adapter made for a rope. Its identity is the anchor the thread's `BreakIterator` cache compares, so it must live and die with those thread-locals; kept with them by owner decision (#2350), same measurements (docs/allowlist-review.md, L3)."
    )
  )

  private def purityViolations(parsed: Seq[PurityChecks.Parsed]): Seq[Violation] = {
    val index = PurityChecks.index(parsed)
    parsed.flatMap(file => PurityChecks.mutableDeclarations(file) ++ PurityChecks.statefulInstances(file, index))
  }

  /** Every violation, allowlisted purity declarations included. */
  private def collectAll(base: File): Seq[Violation] = {
    val files = scalaFiles(base).map(file => (relativise(base, file), readLines(file)))
    val structural = files.flatMap { case (path, lines) =>
      val fileViolation =
        if (lines.length > MaxFileLines) Seq(Violation(path, "file length", lines.length)) else Nil
      fileViolation ++ methodViolations(path, lines) ++ importViolations(path, lines) ++ callViolations(path, lines) ++
        stateOwnershipViolations(path, lines) ++ documentContentViolations(path, lines) ++
        processOwnershipViolations(path, lines) ++ processLeafViolations(path, lines) ++
        resourceOwnershipViolations(path, lines) ++
        controlByteViolations(path, lines)
    }
    structural ++ purityViolations(files.map { case (path, lines) => PurityChecks.parse(path, lines) })
  }

  def collect(base: File): Seq[Violation] =
    collectAll(base).filterNot(PurityChecks.allowlisted(PurityAllowlist, _))

  def readBaseline(file: File): Map[String, Int] =
    if (!file.exists()) Map.empty
    else
      readLines(file)
        .filter(line => line.trim.nonEmpty && !line.trim.startsWith("#"))
        .flatMap { line =>
          line.split('\t') match {
            case Array(path, detail, measured) => Some(s"$path\t$detail" -> measured.trim.toInt)
            case _                             => None
          }
        }
        .toMap

  def writeBaseline(file: File, violations: Seq[Violation]): Unit = {
    val header =
      Seq(
        "# Architecture-check baseline. Generated by `sbt writeArchitectureBaseline`.",
        s"# Targets: method <= $MaxMethodLines lines, file <= $MaxFileLines lines, no forbidden imports or calls.",
        "# This list may shrink, never grow. Removing an entry is the point.",
        "# Growth must be justified: CI fails a PR that grows this file's entry count or total measured",
        "# lines/hits unless the same diff adds a '# paydown: <why, issue link>' comment line (see #1413).",
        "# Columns: path <TAB> detail <TAB> measured"
      )
    // The header above documents the paydown-comment rule, but the check itself isn't done here: the
    // requirement that baseline growth carry a "# paydown: <why, issue link>" line is enforced by the
    // "Require justification for baseline growth" step in .github/workflows/ci.yml.
    IO.write(file, (header ++ violations.map(_.render)).mkString("", "\n", "\n"))
  }

  def check(base: File, baselineFile: File): Option[String] = {
    val baseline = readBaseline(baselineFile)
    val everything = collectAll(base)
    val current = everything.filterNot(PurityChecks.allowlisted(PurityAllowlist, _))
    val stale = PurityChecks.staleAllowlist(PurityAllowlist, everything)
    val currentByKey = current.map(v => v.key -> v.measured).toMap

    val added = current.filterNot(v => baseline.contains(v.key))
    val worsened = current.filter(v => baseline.get(v.key).exists(_ < v.measured))
    val fixed = baseline.keySet.diff(currentByKey.keySet)

    val problems =
      (if (added.isEmpty) Nil
       else
         Seq(
           s"${added.size} new violation(s) -- keep new code under target:",
           added.map(v => s"  ${v.path}  ${v.detail}  ${v.measured}").mkString("\n")
         )) ++
        (if (worsened.isEmpty) Nil
         else
           Seq(
             s"${worsened.size} existing violation(s) got worse:",
             worsened
               .map(v => s"  ${v.path}  ${v.detail}  ${baseline(v.key)} -> ${v.measured}")
               .mkString("\n")
           )) ++
        (if (fixed.isEmpty) Nil
         else
           Seq(
             s"${fixed.size} baseline entr(y/ies) no longer apply -- run `sbt writeArchitectureBaseline` to bank the win:",
             fixed.toSeq.sorted.map(key => s"  ${key.replace('\t', ' ')}").mkString("\n")
           ))

    val staleProblems =
      if (stale.isEmpty) Nil
      else
        Seq(
          s"${stale.size} allowlist entr(y/ies) no longer match a declaration -- remove from PurityAllowlist:",
          stale.map(a => s"  ${a.path}  ${a.declaration}").mkString("\n")
        )

    val all = problems ++ staleProblems
    if (all.isEmpty) None else Some(all.mkString("\n"))
  }

  /** Regression guard for the checks themselves (#1676): a reducer that reaches a forbidden package through a
    * fully-qualified reference rather than an `import` line must still be caught, a plain `import` violation must
    * still be caught (widening the match can't be allowed to narrow it), and a comment that merely mentions a
    * forbidden package must not be. Plain `require` assertions rather than a test framework -- `project/` sources
    * have no test dependency of their own -- run from the `architectureChecksSelfTest` sbt task, which
    * `architectureCheck` depends on, so CI fails immediately if `importViolations`'s matching is ever narrowed back.
    */
  private def resourceOwnershipSelfTest(): Unit = {
    val spec = "test/scala/com/serenity/SampleSpec.scala"
    def caught(description: String, path: String, line: String, expected: Boolean): Unit = {
      val found = resourceOwnershipViolations(path, Vector(line)).nonEmpty
      require(
        found == expected,
        s"ArchitectureChecks self-test failed ($description): expected `.allocated` to be " +
          s"${if (expected) "caught" else "ignored"}"
      )
    }
    caught("a spec allocating a resource", spec, "    val (manager, release) = resource.allocated.unsafeRunSync()", true)
    caught("a spec allocating with its outcome", spec, "    resource.allocatedCase.flatMap(_._2(ExitCase.Succeeded))", true)
    caught("the owner trait", ResourceOwnerFile, "    resource.allocated.flatMap(register)", false)
    caught("a field that only starts with the word", spec, "    allocations.map(_.allocatedWidth)", false)
    caught("main code, which other rules govern", "main/scala/com/serenity/Sample.scala", "  lanes.allocated", false)
    require(
      !ResourceAllocationAllowed.keys.exists(_.endsWith("PerfAllocation.scala")),
      "ArchitectureChecks self-test failed: the perf builders own their managers now (#3150), so PerfAllocation keeps no allowance"
    )
  }

  def selfTest(): Unit = {
    PurityChecks.selfTest()
    resourceOwnershipSelfTest()
    def check(
        description: String,
        lines: Vector[String],
        expectCaught: Boolean,
        path: String = "main/scala/com/serenity/state/reducers/Sample.scala"
    ): Unit = {
      val violations = importViolations(path, lines)
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected a forbidden reference to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    check(
      "fully-qualified state.manager call outside an import line",
      Vector(
        "package com.serenity.state.reducers",
        "object Sample:",
        "  def x(state: Int) = com.serenity.state.manager.EditorGeometryProducer.forPane(state, 0)"
      ),
      expectCaught = true
    )

    check(
      "fully-qualified java.awt reference outside an import line",
      Vector(
        "package com.serenity.state.reducers",
        "object Sample:",
        "  def color: java.awt.Color = java.awt.Color.RED"
      ),
      expectCaught = true
    )

    check(
      "an ordinary forbidden import line",
      Vector(
        "package com.serenity.state.reducers",
        "import com.serenity.ui.fonts.FontLoader"
      ),
      expectCaught = true
    )

    check(
      "a comment that only mentions a forbidden package by name",
      Vector(
        "package com.serenity.state.reducers",
        "// see com.serenity.state.manager.EditorGeometryProducer for why this stays at the effect boundary"
      ),
      expectCaught = false
    )

    check(
      "a test spec driving the effect-boundary manager to simulate the full post-reduce pipeline",
      Vector(
        "package com.serenity.state.reducers",
        "import com.serenity.state.manager.CursorViewport"
      ),
      expectCaught = false,
      path = "test/scala/com/serenity/state/reducers/SampleSpec.scala"
    )

    check(
      "a test spec driving another effect-boundary helper (ui.fonts) from the same main-only rule",
      Vector(
        "package com.serenity.state.reducers",
        "import com.serenity.ui.fonts.FontLoader"
      ),
      expectCaught = false,
      path = "test/scala/com/serenity/state/reducers/SampleSpec.scala"
    )

    check(
      "production code still catches an ordinary forbidden import (java.awt) under the main-only scoping",
      Vector(
        "package com.serenity.state.reducers",
        "import com.serenity.ui.fonts.FontLoader"
      ),
      expectCaught = true
    )

    check(
      "an AWT image read back into the Markdown preview",
      Vector(
        "package com.serenity.markdown",
        "import java.awt.image.BufferedImage"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/markdown/Sample.scala"
    )

    check(
      "a Swing component named from the renderer",
      Vector(
        "package com.serenity.ui.renderer",
        "  def scaleOf(canvas: javax.swing.JPanel): Double = 1.0"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/renderer/Sample.scala"
    )

    check(
      "the Swing window's package named from the renderer, which would bring in the AWT that package may name",
      Vector(
        "package com.serenity.ui.renderer",
        "import com.serenity.ui.terminal.SwingPresentationSite"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/renderer/Sample.scala"
    )

    check(
      "the Swing window's package named from the benchmark tools",
      Vector(
        "package com.serenity.ui.benchmark",
        "import com.serenity.ui.terminal.SwingWindow"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/benchmark/Sample.scala"
    )

    check(
      "an AWT colour or rect named from the renderer, whose seam carries RenderColor and PixelRect",
      Vector(
        "package com.serenity.ui.renderer",
        "import java.awt.Rectangle",
        "  def tint: java.awt.Color = java.awt.Color.RED"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/renderer/Sample.scala"
    )

    check(
      "an AWT image as the renderer's frame",
      Vector(
        "package com.serenity.ui.renderer",
        "import java.awt.image.BufferedImage"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/renderer/Sample.scala"
    )

    check(
      "an AWT image as the frame Skia paints into",
      Vector(
        "package com.serenity.ui.skia",
        "import java.awt.image.{BufferedImage, DataBufferInt}"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/skia/Sample.scala"
    )

    check(
      "the AWT component Skia's layer is hosted in",
      Vector(
        "package com.serenity.ui.skia",
        "import java.awt.{Cursor, Rectangle}"
      ),
      expectCaught = false,
      path = "main/scala/com/serenity/ui/skia/SkiaLayerHost.scala"
    )

    check(
      "a window-system class named from the host seam",
      Vector(
        "package com.serenity.ui.host",
        "import java.awt.Frame"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/host/Sample.scala"
    )

    check(
      "a java.awt.Color in the terminal cell model",
      Vector(
        "package com.serenity.ui.tui",
        "import java.awt.Color"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/tui/Sample.scala"
    )

    check(
      "a config colour spelled as a fully-qualified java.awt.Color",
      Vector(
        "package com.serenity.config",
        "  foreground: Option[java.awt.Color] = None"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/config/Sample.scala"
    )

    check(
      "AWT names other than Color in ui.tui, which the colour rule does not reach",
      Vector(
        "package com.serenity.ui.tui",
        "import java.awt.event.{WindowAdapter, WindowEvent}",
        "import java.awt.image.BufferedImage",
        "import java.awt.{BorderLayout, Dimension, Graphics}"
      ),
      expectCaught = false,
      path = "main/scala/com/serenity/ui/tui/Sample.scala"
    )

    check(
      "an AWT conversion on the neutral colour type itself",
      Vector(
        "package com.serenity.ui.color",
        "  def fromAwt(color: java.awt.Color): RenderColor = color.getRGB"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/ui/color/Sample.scala"
    )

    check(
      "the Swing event thread named from the frontend descriptor",
      Vector(
        "package com.serenity.frontend",
        "  val eventThread = Some(task => javax.swing.SwingUtilities.invokeLater(task))"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/frontend/Sample.scala"
    )

    check(
      "AWT windows read from the shared diagnostics",
      Vector(
        "package com.serenity.diagnostics",
        "import java.awt.{Toolkit, Window}"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/diagnostics/Sample.scala"
    )

    check(
      "the AWT clipboard in a clipboard file",
      Vector("package com.serenity.input", "import java.awt.Toolkit"),
      expectCaught = true,
      path = "main/scala/com/serenity/input/SystemClipboard.scala"
    )

    check(
      "AWT data classes in the host seam, which the renderer is built on",
      Vector(
        "package com.serenity.ui.host",
        "import java.awt.Rectangle",
        "import java.awt.image.BufferedImage"
      ),
      expectCaught = false,
      path = "main/scala/com/serenity/ui/host/Sample.scala"
    )

    def checkDispatcherPath(description: String, line: String, path: String, expectCaught: Boolean): Unit = {
      val violations = callViolations(path, Vector(line))
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected a blocking call to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    checkDispatcherPath(
      "a blocking effect in the event pipeline",
      "    cats.effect.IO.blocking(readIndex())",
      DispatcherPathFiles.head,
      expectCaught = true
    )

    checkDispatcherPath(
      "a java.nio Files call in the event pipeline",
      "    val present = Files.exists(path)",
      DispatcherPathFiles.head,
      expectCaught = true
    )

    checkDispatcherPath(
      "a blocking effect in a lane job's own file",
      "    IO.blocking(readIndex())",
      "main/scala/com/serenity/state/manager/CommandRunnerOpening.scala",
      expectCaught = false
    )

    def checkMutability(
        description: String,
        lines: Vector[String],
        expectCaught: Boolean,
        path: String = "main/scala/com/serenity/ui/renderer/Sample.scala"
    ): Unit = {
      val violations = PurityChecks.mutableDeclarations(PurityChecks.parse(path, lines))
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected forbidden mutable state to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    checkMutability(
      "an AtomicReference field held directly by a top-level object",
      Vector(
        "package com.serenity.ui.renderer",
        "object Sample:",
        "  private val cache = new java.util.concurrent.atomic.AtomicReference[Int](0)"
      ),
      expectCaught = true
    )

    checkMutability(
      "a synchronized block that initialises a field held directly by a top-level object",
      Vector(
        "package com.serenity.ui.renderer",
        "object Sample:",
        "  private val lock = new Object",
        "  private val guarded = lock.synchronized { 1 }"
      ),
      expectCaught = true
    )

    checkMutability(
      "a legitimate instance-owned mutable field inside a class nested in an object",
      Vector(
        "package com.serenity.ui.renderer",
        "object Sample:",
        "  final private class Cache:",
        "    private val ref = new java.util.concurrent.atomic.AtomicReference[Int](0)"
      ),
      expectCaught = false
    )

    checkMutability(
      "a line comment that only mentions AtomicReference by name",
      Vector(
        "package com.serenity.ui.renderer",
        "object Sample:",
        "  // conceptually similar to an AtomicReference-based CAS loop, but isn't one",
        "  private val x = 1"
      ),
      expectCaught = false
    )

    checkMutability(
      "a doc-comment opening line mentioning AtomicReference by name",
      Vector(
        "package com.serenity.ui.renderer",
        "/** Bounded, `AtomicReference`-backed cache (kept only in this comment). */",
        "object Sample:",
        "  private val x = 1"
      ),
      expectCaught = false
    )

    checkMutability(
      "state/models forbids the four patterns regardless of object/class",
      Vector(
        "package com.serenity.state.models",
        "final case class Sample(",
        "  private val cache: java.util.concurrent.atomic.AtomicReference[Int]",
        ")"
      ),
      expectCaught = true,
      path = "main/scala/com/serenity/state/models/Sample.scala"
    )

    checkMutability(
      "the top-level-object rule is scoped to src/main, not test sources",
      Vector(
        "package com.serenity.ui.renderer",
        "object Sample:",
        "  private val cache = new java.util.concurrent.atomic.AtomicReference[Int](0)"
      ),
      expectCaught = false,
      path = "test/scala/com/serenity/ui/renderer/SampleSpec.scala"
    )

    def checkDocumentContent(
        description: String,
        lines: Vector[String],
        expectCaught: Boolean,
        path: String = "main/scala/com/serenity/state/reducers/Sample.scala"
    ): Unit = {
      val violations = documentContentViolations(path, lines)
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected a document content assignment to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    checkDocumentContent(
      "a document copy that sets content on one line",
      Vector("  val next = buffer.document.copy(content = edited, isDirty = true)"),
      expectCaught = true
    )

    checkDocumentContent(
      "a document copy that sets content on a later line",
      Vector("  val next = buffer.document.copy(", "    isDirty = true,", "    content = edited", "  )"),
      expectCaught = true
    )

    checkDocumentContent(
      "a document copy that leaves content alone",
      Vector("  val next = buffer.document.copy(language = language(content == other))"),
      expectCaught = false
    )

    checkDocumentContent(
      "a surface copy whose own field is called content",
      Vector("  val next = surface.copy(content = kept)"),
      expectCaught = false
    )

    checkDocumentContent(
      "the file that defines the sanctioned path",
      Vector("  def withContent(newContent: Rope): Document = document.copy(content = newContent)"),
      expectCaught = false,
      path = DocumentContentOwner
    )

    checkDocumentContent(
      "a test fixture building a buffer with some text",
      Vector("  val fixture = buffer.document.copy(content = Rope(text))"),
      expectCaught = false,
      path = "test/scala/com/serenity/state/reducers/SampleSpec.scala"
    )

    def checkProcess(
        description: String,
        lines: Vector[String],
        expectCaught: Boolean,
        path: String = "main/scala/com/serenity/lsp/client/Sample.scala"
    ): Unit = {
      val violations = processOwnershipViolations(path, lines)
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected a process start to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    checkProcess(
      "a new ProcessBuilder in a main file",
      Vector("  val process = new ProcessBuilder(command*).start()"),
      expectCaught = true
    )

    checkProcess(
      "a fully-qualified java.lang.ProcessBuilder",
      Vector("  IO.blocking(new java.lang.ProcessBuilder(command.toArray*).start())"),
      expectCaught = true
    )

    checkProcess(
      "fs2's ProcessBuilder",
      Vector("  fs2.io.process.ProcessBuilder(\"git\", args).spawn[IO]"),
      expectCaught = true
    )

    checkProcess(
      "scala.sys.process",
      Vector("import scala.sys.process.Process"),
      expectCaught = true
    )

    checkProcess(
      "Runtime.getRuntime.exec",
      Vector("  val process = Runtime.getRuntime.exec(Array(\"ls\"))"),
      expectCaught = true
    )

    checkProcess(
      "a comment line that mentions ProcessBuilder",
      Vector("  // ProcessBuilder merges stderr into stdout when asked to"),
      expectCaught = false
    )

    checkProcess(
      "a doc comment line that mentions ProcessBuilder",
      Vector("  * Starts it with a ProcessBuilder."),
      expectCaught = false
    )

    checkProcess(
      "fs2's Stream.exec, which starts nothing",
      Vector("  Stream.exec(IO(trace.setEnabled(on))) ++ rest"),
      expectCaught = false
    )

    checkProcess(
      "the repo's own trait called ProcessHandle",
      Vector("  private[project] trait ProcessHandle:", "    def waitFor: IO[Int]"),
      expectCaught = false
    )

    checkProcess(
      "the process service's own launcher file",
      Vector("  val process = new ProcessBuilder(command*).start()"),
      expectCaught = false,
      path = ProcessLauncherFile
    )

    checkProcess(
      "a spec that starts a child JVM",
      Vector("  val process = new ProcessBuilder(command*).start()"),
      expectCaught = false,
      path = "test/scala/com/serenity/app/SkiaLazinessSpec.scala"
    )

    checkProcess(
      "the same file counted by its hits, so a line shift is not a new violation",
      Vector("  new ProcessBuilder(a)", "  new ProcessBuilder(b)"),
      expectCaught = true
    )
    require(
      processOwnershipViolations(
        "main/scala/com/serenity/lsp/client/Sample.scala",
        Vector("  new ProcessBuilder(a)", "", "  new ProcessBuilder(b)")
      ).map(v => (v.detail, v.measured)) ==
        processOwnershipViolations(
          "main/scala/com/serenity/lsp/client/Sample.scala",
          Vector("", "  new ProcessBuilder(a)", "  new ProcessBuilder(b)", "")
        ).map(v => (v.detail, v.measured)),
      "ArchitectureChecks self-test failed (a process violation's identity must not depend on its line number)"
    )

    def checkLeaf(description: String, path: String, line: String, expectCaught: Boolean): Unit =
      require(
        processLeafViolations(path, Vector(line)).nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected the import to be " +
          s"${if (expectCaught) "caught" else "ignored"}"
      )

    val servicePath = "main/scala/com/serenity/process/Sample.scala"
    checkLeaf("the service importing editor state", servicePath, "import com.serenity.state.models.AppState", true)
    checkLeaf("the service importing its own package", servicePath, "import com.serenity.process.ProcessSpec", false)
    checkLeaf(
      "another package importing the service",
      "main/scala/com/serenity/lsp/Sample.scala",
      "import com.serenity.process.ProcessService",
      false
    )

    def checkControlBytes(description: String, line: String, expectCaught: Boolean): Unit = {
      val violations = controlByteViolations("main/scala/com/serenity/Sample.scala", Vector(line))
      require(
        violations.nonEmpty == expectCaught,
        s"ArchitectureChecks self-test failed ($description): expected a raw control byte to be " +
          s"${if (expectCaught) "caught" else "ignored"}, got ${violations.size} violation(s)"
      )
    }

    checkControlBytes("a raw NUL in a string literal", "  private val Separator = \"\u0000\"", expectCaught = true)
    checkControlBytes("a raw ESC in a string literal", "  private val Reset = \"\u001b[0m\"", expectCaught = true)
    checkControlBytes("a tab in indentation", "\tprivate val Separator = \"x\"", expectCaught = false)
    checkControlBytes("the NUL written as an escape", "  private val Separator = \"\\u0000\"", expectCaught = false)
  }
}
