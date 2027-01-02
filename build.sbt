import sbtassembly.AssemblyPlugin.autoImport.*
import sbtassembly.MergeStrategy
import com.serenity.release.PackageVersion
import com.serenity.build.TestShards
import com.serenity.build.ScalafmtWarmup
// sbt's task linter fails the build instead of warning, so a `.value` looked up inside an `if` cannot slip back in.
import sbt.dsl.LinterLevel.Abort
import org.scalafmt.interfaces.RepositoryCredential
import sbt.librarymanagement.MavenRepository

ThisBuild / scalaVersion := "3.9.0"

ThisBuild / licenses := Seq("GPL-3.0-or-later" -> url("https://www.gnu.org/licenses/gpl-3.0.txt"))
ThisBuild / homepage := Some(url("https://github.com/BarMal/Serenity"))

// sbt-sbom reads these through its makeBom command, which the unused-key lint cannot see.
Global / excludeLintKeys ++= Set(bomFileName, projectType)

ThisBuild / semanticdbEnabled := true
ThisBuild / semanticdbVersion := scalafixSemanticdb.revision

// com.serenity.ui.sdl.Sdl and SkiaGlProcs use java.lang.foreign.Arena.allocateFrom and MemorySegment.getString,
// finalized (out of preview) in JDK 22; on an older JDK the compiler fails with ten unrelated-looking
// "value X is not a member of ..." errors instead of a version mismatch (hit for real on JDK 21, 2026-11-29). CI
// pins Temurin 25 via actions/setup-java; sbt otherwise just runs on whatever JDK started it, silently, so a shell
// whose default `java` is older breaks the build with no clue why. One check at load time turns that into one
// message instead of ten.
Global / onLoad := (Global / onLoad).value.andThen { state =>
  val minJdk = 25
  val actual = sys.props.get("java.specification.version").flatMap(v => scala.util.Try(v.toInt).toOption)
  if (!actual.exists(_ >= minJdk)) {
    val found = sys.props.getOrElse("java.version", "unknown")
    sys.error(
      s"Serenity needs JDK $minJdk or later to build; sbt is running on Java $found. Point sbt at a JDK $minJdk+ " +
        s"home, for example `sbt --java-home /path/to/jdk-$minJdk ...`, or put it first on PATH before launching sbt."
    )
  }
  state
}

// sbt-scalafmt and sbt-scalafix each fetch their tool (the scalafmt core, scalafix-cli) with their own coursier, apart
// from sbt, the first time they run. On CI every build load fetches both first, so whichever job saves the sbt cache
// saves what the style tasks need, and a Style run never has to fetch them from Maven Central (#2464). scalafix
// --version takes sbt-scalafix's own fetch path without running a rule. A failure fails the load.
lazy val scalafmtWarmup =
  taskKey[Unit]("Resolve the scalafmt core the way sbt-scalafmt does, so CI's sbt cache holds it")
lazy val styleToolWarmups = List("app/scalafmtWarmup", "app/scalafix --version")
Global / onLoad := (Global / onLoad).value.andThen { state =>
  if (sys.env.get("CI").contains("true")) styleToolWarmups ::: state else state
}
// On CI, a formatting failure names its cause instead of only "failed to download".
Global / scalafmtDetailedError := sys.env.get("CI").contains("true")

// Settings every project shares: compiler flags, the manifest and assembly rules, and the SBOM identity.
lazy val commonSettings: Seq[Setting[?]] = Seq(
  // The rules live at the repository root; the project's base directory is not.
  scalafixConfig := Some((ThisBuild / baseDirectory).value / ".scalafix.conf"),
  Compile / scalacOptions ++= Seq(
    "-Wunused:all",
    "-Wvalue-discard",
    "-Wnonunit-statement",
    // Exhaustivity on a sealed hierarchy is only a warning, so without -Werror, sealing an ADT still lets a missing
    // case compile. Turning it on is the natural completion of the sealing work. (-Xfatal-warnings is the historical
    // alias and is deprecated as of Scala 3.8; -Werror is the spelling to use.)
    //
    // This used to be deferred behind a backlog of 150 warnings -- 105 staged WartRemover findings, 36 unused symbols,
    // 4 non-exhaustive matches, 2 potential-issue, 1 deprecation. That backlog is gone: a clean compile now reports
    // zero warnings, so -Werror holds a line already reached rather than demanding a migration first.
    //
    // One consequence to know: under -Werror, whether a wart is registered as an error or a warning only changes the
    // message, not the outcome -- both fail the build. The four warts that used to be staged as warnings (#1449:
    // Wart.Null, Wart.Throw, Wart.OptionPartial, Wart.IterableOps) have since been promoted to wartremoverErrors
    // outright, once an audit confirmed their only usage sits inside the packages wartremoverExcluded already drops
    // from wart checking entirely.
    "-Werror"
  ),
  Test / scalacOptions --= Seq(
    "-Wunused:all",
    "-Wvalue-discard",
    "-Wnonunit-statement"
  ),
  Test / scalacOptions ++= Seq(
    "-Wunused:imports"
  ),
  Compile / run / fork := true,
  // The CycloneDX SBOM shipped with each release (#2017). The project has no Runtime-only dependencies, so the
  // default Compile scope is exactly the runtime classpath that ends up in the assembled jar. Serial number and
  // timestamp stay off (the plugin default) so the same dependency graph always yields byte-identical output.
  organization := "io.github.barmal",
  // sbt-sbom writes under <project base>/target whatever `target` says, so aim it at the repository's target/, where
  // desktop-publish.yml reads the SBOM.
  bomFileName := (baseDirectory.value / "target").toPath
    .relativize(((ThisBuild / baseDirectory).value / "target" / "Serenity.cdx.json").toPath)
    .toString,
  // The path above goes through <project base>/target, which sbt-sbom does not create.
  makeBom                    := makeBom.dependsOn(Def.task(IO.createDirectory(baseDirectory.value / "target"))).value,
  projectType                := "application",
  Compile / mainClass        := Some("Main"),
  assembly / mainClass       := Some("Main"),
  assembly / assemblyJarName := "Serenity.jar",
  // JDK 24+ warns on every native library load (Skiko, JNA, JLine) and a later JDK will block it unless native access
  // is granted. An executable jar grants it from its manifest, so `java -jar Serenity.jar` needs this even though the
  // packages also pass --enable-native-access (desktop-publish.yml, desktop-release.yml).
  assembly / packageOptions += Package.ManifestAttributes("Enable-Native-Access" -> "ALL-UNNAMED"),
  assembly / assemblyMergeStrategy := {
    case PathList("META-INF", "serenity", _*) => MergeStrategy.first
    case PathList("META-INF", "services", _*) => MergeStrategy.concat
    // Multi-release module descriptors (slf4j-api, commons-logging via FontBox): meaningless in a fat jar.
    case PathList("META-INF", "versions", _, "module-info.class") => MergeStrategy.discard
    case x @ PathList("META-INF", xs @ _*) =>
      xs.map(_.toLowerCase) match {
        case "manifest.mf" :: Nil  => MergeStrategy.discard
        case "index.list" :: Nil   => MergeStrategy.discard
        case "dependencies" :: Nil => MergeStrategy.discard
        case name :: Nil
            if name.endsWith(".sf") || name.endsWith(".rsa") || name.endsWith(".dsa") || name.endsWith(".ec") =>
          MergeStrategy.discard
        case _ => (assembly / assemblyMergeStrategy).value(x)
      }
    case PathList("module-info.class") => MergeStrategy.discard
    // Skiko natives sit at the root of their runtime jar; a build that puts two runtime jars on the classpath
    // (the macOS jars both carry the same two dylibs) would otherwise fail on the duplicate entries.
    case PathList(name) if name == "icudtl.dat" || name.matches("(lib)?skiko-.*\\.(so|dylib|dll)(\\.sha256)?") =>
      MergeStrategy.first
    case x => (assembly / assemblyMergeStrategy).value(x)
  }
)

// Structural checks the compiler and WartRemover cannot express: method length, file length, and the
// layering rules the package structure implies. Both size checks are ratchets against a checked-in
// baseline -- see project/ArchitectureChecks.scala.
lazy val architectureBaselineFile = settingKey[File]("Baseline of known architecture-check violations")
lazy val architectureCheck        = taskKey[Unit]("Fail if any file or method grew past target, or a layer was crossed")
lazy val writeArchitectureBaseline = taskKey[Unit]("Regenerate the architecture-check baseline from the current tree")

lazy val moduleGraphBaselineFile = settingKey[File]("Baseline of known upward module edges (#2502)")
lazy val moduleAssignmentFile    = settingKey[File]("Files whose module is not their package's default (#2502)")
lazy val moduleGraphSelfTest =
  taskKey[Unit]("Regression guard for ModuleGraph itself: decoder, graph, cycles and ratchet")
lazy val moduleGraph = taskKey[Unit]("Report the semanticdb file and module dependency graph (read-only)")
lazy val moduleGraphCheck =
  taskKey[Unit]("Fail if a module depends upward on a layer above it and the edge is not baselined")
lazy val writeModuleGraphBaseline = taskKey[Unit]("Regenerate the module-graph baseline from the current tree")
lazy val toolkitReachFile = settingKey[File]("The ways left from outside the Swing window to AWT and Swing (#2660)")
lazy val toolkitReachCheck =
  taskKey[Unit]("Fail if a file outside the Swing window reaches AWT or Swing in a way that is not listed (#2660)")
lazy val writeToolkitReach = taskKey[Unit]("Regenerate the list of ways left to AWT and Swing")

lazy val archivableLambdasOn = settingKey[Boolean](
  "Whether the packaged jar's lambdas are made ones the AOT cache can keep (#2422): SERENITY_ARCHIVABLE_LAMBDAS=on|off"
)

lazy val archivableLambdasPlan =
  taskKey[ArchivableLambdas.Plan]("The runtime classpath with its lambdas made archivable where licences allow (#2422)")
lazy val archivableModules =
  taskKey[Seq[String]]("The third-party modules the packaged jar ships rewritten, for the notices and the SBOM (#2422)")

lazy val archivableLambdasTest = inputKey[Unit](
  "Run test suites on a copy of the test classpath whose lambdas archivableLambdas has made plain (#2422); " +
    "arguments are ScalaTest Runner selectors, such as -w com.serenity.ui.skia"
)

lazy val archivableLambdasSelfTest =
  taskKey[Unit](
    "Regression guard for ArchivableLambdas: which lambda call sites it makes plain, and that they still run"
  )

lazy val architectureChecksSelfTest = taskKey[Unit](
  "Regression guard for ArchitectureChecks itself: confirms forbidden fully-qualified references are still caught (#1676)"
)

// THIRD-PARTY-NOTICES.md is rendered from the resolved runtime classpath plus the registry in third-party/, so a
// dependency with no licence entry fails the build rather than shipping unattributed (#2019).
lazy val thirdPartyNotices =
  taskKey[String]("Render THIRD-PARTY-NOTICES.md from the runtime classpath and third-party/")
lazy val generateThirdPartyNotices = taskKey[Unit]("Rewrite THIRD-PARTY-NOTICES.md at the repo root")
lazy val checkThirdPartyNotices =
  taskKey[Unit]("Fail if THIRD-PARTY-NOTICES.md is stale or a runtime module has no licence entry")

// The version comes from the annotated vX.Y.Z tag via sbt-dynver, and the numeric form a packager needs from
// PackageVersion (project/PackageVersion.scala). Both read git, so a source tarball or a shallow clone with no tag
// degrades to dynver's untagged version and to 1.0.0/dev rather than failing the build.
// `sbt test` is split into this many CI jobs per OS (#2484); a job picks its share with SERENITY_TEST_SHARD=index/of. The
// split follows project/test-shards.tsv (project/TestShards.scala).
lazy val checkTestShards =
  taskKey[Unit](
    "Fail if project/test-shards.tsv lists a suite that no longer exists or the shards do not cover every suite"
  )

lazy val generateTestShards =
  taskKey[Unit]("Rewrite project/test-shards.tsv from the JUnit reports of the last full test run")
val TestShardCount = 2

lazy val gitDescribe = taskKey[String]("git describe over vX.Y.Z tags; the bare sha, or empty, when none is reachable")
lazy val packageVersion =
  taskKey[Either[String, PackageVersion.Result]]("Numeric package version and channel for this checkout")
lazy val writePackageVersion =
  taskKey[File]("Write target/package/app-version.txt, the value jpackage --app-version must receive")

def gitOutput(root: File, args: String*): Option[String] =
  scala.util
    .Try(scala.sys.process.Process("git" +: args, root).!!(scala.sys.process.ProcessLogger(_ => ())).trim)
    .toOption
    .filter(_.nonEmpty)

ThisBuild / gitDescribe := gitOutput(
  baseDirectory.value,
  "describe",
  "--tags",
  "--long",
  "--abbrev=8",
  "--match",
  "v[0-9]*",
  "--always",
  "--dirty"
).getOrElse("")

ThisBuild / packageVersion := PackageVersion.fromDescribe(
  gitDescribe.value,
  sys.env.get("SERENITY_NIGHTLY").contains("true")
)

lazy val appDependencies: Seq[Setting[?]] = Seq(
  libraryDependencies ++= Seq(
    "org.typelevel" %% "cats-effect" % "3.7.1",
    "co.fs2"        %% "fs2-core"    % "3.13.0",
    "co.fs2"        %% "fs2-io"      % "3.13.0",
    "org.scalatest" %% "scalatest"   % "3.2.19" % "test",
    // Drives IO programs on a mocked scheduler/clock for deterministic tests of timing-dependent code (timeouts,
    // intervals, idle cadence) -- see com.serenity.testkit.VirtualTime.
    "org.typelevel" %% "cats-effect-testkit" % "3.7.1" % "test",
    // Property and law testing, test scope only -- the assembled JAR is unchanged.
    // scalatestplus is pinned to the release matching ScalaTest 3.2.19 and brings ScalaCheck with it.
    // cats-laws tracks the cats-core 2.13.0 that cats-effect 3.7.1 already resolves, so no eviction.
    "org.scalatestplus" %% "scalacheck-1-18"      % "3.2.19.0" % "test",
    "org.typelevel"     %% "cats-laws"            % "2.13.0"   % "test",
    "org.typelevel"     %% "discipline-scalatest" % "2.3.0"    % "test",
    // Independent oracle for the golden rich-document specs (Apache-2.0): every DOCX Serenity writes must open in XWPF.
    // Test scope only, so the assembled JAR and startup are unchanged.
    "org.apache.poi"         % "poi-ooxml"       % "5.4.1" % "test",
    "com.github.pureconfig" %% "pureconfig-core" % "0.17.10",
    // Launch-argument parsing. decline-effect is only for its cats-effect glue; the command itself is plain decline,
    // so `LaunchOptions.parse` stays a pure function over args that specs can call directly.
    "com.monovore" %% "decline"        % "2.6.2",
    "com.monovore" %% "decline-effect" % "2.6.2"
  ),
  libraryDependencies ++= Seq(
    "io.circe" %% "circe-core"    % circeVersion,
    "io.circe" %% "circe-generic" % circeVersion,
    "io.circe" %% "circe-parser"  % circeVersion
  ),
  libraryDependencies ++= Seq(
    "org.typelevel"   %% "log4cats-core"   % log4CatsVersion,
    "org.typelevel"   %% "log4cats-slf4j"  % log4CatsVersion,
    "ch.qos.logback"   % "logback-classic" % "1.5.38",
    "net.java.dev.jna" % "jna-platform"    % "5.19.1"
  ),
  libraryDependencies ++= Seq(
    "org.commonmark" % "commonmark"                     % commonMarkVersion,
    "org.commonmark" % "commonmark-ext-gfm-tables"      % commonMarkVersion,
    "org.commonmark" % "commonmark-ext-task-list-items" % commonMarkVersion
  ),
  libraryDependencies += ("org.w3c" % "epubcheck" % "5.4.0" % Test).exclude("xerces", "xercesImpl"),
  externalResolvers += "Serenity Skiko natives" at skikoNativesRepository,
  // Since Skiko 0.158.0 its natives come in three families (#2879): the core library, and the ganesh (GPU) and platform
  // (SkiaLayer) libraries that link against it. Each API jar is JetBrains', declared here, so none needs another Skiko
  // module through its POM, and those POMs pull in JetBrains' stock runtimes for every target; each runtime is the
  // project's own build, for this target.
  libraryDependencies ++= Seq("skiko-awt", "skiko-ganesh-awt", "skiko-platform-awt").flatMap { family =>
    Seq(
      ("org.jetbrains.skiko" % family % skikoVersion).excludeAll(ExclusionRule("org.jetbrains.skiko")),
      ("io.github.barmal" % s"$family-runtime-$skikoTarget" % skikoNativesVersion)
        .excludeAll(ExclusionRule("org.jetbrains.skiko"), ExclusionRule("io.github.barmal"))
    )
  },
  libraryDependencies ++= Seq(
    "org.jline" % "jline-terminal"     % jlineVersion,
    "org.jline" % "jline-terminal-jni" % jlineVersion
  ),
  libraryDependencies += "com.ibm.icu" % "icu4j" % "78.3",
  libraryDependencies ++= Seq(
    "org.apache.pdfbox" % "fontbox" % "3.0.8",
    "org.apache.pdfbox" % "pdfbox"  % "3.0.8"
  )
)

val circeVersion = "0.14.16"

val log4CatsVersion = "2.8.0"

val commonMarkVersion = "0.30.0"

// EPUBCheck (W3C, BSD-3-Clause, so compatible with this project's GPL) validates the exported EPUB in specs only.
// Test scope: it is never on the runtime classpath and never reaches the assembled JAR.
// xercesImpl is excluded because it takes over the JVM's default XML parser and then rejects the hardening flags
// RichTextXmlParser sets, which would break every DOCX/ODT spec sharing this test classpath.

// Skia render backend (#2028). Each OS build ships only its own Skiko natives, so the runtime artifact is picked per
// target: detected from the build host, or forced with -Dserenity.skiko.target / SERENITY_SKIKO_TARGET so CI can
// assemble any target from any host. The Skiko API jar and its Kotlin dependencies are not loaded on the TUI and
// headless paths; that is enforced at runtime, not here.
val skikoVersion = "0.158.0"

// The runtime natives are not JetBrains' jars: those carry the Adobe DNG SDK, whose licence conflicts with this project's
// GPL. CI rebuilds them without it from the pinned upstream sources (.github/workflows/skiko-natives.yml, ci/skiko) and
// publishes them as a Maven repository, which is why the version here is its own. Another repository, such as a local
// mirror, can stand in with -Dserenity.skiko.natives.repo or SERENITY_SKIKO_NATIVES_REPO.
val skikoNativesVersion = "0.158.0-dngfree.1"

val skikoNativesRepository: String = sys.props
  .get("serenity.skiko.natives.repo")
  .orElse(sys.env.get("SERENITY_SKIKO_NATIVES_REPO"))
  .map(_.trim)
  .filter(_.nonEmpty)
  .getOrElse("https://barmal.github.io/Serenity/")

val skikoTargets = Set("linux-x64", "linux-arm64", "macos-x64", "macos-arm64", "windows-x64", "windows-arm64")

val skikoTarget: String = {
  def hostOs: String =
    sys.props.getOrElse("os.name", "").toLowerCase match {
      case name if name.contains("win")                            => "windows"
      case name if name.contains("mac") || name.contains("darwin") => "macos"
      case _                                                       => "linux"
    }
  def hostArch: String =
    sys.props.getOrElse("os.arch", "").toLowerCase match {
      case "aarch64" | "arm64" => "arm64"
      case _                   => "x64"
    }
  val target = sys.props
    .get("serenity.skiko.target")
    .orElse(sys.env.get("SERENITY_SKIKO_TARGET"))
    .map(_.trim)
    .filter(_.nonEmpty)
    .getOrElse(s"$hostOs-$hostArch")
  if (!skikoTargets.contains(target))
    sys.error(s"Unknown Skiko target '$target'; expected one of ${skikoTargets.toList.sorted.mkString(", ")}")
  target
}

// Last in the list, so only what Maven Central lacks, these natives, is ever asked of it. The POM Skiko generates for a
// runtime jar depends on other Skiko modules at the jar's own version, not all published, so those are excluded
// (rather than the jar marked intransitive, which sbt warns a Maven-style POM cannot express).

val jlineVersion = "3.30.16"

// TUI shell (#1107): raw mode, alternate screen, resize signals, terminal size. jline-terminal-jni is the modern
// pure-JNI native provider (no external jna/jansi native libs to manage) -- jline-reader is deliberately not a
// dependency, since this codebase does its own raw terminal I/O rather than JLine's line-editing/completion stack.

// Unifies grapheme-cluster, line-break and East-Asian-Width segmentation on one versioned Unicode table (#1277),
// replacing three independent hand-rolled approximations that could (and did, see #1271) disagree with each other.
// Dependency only in this step -- see #1277 step 1 for the assembled-JAR size measurement that gated this addition.

// FontBox reads the bundled fonts' hmtx/hhea tables, so the paginator measures the very files the PDF will embed and
// no AWT is involved (#1206, #2006). pdfbox-io and commons-logging come with it. PDFBox paints the PagedDocument into
// the PDF, embedding those same files.

// The application. Its sources are still under the repository's src/; they move into modules/app/ later (#2502).
lazy val app = (project in file("modules/app"))
  .settings(commonSettings)
  .settings(appDependencies)
  .settings(
    // The same repositories and credentials sbt-scalafmt 2.5.2 hands scalafmt-dynamic (its FormatSession). A failure
    // fails the build: actions/cache saves after any job that succeeds, so going on would save an incomplete cache.
    scalafmtWarmup := {
      val log          = streams.value.log
      val repositories = (Compile / fullResolvers).value.collect { case r: MavenRepository => r.root }
      val credentialsForScalafmt = credentials.value.flatMap { c =>
        scala.util
          .Try(Credentials.toDirect(c))
          .toOption
          .map(d => new RepositoryCredential(d.host, d.userName, d.passwd))
      }
      val config = ((ThisBuild / baseDirectory).value / ".scalafmt.conf").toPath
      ScalafmtWarmup.run(ScalafmtWarmup.getClass.getClassLoader, config, repositories, credentialsForScalafmt) match {
        case Right(()) => log.info("scalafmt: core resolved ahead of formatting")
        case Left(why) => sys.error(s"scalafmt: could not resolve the core ahead of formatting ($why)")
      }
    },
    name := "Serenity",
    // Every output keeps its path: Serenity.jar, serenity-perf.jar, test-reports, the SBOM and the package version.
    target                                 := (ThisBuild / baseDirectory).value / "target",
    Compile / unmanagedSourceDirectories   := Seq((ThisBuild / baseDirectory).value / "src" / "main" / "scala"),
    Compile / unmanagedResourceDirectories := Seq((ThisBuild / baseDirectory).value / "src" / "main" / "resources"),
    Test / unmanagedSourceDirectories      := Seq((ThisBuild / baseDirectory).value / "src" / "test" / "scala"),
    Test / unmanagedResourceDirectories    := Seq((ThisBuild / baseDirectory).value / "src" / "test" / "resources"),
    // The package version module is build code under project/; compile it into the tests too so a spec can reach it.
    Test / unmanagedSources ++= Seq(
      (ThisBuild / baseDirectory).value / "project" / "PackageVersion.scala",
      (ThisBuild / baseDirectory).value / "project" / "TestShards.scala"
    ),
    Test / testOptions ++= sys.env.get("SERENITY_TEST_SHARD").filter(_.nonEmpty).toList.map { spec =>
      val shard = TestShards.parseShard(spec).fold(sys.error, identity)
      val table = TestShards.parseTable(IO.readLines(file("project") / "test-shards.tsv")).fold(sys.error, identity)
      Tests.Filter(TestShards.select(table, shard, _))
    },
    // WartRemover encodes rules docs/coding-standards.md and CLAUDE.md already state in prose.
    // Main sources only: tests legitimately use throw/null/partial access to build failure fixtures,
    // mirroring how Test / scalacOptions already relaxes the -W flags above.
    //
    // Errors are the enforced set. Anything needing a migration first would stay a warning until the
    // violations are cleared, then move up -- but there is currently nothing in wartremoverWarnings, since
    // the last staged batch (#1449) has been promoted below. The plugin is CrossVersion.full, so a Scala
    // upgrade needs a matching WartRemover release -- 3.6.1 publishes for 3.8.4.
    Compile / wartremoverErrors ++= Seq(
      // Type-level closure: case classes are final, and nobody re-opens a sealed hierarchy by
      // extending one of its cases with a non-final class.
      Wart.FinalCaseClass,
      Wart.LeakingSealed,
      // Already at zero violations; enabled so they cannot regress.
      Wart.TripleQuestionMark, // CLAUDE.md: "No stub implementations -- no ???"
      Wart.ThreadSleep,        // CLAUDE.md: "No Thread.sleep inside IO -- use IO.sleep"
      // Cleared during this change: the remaining casts were replaced by type ascription, and the
      // isInstanceOf checks by named pattern-matching predicates.
      Wart.AsInstanceOf,
      Wart.IsInstanceOf,
      // Promoted from wartremoverWarnings (#1449): an audit confirmed all current usage of these four
      // patterns is concentrated in the four packages listed in wartremoverExcluded below. That exclusion
      // list is a file-level filter applied ahead of severity -- it drops those sources from wart checking
      // entirely, for both wartremoverErrors and wartremoverWarnings alike -- so promoting these warts to
      // Errors does not touch the legitimate interop code in those packages; it only turns on enforcement
      // everywhere else, where the audit found zero violations.
      Wart.Null,
      Wart.Throw,
      Wart.OptionPartial,
      Wart.IterableOps
    ),
    // Deliberately absent from both wartremoverErrors and wartremoverWarnings: Wart.MutableDataStructures. It flags
    // StringBuilder, which docs/coding-standards.md explicitly permits ("Private local mutation is acceptable when
    // it is contained and earns its place, for example StringBuilder during rendering or rope traversal"). The large
    // majority of hits here are exactly that sanctioned use, so the wart would fight the standard rather than
    // enforce it. Contained mutation is already governed by DisableSyntax.noVars.
    // Tests are exempt, the same way Test / scalacOptions already drops the -W flags above. Test code
    // legitimately uses casts, throws and partial access to build failure fixtures and to assert on
    // representation invariants -- RopeMetadataAndTraversalSpec, for instance, subclasses Leaf to prove that search never
    // materialises the whole rope.
    //
    // Scoping wartremoverErrors to Compile is not enough: the plugin contributes its traversers at a
    // scope Test delegates from, so they reappear in Test / scalacOptions. Strip them there directly,
    // mirroring how this build already removes the -W flags from Test. -Xplugin stays and is inert
    // once no traverser is enabled.
    Test / scalacOptions ~= (_.filterNot(_.startsWith("-P:wartremover:"))),
    // Java/AWT interop and byte-level protocol framing genuinely need the escape hatches above.
    // Set unscoped: the plugin reads this outside the Compile scope.
    wartremoverExcluded ++= Seq(
      (ThisBuild / baseDirectory).value / "src" / "main" / "scala" / "com" / "serenity" / "ui" / "terminal",
      (ThisBuild / baseDirectory).value / "src" / "main" / "scala" / "com" / "serenity" / "ui" / "accessibility",
      (ThisBuild / baseDirectory).value / "src" / "main" / "scala" / "com" / "serenity" / "lsp" / "client"
    ),
    // Build identity, generated into a source file so anything that reports it -- `--version`, an about surface --
    // reads one value rather than inventing its own. commitTime is the commit's date, not the wall clock, so the
    // same commit always generates the same file. Outside a git checkout every git-derived field falls back
    // ("unknown", 1.0.0/dev) rather than failing the build; only writePackageVersion is strict.
    Compile / sourceGenerators += Def.task {
      val generated  = (Compile / sourceManaged).value / "com" / "serenity" / "BuildInfo.scala"
      val root       = (ThisBuild / baseDirectory).value
      val log        = streams.value.log
      val commit     = gitOutput(root, "rev-parse", "HEAD").getOrElse("unknown")
      val commitTime = gitOutput(root, "log", "-1", "--format=%cI").getOrElse("unknown")
      val resolved = packageVersion.value.fold(
        problem => {
          log.warn(s"BuildInfo falls back to ${PackageVersion.FirstVersion}/dev: $problem")
          PackageVersion.Result(PackageVersion.FirstVersion, PackageVersion.Channel.Dev)
        },
        identity
      )
      IO.write(
        generated,
        s"""package com.serenity
           |
           |/** Generated by build.sbt. Do not edit. */
           |object BuildInfo:
           |  val commit: String         = "$commit"
           |  val commitTime: String     = "$commitTime"
           |  val version: String        = "${version.value}"
           |  val packageVersion: String = "${resolved.numeric}"
           |  val channel: String        = "${resolved.channel.label}"
           |""".stripMargin
      )
      Seq(generated)
    }.taskValue,
    thirdPartyNotices := ThirdPartyNotices
      .render(
        (ThisBuild / baseDirectory).value.toPath,
        ThirdPartyNotices.runtimeModulesOf((Runtime / managedClasspath).value),
        archivableModules.value.toSet
      )
      .fold(sys.error(_), identity),
    // Packaged under META-INF/serenity so the licence reaches the classpath, the assembled JAR and the About
    // command from one copy; the root files stay the single source.
    Compile / resourceGenerators += Def.task {
      val dir = (Compile / resourceManaged).value / "META-INF" / "serenity"
      IO.copyFile((ThisBuild / baseDirectory).value / "LICENSE", dir / "LICENSE")
      IO.write(dir / "THIRD-PARTY-NOTICES.md", thirdPartyNotices.value)
      IO.copyFile((ThisBuild / baseDirectory).value / "docs" / "PRIVACY.md", dir / "PRIVACY.md")
      Seq(dir / "LICENSE", dir / "THIRD-PARTY-NOTICES.md", dir / "PRIVACY.md")
    }.taskValue,
    // The runtime module list the notices spec checks the shipped notices against.
    Test / resourceGenerators += Def.task {
      val file = (Test / resourceManaged).value / "licences" / "runtime-modules.txt"
      IO.write(
        file,
        ThirdPartyNotices.runtimeModulesOf((Runtime / managedClasspath).value).map(_.key).distinct.sorted.mkString("\n")
      )
      Seq(file)
    }.taskValue,
    // The modules the packaged jar ships rewritten, which the SBOM's pedigree and the notices must name exactly.
    Test / resourceGenerators += Def.task {
      val file = (Test / resourceManaged).value / "licences" / "rewritten-modules.txt"
      IO.write(file, archivableModules.value.sorted.mkString("\n"))
      Seq(file)
    }.taskValue,
    // The SBOM the release ships, handed to SbomSpec so it can check it against the notices' module list.
    Test / resourceGenerators += Def.task {
      val file = (Test / resourceManaged).value / "sbom" / "Serenity.cdx.json"
      IO.copyFile(makeBom.value, file)
      Seq(file)
    }.taskValue,
    // The classpath the kill-recovery spec launches its child JVM with: sbt runs specs in its own JVM, whose
    // `java.class.path` is not the project's.
    Test / resourceGenerators += Def.task {
      val file      = (Test / resourceManaged).value / "crash" / "test-classpath.txt"
      val classpath = (Test / classDirectory).value +: (Test / dependencyClasspath).value.files
      IO.write(file, classpath.map(_.getAbsolutePath).mkString(java.io.File.pathSeparator))
      Seq(file)
    }.taskValue,
    // The attributes `sbt assembly` writes into Serenity.jar's manifest, for AssemblyManifestSpec.
    Test / resourceGenerators += Def.task {
      val file = (Test / resourceManaged).value / "assembly" / "manifest-attributes.txt"
      val lines = (assembly / packageOptions).value.collect {
        case Package.ManifestAttributes(entries @ _*) =>
          entries.map { case (name, value) => s"${name.toString}: $value" }
      }.flatten
      IO.write(file, lines.mkString("\n"))
      Seq(file)
    }.taskValue,
    Test / testOptions ++= Seq(
      // One folder per test run holds everything the suites create (`TestTemp`, and the session folder of every
      // `StateManager` built without an explicit one). Removing it here is what stops a run leaving thousands of
      // entries in the system temp directory, whether the suites passed, failed or were cancelled.
      Tests.Setup(() => System.setProperty("serenity.test.tempRoot", IO.createTemporaryDirectory.getAbsolutePath)),
      Tests
        .Cleanup(() => Option(System.clearProperty("serenity.test.tempRoot")).foreach(root => IO.delete(file(root)))),
      // Full stack traces on every failure (ScalaTest's default reporter otherwise truncates them). #1213's
      // macOS-arm64/windows-x64 CI failures show only a bare "Failed tests:" summary line -- no assertion message, no
      // stack trace, for either the failed or the canceled test alongside it -- which makes them undiagnosable from
      // the log as things stand. This does not itself explain that failure; it exists so the next occurrence prints
      // one.
      Tests.Argument(TestFrameworks.ScalaTest, "-oF"),
      // Investigating the #1213-class failures directly against `desktop-publish`'s CI job logs (run 35203534197)
      // found that even with -oF, the GitHub Actions console log for a Windows/macOS `sbt test` run does not carry
      // the per-test assertion/stack-trace detail through to what the API serves back -- only suite names and the
      // aggregate pass/fail/canceled counts survive, for reasons that appear to sit in how that console output is
      // captured/relayed rather than in ScalaTest's own reporting. A JUnit XML report is a second, independent sink
      // for the same failure detail that does not depend on the console log at all -- see the corresponding
      // "Upload test reports" step in .github/workflows/desktop-publish.yml, which uploads this directory as a build
      // artifact on every run (`if: always()`) so a future failure's full detail is recoverable even when the
      // console log again comes back summary-only.
      Tests.Argument(TestFrameworks.ScalaTest, "-u", "target/test-reports"),
      // Master CI's Test job has hung for 50+ minutes with no output and no way to tell which test was stuck: the
      // console reporter prints nothing per test, and nothing at all for a run that never ends. The slowpoke
      // detector raises an alert naming any test still running after 120 s, then every 60 s; HangReporter prints
      // those alerts straight to stdout together with the stacks of the threads running suites, the IO runtime's
      // compute and blocker threads, and any thread blocked, holding a lock or waiting on a class/lazy-val initialiser.
      // Each alert also probes the global IO runtime with a trivial IO and aborts the run, with the thread dump, when it
      // cannot answer; the reporter's construction installs the JVM-wide uncaught-exception handler (RuntimeWatch).
      Tests.Argument(TestFrameworks.ScalaTest, "-W", "120", "60"),
      Tests.Argument(TestFrameworks.ScalaTest, "-C", "com.serenity.testkit.HangReporter"),
      // The slowpoke alerts above only report. This reporter ends the hang: a test that runs 5 minutes
      // has its thread interrupted, so it fails under its own name with a thread dump, instead of
      // the whole job dying at its 40 or 52 minute guard with no test named. It watches every suite from here, so no
      // suite mixes anything in; see com.serenity.testkit.TestHangBound.
      Tests.Argument(TestFrameworks.ScalaTest, "-C", "com.serenity.testkit.TestHangBoundReporter"),
      // A test that ran on through that interrupt and ended without failing is one ScalaTest has already told sbt
      // passed, and no reporter can change that. The reporter keeps a line for each test it interrupted that has not
      // failed since in this property (TestHangBound.OverdueProperty; TestHangBoundSpec holds the two to the same
      // name), and the run fails here with them once every suite has run, so a test past its bound is never a pass
      // (#2854).
      Tests.Setup(() => { System.clearProperty("serenity.test.overdueAtHangBound"); () }),
      Tests.Cleanup(() =>
        Option(System.clearProperty("serenity.test.overdueAtHangBound")).foreach { overdue =>
          throw new MessageOnlyException(
            s"[TEST-HANG] tests that did not fail when interrupted:${System.lineSeparator}$overdue"
          )
        }
      )
    ),
    // Real-OS-boundary specs (a genuine loopback socket, a genuine sun.misc.Signal.raise -- see
    // com.serenity.testkit.RealBoundaryTest's doc comment) are excluded from `sbt test`'s discovery of the whole
    // suite, but not from `testOnly`: this is scoped to the `test` task specifically (`Test / test / testOptions`),
    // one level more specific than the plain `Test / testOptions` above that `testOnly` still falls back to
    // unfiltered, so `realBoundaryTest` below can name these specs directly and still run them.
    Test / test / testOptions := (Test / testOptions).value ++ Seq(
      Tests.Argument(TestFrameworks.ScalaTest, "-l", "com.serenity.testkit.RealBoundaryTest"),
      Tests.Argument(TestFrameworks.ScalaTest, "-l", "com.serenity.testkit.HeapMeasurementTest"),
      Tests.Argument(TestFrameworks.ScalaTest, "-l", "com.serenity.testkit.SdlNativeTest"),
      Tests.Argument(TestFrameworks.ScalaTest, "-l", "com.serenity.testkit.HeadlessAwtTest")
    ),
    checkTestShards := {
      val table = TestShards
        .parseTable(IO.readLines((ThisBuild / baseDirectory).value / "project" / "test-shards.tsv"))
        .fold(sys.error, identity)
      TestShards.check(table, (Test / definedTestNames).value, TestShardCount) match {
        case Left(errors) => sys.error(errors.mkString("\n"))
        case Right(summary) =>
          streams.value.log.info(
            "checkTestShards: " + (1 to TestShardCount)
              .map(s => s"shard $s has ${summary.suites(s)} suites, ${summary.seconds(s).round} s listed")
              .mkString("; ")
          )
      }
    },
    generateTestShards := {
      val reports = IO
        .listFiles((ThisBuild / baseDirectory).value / "target" / "test-reports")
        .toList
        .filter(_.getName.endsWith(".xml"))
      val defined = (Test / definedTestNames).value.toSet
      val seconds =
        TestShards.secondsFromReports(reports.map(IO.read(_))).filter { case (suite, _) => defined.contains(suite) }
      val assigned = TestShards.balance(seconds, TestShardCount)
      IO.write(
        (ThisBuild / baseDirectory).value / "project" / "test-shards.tsv",
        "# Suite, shard, seconds: regenerate with `sbt generateTestShards` after a full `sbt test` (#2484).\n" +
          TestShards.render(seconds.map { case (suite, t) => suite -> TestShards.Entry(assigned(suite), t) })
      )
    },
    writePackageVersion := {
      val result = packageVersion.value.fold(sys.error(_), identity)
      val out    = target.value / "package" / "app-version.txt"
      IO.write(out, result.numeric)
      streams.value.log.info(s"package version ${result.numeric} (${result.channel.label}) written to $out")
      out
    },
    name                     := "Serenity",
    architectureBaselineFile := (ThisBuild / baseDirectory).value / "project" / "architecture-baseline.tsv",
    architectureChecksSelfTest := {
      ArchitectureChecks.selfTest()
      streams.value.log.info("architectureChecksSelfTest: ratchet's own matching still catches FQN evasion")
    },
    archivableLambdasOn := (sys.env.get("SERENITY_ARCHIVABLE_LAMBDAS").map(_.trim.toLowerCase) match {
      case None | Some("") | Some("on") => true
      case Some("off")                  => false
      case Some(other)                  => sys.error(s"SERENITY_ARCHIVABLE_LAMBDAS is '$other'; use on or off")
    }),
    archivableModules := {
      val registry = ArchivableLambdas.registry((ThisBuild / baseDirectory).value / "third-party" / "modules.tsv")
      // A task's `.value` lookups run before its body, inside an `if` or not; outside it, sbt's linter agrees.
      val classpath = (Runtime / managedClasspath).value
      if (!archivableLambdasOn.value) Seq.empty
      else ArchivableLambdas.changedModules(classpath, registry).fold(sys.error(_), identity)
    },
    archivableLambdasPlan := {
      archivableLambdasSelfTest.value
      val log       = streams.value.log
      val classpath = (Runtime / fullClasspath).value
      if (!archivableLambdasOn.value) {
        log.warn("archivableLambdas: SERENITY_ARCHIVABLE_LAMBDAS=off, so the jar keeps Scala's own lambdas")
        ArchivableLambdas.Plan(classpath, Seq.empty, ArchivableLambdas.Counts.Zero)
      } else {
        val work = target.value / "archivable-lambdas"
        IO.delete(work)
        val registry = ArchivableLambdas.registry((ThisBuild / baseDirectory).value / "third-party" / "modules.tsv")
        val plan = ArchivableLambdas
          .rewriteClasspath(
            classpath,
            registry,
            Set((Compile / classDirectory).value),
            work,
            patches = ArchivableLambdas.ModulePatches
          )
          .fold(sys.error(_), identity)
        val unknownLazyValsUses = LazyValsWithoutUnsafe.unknownUses(classpath.map(_.data))
        if (unknownLazyValsUses.nonEmpty)
          sys.error(
            "LazyValsWithoutUnsafe: these classes use members of scala.runtime.LazyVals$ it does not know, so they may " +
              s"reach sun.misc.Unsafe some other way: ${unknownLazyValsUses.take(10).mkString(", ")}"
          )
        log.info(
          s"archivableLambdas: ${plan.counts.converted} lambda sites made plain, ${plan.counts.kept} kept, " +
            s"${plan.counts.unreadable} classes unreadable; modules changed: ${plan.changed.mkString(", ")}"
        )
        plan
      }
    },
    // The jar is assembled from the rewritten classpath, so every package built from it, and its AOT cache, has lambdas
    // the cache can keep; each module's classes are rewritten in its own jar, so the notices can say which changed.
    assembly / fullClasspath := archivableLambdasPlan.value.classpath,
    // The SBOM names each rewritten module as modified, with a pedigree saying how, keeping its upstream identity.
    makeBom := {
      val bom = makeBom.value
      IO.write(bom, ArchivableLambdas.withPedigree(IO.read(bom), archivableModules.value))
      bom
    },
    archivableLambdasTest := {
      val selectors = Def.spaceDelimited("<runner selectors>").parsed
      archivableLambdasSelfTest.value
      val log       = streams.value.log
      val classpath = (Test / fullClasspath).value
      val testDir   = (Test / classDirectory).value
      val work      = target.value / "archivable-lambdas-test"
      IO.delete(work)
      val registry = ArchivableLambdas.registry((ThisBuild / baseDirectory).value / "third-party" / "modules.tsv")
      val plan = ArchivableLambdas
        .rewriteClasspath(
          classpath,
          registry,
          Set((Compile / classDirectory).value, testDir),
          work,
          ArchivableLambdas.UnknownModules.Kept
        )
        .fold(sys.error(_), identity)
      log.info(
        s"archivableLambdasTest: ${plan.counts.converted} lambda sites made plain; modules changed: " +
          plan.changed.mkString(", ")
      )
      val runPath = plan.classpath
        .zip(classpath)
        .collectFirst { case (copy, entry) if entry.data == testDir => copy.data }
        .getOrElse(sys.error(s"archivableLambdasTest: $testDir is not on the test classpath"))
      val javaBin = javaHome.value.map(_ / "bin" / "java").getOrElse(file("java")).getPath
      val forked = scala.sys.process
        .Process(
          Seq(javaBin, "-Xss16m", "-Xmx3g") ++ (Test / javaOptions).value ++ Seq(
            "-cp",
            plan.classpath.map(_.data.getPath).mkString(java.io.File.pathSeparator),
            "org.scalatest.tools.Runner",
            "-oW",
            "-R",
            runPath.getPath
          ) ++ selectors,
          // Specs read sources and fixtures by paths from the repository root, where sbt runs them.
          (ThisBuild / baseDirectory).value
        )
        .!
      if (forked != 0) sys.error(s"archivableLambdasTest: suites failed on the rewritten classpath (exit $forked)")
    },
    archivableLambdasSelfTest := {
      ArchivableLambdasSelfTest.run()
      streams.value.log.info("archivableLambdasSelfTest: plain where only serializability is lost, kept elsewhere")
    },
    architectureCheck := {
      architectureChecksSelfTest.value
      archivableLambdasSelfTest.value
      val log = streams.value.log
      ArchitectureChecks.check((ThisBuild / baseDirectory).value / "src", architectureBaselineFile.value) match {
        case None =>
          log.info("architectureCheck: ratchet holds")
        case Some(report) =>
          sys.error(
            s"""architectureCheck failed.
               |
               |$report
               |
               |Targets: method <= ${ArchitectureChecks.MaxMethodLines} lines, file <= ${ArchitectureChecks.MaxFileLines} lines.
               |Split the offending code, or if you deliberately accept it, run `sbt writeArchitectureBaseline`
               |and explain the new entry in review.""".stripMargin
          )
      }
    },
    writeArchitectureBaseline := {
      val violations = ArchitectureChecks.collect((ThisBuild / baseDirectory).value / "src")
      ArchitectureChecks.writeBaseline(architectureBaselineFile.value, violations)
      streams.value.log.info(
        s"architecture baseline written: ${violations.size} entries at ${architectureBaselineFile.value}"
      )
    },
    moduleGraphBaselineFile := (ThisBuild / baseDirectory).value / "project" / "module-graph-baseline.tsv",
    moduleAssignmentFile    := (ThisBuild / baseDirectory).value / "project" / "module-assignment.tsv",
    moduleGraphSelfTest := {
      try ModuleGraphSelfTest.run()
      catch {
        case failure: Throwable =>
          streams.value.log.error(s"moduleGraphSelfTest: ${failure.getMessage}")
          throw failure
      }
      streams.value.log.info("moduleGraphSelfTest: decoder, graph, cycles and ratchet behave")
    },
    moduleGraph := {
      moduleGraphSelfTest.value
      (Compile / compile).value
      val documents = ModuleGraph.readDocuments(
        crossTarget.value / "meta" / "META-INF" / "semanticdb",
        (ThisBuild / baseDirectory).value
      )
      val report = ModuleGraph.report(documents, ModuleGraph.readAssignment(moduleAssignmentFile.value))
      IO.write(target.value / "module-graph.txt", report)
      streams.value.log.info(report)
    },
    toolkitReachFile := (ThisBuild / baseDirectory).value / "project" / "toolkit-reach.tsv",
    toolkitReachCheck := {
      ToolkitReach.selfTest()
      (Compile / compile).value
      val documents = ModuleGraph.readDocuments(
        crossTarget.value / "meta" / "META-INF" / "semanticdb",
        (ThisBuild / baseDirectory).value
      )
      ToolkitReach.check(documents, ToolkitReach.read(toolkitReachFile.value)) match {
        case None => streams.value.log.info("toolkitReachCheck: no new way to AWT or Swing")
        case Some(report) =>
          sys.error(
            s"""toolkitReachCheck failed.
               |
               |$report
               |
               |Take the type out of the Swing window's reach (a value of our own, converted in ui/terminal), or if you
               |deliberately accept it, run `sbt writeToolkitReach` and explain the new line in review.""".stripMargin
          )
      }
    },
    writeToolkitReach := {
      (Compile / compile).value
      val documents = ModuleGraph.readDocuments(
        crossTarget.value / "meta" / "META-INF" / "semanticdb",
        (ThisBuild / baseDirectory).value
      )
      val count = ToolkitReach.write(toolkitReachFile.value, documents)
      streams.value.log.info(s"$count ways to AWT or Swing written to ${toolkitReachFile.value}")
    },
    moduleGraphCheck := {
      toolkitReachCheck.value
      moduleGraphSelfTest.value
      (Compile / compile).value
      val documents = ModuleGraph.readDocuments(
        crossTarget.value / "meta" / "META-INF" / "semanticdb",
        (ThisBuild / baseDirectory).value
      )
      ModuleGraph.check(
        documents,
        ModuleGraph.readBaseline(moduleGraphBaselineFile.value),
        ModuleGraph.readAssignment(moduleAssignmentFile.value)
      ) match {
        case None => streams.value.log.info("moduleGraphCheck: no new upward module edges")
        case Some(report) =>
          sys.error(
            s"""moduleGraphCheck failed.
               |
               |$report
               |
               |Break the edge, or if you deliberately accept it, run `sbt writeModuleGraphBaseline`
               |and explain the new entry in review.""".stripMargin
          )
      }
    },
    writeModuleGraphBaseline := {
      (Compile / compile).value
      val documents = ModuleGraph.readDocuments(
        crossTarget.value / "meta" / "META-INF" / "semanticdb",
        (ThisBuild / baseDirectory).value
      )
      val edges = ModuleGraph
        .upwardEdges(ModuleGraph.fileGraph(documents), ModuleGraph.readAssignment(moduleAssignmentFile.value))
      ModuleGraph.writeBaseline(moduleGraphBaselineFile.value, edges)
      streams.value.log.info(
        s"module-graph baseline written: ${edges.size} entries at ${moduleGraphBaselineFile.value}"
      )
    },
    generateThirdPartyNotices := {
      val target = (ThisBuild / baseDirectory).value / "THIRD-PARTY-NOTICES.md"
      IO.write(target, thirdPartyNotices.value)
      streams.value.log.info(s"wrote $target")
    },
    checkThirdPartyNotices := {
      val committed = IO.read((ThisBuild / baseDirectory).value / "THIRD-PARTY-NOTICES.md")
      if (committed != thirdPartyNotices.value)
        sys.error("THIRD-PARTY-NOTICES.md is out of date. Run `sbt generateThirdPartyNotices` and commit the result.")
      streams.value.log.info("checkThirdPartyNotices: notices cover every runtime module")
    },
    realBoundaryTest := (Test / testOnly)
      .toTask(
        " com.serenity.lsp.LspConnectionRealSocketIntegrationSpec com.serenity.ui.tui.TerminalShellRealSignalIntegrationSpec"
      )
      .value,
    sdlNativeTest := (Test / testOnly)
      .toTask(" com.serenity.ui.sdl.SdlNativeSuite")
      .value,
    heapMeasurementTest := (Test / testOnly)
      .toTask(
        " com.serenity.perf.FootprintBenchmarksSpec com.serenity.rope.RopeDiffAllocationSpec" +
          " com.serenity.rope.RopeEqualityAllocationSpec com.serenity.spellcheck.AffixedWordListBuildAllocationSpec" +
          " com.serenity.ui.skia.SkiaAdvancesMemoSpec com.serenity.lsp.LspManagerDocumentRetentionSpec" +
          " com.serenity.testkit.HangBoundSpec com.serenity.SkiaFramePixelReadsSpec" +
          " -- -n com.serenity.testkit.HeapMeasurementTest"
      )
      .value,
    headlessAwtTest := (Test / testOnly)
      .toTask(" com.serenity.ui.terminal.AwtScreenInfoSpec -- -n com.serenity.testkit.HeadlessAwtTest")
      .value
  )

// The aggregate: it has no sources and no outputs of its own, and `app` is the project that owns every artifact. A
// task defined only on `app` still runs from here (aggregation); an input task such as `Test / runMain` does not, so
// say `app/Test/runMain`. Later modules join the aggregate.
lazy val root = (project in file("."))
  .aggregate(app)
  .disablePlugins(sbtassembly.AssemblyPlugin, com.github.sbt.sbom.BomSbtPlugin)
  .settings(
    name := "serenity-root",
    // Beside the app's target, not inside it: the app's `clean` deletes all of target/ but its own streams, and `clean`
    // runs both projects' cleaning at once, so the root's streams vanished while it was writing them.
    target := (ThisBuild / baseDirectory).value / "target-root",
    // It sits at the repository root, where sbt would otherwise find src/ and compile it a second time, without the
    // dependencies.
    Compile / unmanagedSourceDirectories   := Nil,
    Compile / unmanagedResourceDirectories := Nil,
    Test / unmanagedSourceDirectories      := Nil,
    Test / unmanagedResourceDirectories    := Nil
  )

// Runs only the two real-OS-boundary specs (a real loopback socket, a real OS signal delivered via
// sun.misc.Signal.raise) that `sbt test` excludes -- see RealBoundaryTest's doc comment for why they must stay out
// of the fast parallel suite. Named directly rather than by tag, since `Test / test`'s "-l" exclusion above does not
// apply to `testOnly`.
lazy val realBoundaryTest = taskKey[Unit]("Run the real-OS-boundary integration specs excluded from `sbt test`")

// Runs the tests that read the whole JVM heap or force full collections (see HeapMeasurementTest) on their own, so no
// other suite allocates or stalls on their forced collections while they run. `-n` keeps it to the tagged tests: the
// rest of those suites already run in `sbt test`. HeapMeasurementSuitesSpec holds this list to the tagged suites.
lazy val heapMeasurementTest = taskKey[Unit]("Run the heap-measurement specs excluded from `sbt test`")

// Runs the specs that load the real libSDL3 through the FFM binding (#2380): on SDL's dummy video driver, and, for the GL
// specs, on its offscreen driver, which needs Mesa's EGL. The library is a build product
// (ci/sdl3/build-sdl3.sh), so `sbt test` leaves them out; hand the directory holding libSDL3.so.0 to the sbt JVM:
// `sbt -Dserenity.sdl3.library.path=<dir> sdlNativeTest`.
lazy val sdlNativeTest = taskKey[Unit]("Run the specs that load the real libSDL3, excluded from `sbt test`")

// Rewrites src/test/resources/perf/frame-counts.tsv, the counts FrameCountRatchetSpec compares every run with. The spec
// never writes the file; changing a count is this explicit command, committed with the change that moved it.
addCommandAlias(
  "writeFrameCountBaseline",
  "app/Test/runMain com.serenity.perf.FrameCountBaseline ../../src/test/resources/perf/frame-counts.tsv"
)

// Rewrites src/test/resources/text-measure/baseline.tsv, the AWT text measurements TextMeasureBaselineSpec compares
// every run with. The spec never writes the file; changing a number is this explicit command (#2660 item 2).
addCommandAlias(
  "writeTextMeasureBaseline",
  "app/Test/runMain com.serenity.ui.layout.TextMeasureBaseline ../../src/test/resources/text-measure/baseline.tsv"
)

// Runs the tests that are only true on a headless JVM (see HeadlessAwtTest), which `sbt test` excludes because every leg
// of it has a display. Start sbt with -Djava.awt.headless=true; the tests fail, not cancel, on a JVM that is not.
lazy val headlessAwtTest = taskKey[Unit]("Run the headless-AWT specs excluded from `sbt test`")
