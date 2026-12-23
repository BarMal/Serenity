addSbtPlugin("org.scalameta"   % "sbt-scalafmt"    % "2.5.2")
addSbtPlugin("ch.epfl.scala"   % "sbt-scalafix"    % "0.12.1")
addSbtPlugin("com.eed3si9n"    % "sbt-assembly"    % "2.3.1")
addSbtPlugin("org.wartremover" % "sbt-wartremover" % "3.6.1")
addSbtPlugin("com.github.sbt"  % "sbt-dynver"      % "5.1.1")
addSbtPlugin("com.github.sbt"  % "sbt-sbom"        % "0.6.0")

// sbt-scalafmt downloads the scalafmt core that .scalafmt.conf names when it first formats, which no other task fetches,
// so the sbt cache CI restores never held it and every style run fetched it; on some runners that fetch failed on every
// attempt (#2464). Resolving it here, in a configuration nothing compiles against, puts it in that cache with the rest.
val ScalafmtCore = config("scalafmt-core").hide
ivyConfigurations += ScalafmtCore
libraryDependencies += {
  val version = IO
    .readLines(baseDirectory.value.getParentFile / ".scalafmt.conf")
    .collectFirst {
      case line if line.trim.startsWith("version") => line.split("=", 2)(1).trim.stripPrefix("\"").stripSuffix("\"")
    }
    .getOrElse(sys.error(".scalafmt.conf names no scalafmt version"))
  "org.scalameta" % "scalafmt-core_2.12" % version % ScalafmtCore
}

// ArchivableLambdas rewrites the assembled jar's lambda call sites (#2422). Pinned rather than taken from sbt-assembly's
// own ASM, so a plugin bump cannot change which class files the rewrite can read.
libraryDependencies += "org.ow2.asm" % "asm" % "9.8"
