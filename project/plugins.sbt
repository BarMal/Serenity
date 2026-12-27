addSbtPlugin("org.scalameta"   % "sbt-scalafmt"    % "2.5.2")
addSbtPlugin("ch.epfl.scala"   % "sbt-scalafix"    % "0.12.1")
addSbtPlugin("com.eed3si9n"    % "sbt-assembly"    % "2.3.1")
addSbtPlugin("org.wartremover" % "sbt-wartremover" % "3.6.1")
addSbtPlugin("com.github.sbt"  % "sbt-dynver"      % "5.1.1")
addSbtPlugin("com.github.sbt"  % "sbt-sbom"        % "0.6.0")

// ArchivableLambdas rewrites the assembled jar's lambda call sites (#2422). Pinned rather than taken from sbt-assembly's
// own ASM, so a plugin bump cannot change which class files the rewrite can read.
libraryDependencies += "org.ow2.asm" % "asm" % "9.8"
