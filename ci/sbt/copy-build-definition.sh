#!/usr/bin/env bash
# Copies a checkout's tracked sbt build definition to DESTINATION, keeping each file's path, so setup-java can key the sbt
# cache on it: setup-java hashes only files inside the workspace, and the perf base lives outside it.
# The pathspecs mirror setup-java's default sbt patterns (**/*.sbt, **/project/build.properties, **/project/**.scala,
# **/project/**.sbt), so a base equal to master gets master's own key.
# usage: ci/sbt/copy-build-definition.sh CHECKOUT DESTINATION
set -euo pipefail

checkout="$1"
destination="$(mkdir -p "$2" && cd "$2" && pwd)"

git -C "$checkout" ls-files -z -- \
  ':(glob)**/*.sbt' \
  ':(glob)**/project/build.properties' \
  ':(glob)**/project/*.scala' \
  ':(glob)**/project/*.sbt' |
  (cd "$checkout" && xargs -0 -r cp --parents -t "$destination")
