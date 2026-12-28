#!/usr/bin/env bash

set -euo pipefail

jar_path="${1:?usage: $0 path/to/Serenity.jar}"

if [[ ! -f "$jar_path" ]]; then
  echo "Assembled JAR does not exist: $jar_path" >&2
  exit 1
fi

service_descriptor="META-INF/services/org.slf4j.spi.SLF4JServiceProvider"
if ! jar tf "$jar_path" | grep -Fxq "$service_descriptor"; then
  echo "Assembled JAR is missing $service_descriptor" >&2
  exit 1
fi

for bundled in META-INF/serenity/LICENSE META-INF/serenity/THIRD-PARTY-NOTICES.md fonts/OFL.txt; do
  if ! jar tf "$jar_path" | grep -Fxq "$bundled"; then
    echo "Assembled JAR is missing $bundled" >&2
    exit 1
  fi
done

signature_blocks="$(jar tf "$jar_path" | grep -Ei '^META-INF/[^/]+\.(SF|RSA|DSA|EC)$' || true)"
if [[ -n "$signature_blocks" ]]; then
  echo "Assembled JAR contains signature blocks that cannot survive relocation:" >&2
  echo "$signature_blocks" >&2
  exit 1
fi

probe_dir="$(mktemp -d)"
trap 'rm -rf "$probe_dir"' EXIT

# An executable jar grants native access from its manifest, so `java -jar Serenity.jar` stays free of the JDK's warning
# on every native library load.
absolute_jar="$(cd "$(dirname "$jar_path")" && pwd)/$(basename "$jar_path")"
(cd "$probe_dir" && jar xf "$absolute_jar" META-INF/MANIFEST.MF)
if ! tr -d '\r' < "$probe_dir/META-INF/MANIFEST.MF" | grep -Fxq "Enable-Native-Access: ALL-UNNAMED"; then
  echo "Assembled JAR manifest does not grant native access (Enable-Native-Access: ALL-UNNAMED)" >&2
  exit 1
fi

cat > "$probe_dir/SerenitySlf4jProbe.java" <<'EOF'
import org.slf4j.ILoggerFactory;
import org.slf4j.LoggerFactory;

public class SerenitySlf4jProbe {
  public static void main(String[] args) {
    ILoggerFactory factory = LoggerFactory.getILoggerFactory();
    String implementation = factory.getClass().getName();
    if (!implementation.equals("ch.qos.logback.classic.LoggerContext")) {
      throw new IllegalStateException("Expected Logback, found " + implementation);
    }
    System.out.println(implementation);
  }
}
EOF

probe_output="$(java --class-path "$jar_path" "$probe_dir/SerenitySlf4jProbe.java" 2>&1)"
if grep -Fq "No SLF4J providers were found" <<<"$probe_output"; then
  echo "$probe_output" >&2
  exit 1
fi

printf '%s\n' "$probe_output"

# Cats Effect registers its metrics as management beans before the app runs, which starts the JVM's management server and
# costs about 50 ms of every launch (#2422). The packaged jar leaves them out (project/QuietCatsEffect.scala).
loaded_classes="$(java -Xlog:class+load -jar "$jar_path" --version)"
if ! grep -Fq "cats.effect.IOApp " <<<"$loaded_classes"; then
  echo "The class loading log of --version does not show Cats Effect, so it cannot show the management server either" >&2
  exit 1
fi
if grep -Fq "com.sun.jmx.mbeanserver.JmxMBeanServer " <<<"$loaded_classes"; then
  echo "The packaged app starts the JVM's management server as it launches" >&2
  exit 1
fi
