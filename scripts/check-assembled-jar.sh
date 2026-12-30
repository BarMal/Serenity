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

# Lazy vals compiled by Scala 3.0 to 3.7 -- most of the libraries in the jar -- go through scala.runtime.LazyVals$, which
# asked sun.misc.Unsafe for field offsets, so every launch on JDK 24 and later warned about it (#3225). The packaged jar's
# LazyVals$ asks com.serenity.runtime.LazyValHandles instead (project/LazyValsWithoutUnsafe.scala).
version_warnings="$(java -jar "$jar_path" --version 2>&1 >/dev/null)"
if grep -Fq "sun.misc.Unsafe" <<<"$version_warnings"; then
  echo "Launching the packaged app warns about sun.misc.Unsafe:" >&2
  echo "$version_warnings" >&2
  exit 1
fi
if ! denied="$(java --sun-misc-unsafe-memory-access=deny -jar "$jar_path" --version 2>&1)"; then
  echo "The packaged app does not launch when sun.misc.Unsafe's memory access is denied:" >&2
  echo "$denied" >&2
  exit 1
fi

# One lazy val of a library compiled before 3.8 (cats.Later's), forced by many threads at once through the patched
# LazyVals$ with Unsafe's memory access denied: it must be computed exactly once, and every field LazyVals$ asked about
# must have its own id.
cat > "$probe_dir/SerenityLazyValsProbe.java" <<'EOF_PROBE'
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

public class SerenityLazyValsProbe {
  public static void main(String[] args) throws Exception {
    int threads = 64;
    AtomicInteger computed = new AtomicInteger();
    cats.Later<Integer> later = new cats.Later<>(() -> { Thread.onSpinWait(); return computed.incrementAndGet(); });
    CountDownLatch start = new CountDownLatch(1);
    int[] seen = new int[threads];
    Thread[] forcing = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      int at = i;
      forcing[i] = new Thread(() -> {
        try { start.await(); } catch (InterruptedException e) { throw new IllegalStateException(e); }
        seen[at] = later.value();
      });
      forcing[i].start();
    }
    start.countDown();
    for (Thread thread : forcing) thread.join();
    if (computed.get() != 1) throw new IllegalStateException("The lazy val was computed " + computed.get() + " times");
    for (int value : seen) if (value != 1) throw new IllegalStateException("A thread saw " + value + ", not 1");
    if (!com.serenity.runtime.LazyValHandles.idsAreDistinct())
      throw new IllegalStateException("LazyValHandles gave two fields one id");
    System.out.println("lazy val forced once by " + threads + " threads; field ids distinct");
  }
}
EOF_PROBE
java --sun-misc-unsafe-memory-access=deny --class-path "$jar_path" "$probe_dir/SerenityLazyValsProbe.java"
