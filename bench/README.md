# Laptop benchmark

The app-level benchmark behind the A/B/C comparisons in #1798 and #1812. It must run on the target laptop (Intel UHD 620, Hyprland/XWayland, 2x scale), because CI is 5-7x faster than that hardware and understates what users feel.

## Getting prebuilt jars (the laptop never builds)

The laptop is too slow to build, so the manual `bench-artifacts.yml` workflow builds everything on GitHub Actions. It packs one artifact, `bench-<7-char sha>`, containing:

- `Serenity.jar`, the app, from the same `sbt assembly` as a normal build;
- `serenity-perf.jar`, a fat jar of the Test classpath, so `com.serenity.perf.*` runs with plain `java`;
- `bench/`, these scripts;
- `MANIFEST.txt`, with the commit, the build JDK and the exact run commands;
- with `spike_ref`: `spike/serenity-spike.jar` (Skiko and its linux-x64 native runtime included) and the spike's `README.md`.

```bash
gh workflow run bench-artifacts.yml -R BarMal/Serenity -f ref=<sha> [-f spike_ref=spike/skiko-renderer]
gh run list -R BarMal/Serenity --workflow=bench-artifacts.yml -L 1   # note the run id
gh run watch <run-id> -R BarMal/Serenity
gh run download <run-id> -R BarMal/Serenity -n bench-<sha> -D bench-<sha>
cd bench-<sha> && cat MANIFEST.txt
```

`ref` may be any branch, tag or SHA, including commits from before the workflow existed: the Test-jar settings live in `bench/ci/perf-assembly.sbt` and are copied into the checkout only for that run. Artifact zips lose the executable bit, so call scripts through `bash` (or `chmod +x bench/*.sh`). Run every command below from the unpacked directory. `<sha>` in the artifact name is the first 7 characters of the commit; the run uploads only this artifact, so `gh run download <run-id>` without `-n` fetches it too.

`bench-artifacts.yml` also runs nightly on master. `bench/pull_nightly.py` downloads the newest of those bundles on a timer, runs the machine's benchmarks and compares with the previous night: see `docs/nightly-bench-pull.md`.

## Running the laptop benchmark

It launches the jar with an isolated `-Duser.home`, so your real `~/.serenity` is never touched, then drives a fixed xdotool input script against a 300-paragraph lorem document. Segments: settle 10s, 400 characters at about 20/s (`xdotool type --delay 100` leaves 50 ms between them), a 200-character burst, 20x PageDown and PageUp, 30 wheel steps, 50x Down and Up. It collects the `[FRAME]` timing lines (`ui.render.frame_timing`) and reports the median p50 and p95 per phase over 3 runs.

```bash
python3 bench/gen-lorem.py > bench/lorem-bench.txt
nix-shell -p xdotool wmctrl python3 xorg.xwininfo --run "bash bench/bench-laptop.sh $PWD/Serenity.jar <label>"
```

The in-process benchmarks run the same way; the argument is a name-prefix filter:

```bash
java -cp serenity-perf.jar com.serenity.perf.PerformanceBenchmarks laptop.
```

Results land in `bench/bench-results/<label>-*.txt`. Keep the CPU governor and power source the same across labels (baseline A used `powersave` on AC), and leave the keyboard and mouse alone while it runs, since the input is injected into the focused window.

`BENCH_JAVA_OPTS` passes JVM options to every launch and is recorded in the conditions file, for example
`BENCH_JAVA_OPTS="-Xlog:gc:file=$PWD/gc-%p.log:uptime -Dskiko.fps.longFrames.show=true -Dskiko.fps.longFrames.millis=20"`
(`%p` is the JVM's process id, so each run gets its own GC log; without it the JVM rotates the previous run's log away). `-Dserenity.skia.layerFrames=picture` makes the Skia layer replay recorded pictures on the event thread instead of drawing CPU-painted images (the default since #2618); compare it with the default by the `edt-lag` and `key_to_screen` figures. Each run's whole app log and stdout are
kept beside its run file as `<label>-run<N>.applog` and `.stdout`, so the per-key `[LATENCY]` lines and anything Skiko
prints are there afterwards. A JVM that is still alive after the quit key (it has been seen to log `Quitting` and then never exit) is thread-dumped to
`<label>-run<N>.threads`, sent SIGTERM and, after `BENCH_QUIT_GRACE` seconds (15), killed, so one hang costs seconds and
leaves a stack instead of blocking the batch. The conditions file also records each monitor's mode with its refresh rate and scale
(`hyprctl`) and the OpenGL renderer (`glxinfo -B`) when those tools exist. The adapter the app's own Skia layer runs on, which is what decides GPU versus software, is the `device=` part of the app log's `[RENDER] skia layer renderApi=... device=...` line (the name Skiko reports; `Software` for the software renderer), kept in each run's `.applog`; `glxinfo` describes the shell's OpenGL, not necessarily the JVM's.

`bench-laptop.sh` sources `bench/bench-lib.sh` (keep the two together). It finds the app's log under either `$HOME/.local/state/serenity/` or `$HOME/.serenity/`, reads AC power from whichever `AC*` supply reports it, and exits non-zero when no run produced a `[FRAME]` timing line, so a batch of failed launches is not mistaken for a result. `scripts/test_bench_laptop.py` covers these.

The run's output records how the quit key was sent and how many `[STATE MODAL]` lines the app logged; the run types text first, so a `ctrl+q` that reaches the app raises the unsaved-changes modal instead of quitting, and it is the `SIGTERM` in `stop_app` that ends it. A JVM still alive after `SIGTERM` is reported as `HUNG:` in the run's output, and its `stdout.log` and app log are copied beside the thread dump as `<label>-run<N>-hang.stdout.log` and `-hang.app.log` (#2507).

## Time to first frame of a packaged image

`bench/ttfw.py <launcher> <runs> <label> [warm-up-runs]` launches a packaged app image with `--smoke-test --safe-mode` and reports the median wall time to the first painted frame (the `SERENITY_SMOKE_READY` line) and to exit. It needs a display and the image from a `desktop-release.yml` run (artifact `Serenity-linux-x64`, the zip of `dist/Serenity`); the laptop does not build. The warm-up run is discarded, which lets an AppCDS image write its archive.

### Start-up as benchmark rows (#2420)

`bench/startup.py <launcher> <runs> [--discard N] [--csv out.csv]` writes `startup.cold.first_frame` and `startup.warm.first_frame` in the `PerformanceBenchmarks` CSV layout, so `check_perf_regression.py`, `compare_perf_runs.py` and `abba_compare.py` read them like any other row. Warm starts the image with its AOT cache, cold with the cache moved aside (the OS file cache is warm for both); launches alternate so drift falls on both. The first `--discard` launches per mode (default 1) are not in the rows; their count is recorded as `context,discarded_runs,N` and their times as `context,discarded_warm_ms,...` and `context,discarded_cold_ms,...`, so a first-launch penalty stays visible. With `--interactive` it launches with the hidden `--startup-probe` flag instead: the app injects one key after its first frame and prints `SERENITY_PROBE_INTERACTIVE` once that key has been painted, so one launch yields `startup.*.first_frame` and `startup.*.interactive`. The interactive launch opens the fixture note, so the key is typed into a document (without one the start page has focus, where a letter is a workflow shortcut that changes nothing; interactive numbers from before #2422's fix measured that), and its `first_frame` is a launch with a file. With `--session` it also sets `startup.on_launch = last-session`, so the session opens at launch and the key lands in its document. It uses `--safe-mode` like `ttfw.py`, so it is the floor for first frame: session restore, language servers and the dictionary are not on this path. With `--normal` it also writes `startup.normal.first_frame` (and `startup.normal.interactive` with `--interactive`): the launch a user makes, with the AOT cache and without `--safe-mode`, so config, session and theme loading are on the path. Each normal launch runs in a home made for it and removed afterwards (`HOME`, and `user.home` through `JAVA_TOOL_OPTIONS` since Java reads it from the password database, with the XDG directories left to default under it and the probe's isolation marker in it), so it never touches a real profile; launches go warm, cold, normal in turn. A fresh home holds no session, so this is a first launch. With `--session` it also writes `startup.returning.first_frame` (and `.interactive`): the same kind of launch into a home whose session an earlier, untimed launch saved after opening two fixture files written there (a Markdown note and a Scala source), which is where a returning user starts; launches go warm, cold, normal, returning. In the container (8 runs, p50) warm was 1176 ms, normal 1293 ms and returning 1569 ms (#2422). With `--configured` it also writes `startup.normal_configured.first_frame` and `startup.returning_configured.first_frame` beside the rows it twins: the same launches into a home with a user's `config.conf` (`docs/default-config.conf`, which the app writes in full when it saves the config, plus three changed settings). The plain rows keep a home with no config, which skips reading and migrating one; a real launch with a config took about 250 ms longer to its window.

### How much start-up varies (#2420)

`bench/startup-variance.sh <app-image> <runs-per-round> <out-dir>` runs `ttfw.py` in six rounds ordered warm, cold, cold, warm, warm, cold, so drift falls on both modes alike. "Cold" means the image's AOT cache is moved aside (the OS file cache stays warm). `bench/startup-spread.py` pools the rounds into n, median, coefficient of variation and max/min per mode. The manual `startup-variance.yml` workflow runs it on a GitHub runner against the Linux image of a Desktop Package Check run (`image_run_id`), to decide whether start-up rows can gate in CI or only track a trend.

### ABBA over two images (#2420)

`bench/abba-startup.sh <A-launcher> <B-launcher> <out-dir> [runs]` is `abba.sh` for start-up: it runs `startup.py` against the two images' launchers in the order A B B A A B B A, writes `a-1..4.csv` and `b-1..4.csv`, and applies the protocol's blocking rule with `scripts/abba_compare.py`. The time floor is 100 ms (`ABBA_STARTUP_MIN_DELTA_MS`; `abba_compare.py --time-delta-ms`), not the 0.03 ms of the in-process rows, which would block on noise at a start-up scale. The 100 ms is a guess, not a measurement: two runs of one commit on a GitHub runner differed by 77 ms (warm) and 114 ms (cold), and nothing has been measured on the laptop, so run an A/A there before trusting it. Set `ABBA_STARTUP_REPORT_ONLY=1` for a CI job: findings become `::warning::` lines and the script exits 0 whatever happens, because start-up is tracked as a trend on CI and only the laptop run gates. Both images need a trained AOT cache. Build the two images from the merge base and the candidate with `desktop-release.yml`.

## Opening a large project (#2420)

`index.walk.cold.100k` and `index.walk.warm.100k` time `ProjectFileIndex.listing` (what "Go to File" does) over a synthetic tree: from a fresh index (a full walk, the first open) and from one that already walked it (a revalidation, every later open). They are `PerformanceBenchmarks` rows, so the paired-ratio gate judges them like the others; run just these with `java -cp serenity-perf.jar com.serenity.perf.PerformanceBenchmarks index.walk.`. The tree is written the first time a row needs it. Warm-up (1) and iteration counts (5 cold, 20 warm) are the runner's mechanics, not targets.

`SyntheticProjectTree` (test scope) writes the tree deterministically from a seed: 100,000 visible files in 10,000 directories is the size in #2420. Depth 8 and the log-normal spread of files per directory (sigma 1.6) were fitted to four real trees measured on 2026-10-30: deepest file 6 to 9 levels, median files per directory 0.11 to 0.28 of the mean (sigma 1.6 gives 0.28). The counts of ignored directories (20 roots, 50 files each) and rule-ignored files (500) are assumptions, not measurements: the real trees had none, and the walker never reads them, so they only change how long the tree takes to write.

## Typing while a project is indexed (#2420)

`com.serenity.perf.TypingWhileIndexingProfile` types the same keystrokes idle and while cold walks of the 100,000-file tree run back to back on other threads, in idle, loaded, loaded, idle blocks so drift falls on both alike. It reports `count`, `p50_ms`, `p95_ms` and `max_ms` per mode, the loaded/idle ratios and how many walks finished while typing. A keystroke here is the edit plus the damaged frame drawn for it: the in-process part of input-to-paint, so a lower bound on what a user sees. It needs a display.

```bash
java -cp serenity-perf.jar com.serenity.perf.TypingWhileIndexingProfile            # --keys=300 --pace-ms=100 --warmup-keys=200 --small
```

On a runner use the manual `typing-while-indexing.yml` workflow (it must be on master to dispatch). Defaults: 100 ms between keys is the 10 keys per second `bench-laptop.sh` types at; 300 keys per block and 200 warm-up keys are how long to measure for, not targets. **There is no threshold on purpose.** The proposal's "p95 at most 1.5x idle" was a guess, and the standing rule (#2028) is that a guess is not a bound. Once there are numbers from the laptop and a runner, with their spread, the owner can decide whether and where it gates. No numbers have been taken yet.

## Per-keystroke latency trace

`[FRAME]` reports each phase's percentiles over its own population (every frame, every input chain), so its p50s do not add up to `input-to-paint`. `ui.render.latency_trace = true` (default off) follows each keystroke instead and logs one line per painted keystroke, then a summary every 5 seconds:

```
[LATENCY] seq=41 when_to_edt=3 edt_to_enqueue=0.01 queue=0.21 dispatch=0.08 apply=4.90 damage=0.31 frame_wait=0.00 pacing_wait=7.95 pre_render=0.05 render=14.80 publish_to_paint=12.40 paint=2.90 total=43.61 ms
[LATENCY] summary window=5.0s keys=48 unpainted=0 | when_to_edt p50=... p95=... | ... | total p50=... p95=... | key_to_screen p50=... p95=... ms
```

The stages run back to back, so they add up to `total`: the event thread receiving the key to queueing it (`edt_to_enqueue`), waiting for the input loop (`queue`), the batch's earlier work before its dispatch (`dispatch`), applying it (`apply`), diffing and emitting damage (`damage`), waiting for the render loop to start a fast frame, including a frame already under way (`frame_wait`), the frame deadline (`pacing_wait`), the resize check before the frame reads the model (`pre_render`), drawing until the image is published (`render`), waiting for Swing to start painting it (`publish_to_paint`) and the paint itself (`paint`). `when_to_edt` is the wall-clock gap from the OS event time (`KeyEvent.getWhen`) to the event thread, outside `total`; `key_to_screen` adds it to each keystroke's `total` before taking the percentiles, which is what the user waited (a percentile of sums, not the sum of percentiles). Nothing after `paintComponent` returns (Swing's back-buffer blit, the compositor) is visible to the app. `unpainted` counts keystrokes whose frame changed nothing on screen. The per-keystroke lines are written in a batch with each summary.

To trace a bench run, add `ui.render.latency_trace = true` to the config `bench-laptop.sh`'s `run_once` seeds (next to `ui.render.frame_timing = true`), and keep the lines before the script deletes its isolated home, for example by adding `grep "\[LATENCY\]" "$log_file" >> "$out" || true` beside its `[FRAME]` grep. Outside the script, set it in the `config.conf` the jar reads and use `~/.serenity/serenity.log`. Then summarise:

```bash
python3 bench/latency-summary.py bench/bench-results/<label>-run1.txt
```

It prints p50/p95/max per stage over every keystroke, and each stage's share of the summed p50s.

## Profiling the per-keystroke state path with JFR

`com.serenity.perf.TypingProfile` (test scope, not run by CI) replays one keystroke scenario against a live `StateManager` so a Java Flight Recorder recording has enough samples to show where the time goes. Scenarios: `typing_random`, `typing_long_paragraph`, `cold_typing`, `move_down_up`, `page_down_up`; the second argument is seconds (keys for `cold_typing`). Flags: `--warmup-s=10` (warm-up before timing), `--pace-ms=100` and `--warm-ms=0` (`cold_typing` only: pause between keys, and a startup warm-up burst on a separate `StateManager` first) and `--real-warm-ms=0` (`cold_typing` only: runs the app's own `StartupWarmUp.run`, offscreen frames included, and stops it after that many ms as a first keystroke would; needs a display).

```bash
# 1. Record a scenario (the editor needs a display; on a headless box wrap it in xvfb-run -a)
java \
  -XX:StartFlightRecording:filename=typing_random.jfr,settings=profile,jdk.ExecutionSample#period=1ms \
  -cp serenity-perf.jar com.serenity.perf.TypingProfile typing_random 30

# 2. Aggregate: phase shares, then the top self and inclusive frames
python3 bench/jfr-aggregate.py typing_random.jfr --top 20
```

On a machine that does build, `-cp "$(sbt -batch "export app/Test/fullClasspath" | tail -1)"` replaces `-cp serenity-perf.jar`.

`TypingProfile` also prints `RESULT` lines (p50, p95, mean ms per event and allocated bytes per event); `cold_typing` prints the mean and p95 per keystroke bucket (1-50, 51-100, 101-200, 201-400, 401-600) and runs in a fresh JVM with no warm-up, for example `... TypingProfile cold_typing 300 --pace-ms=100 --warm-ms=1500`.

The numbers are only comparable like-for-like: on the same machine, with the same JVM flags. Run the laptop recording with exactly the flags above, and do not compare it with a CI or workstation recording.

## Key to screen, per backend

`bench/key-to-screen-abba.sh <jar> <label>` runs `bench-laptop.sh` as skia-raster, skia, skia, skia-raster (each its usual 3 runs, with `--renderer=<backend>` and `ui.render.latency_trace = true`) and reduces the tagged `[LATENCY] summary` and `[FRAME]` lines with `bench/key_to_screen_summary.py`: p50 and p95 of each keystroke's `total`, and of `input-to-paint`, per backend.

```bash
nix-shell -p xdotool wmctrl python3 xorg.xwininfo --run "bash bench/key-to-screen-abba.sh $PWD/Serenity.jar <label>"
```

### Which JDK launches the jar

The jar needs JDK 25. `bench-laptop.sh` launches it with `java` from `PATH` unless `BENCH_JAVA` names another, checks the version first and stops before any launch when it is older (under JDK 21 every run only timed out waiting for the first render). On a machine whose default `java` is older:

```bash
BENCH_JAVA=/path/to/jdk-25/bin/java nix-shell -p xdotool wmctrl python3 xorg.xwininfo --run "bash bench/key-to-screen-abba.sh $PWD/Serenity.jar <label>"
```

`nix-shell` keeps the environment it is started from, so the variable reaches the script; the conditions file records the path and its `-version`. On NixOS the JVM also needs the libraries of `DEVELOPMENT.md` ("Skia on NixOS") on `LD_LIBRARY_PATH`, set the same way.

### The SDL3 benchmark loop beside Swing (Stage A3, #2380): a diagnostic

Stage A is judged on the whole application, by `bench/sdl-app-abba.sh` ("The application's two windows: the Stage A verdict", below), not by this comparison (owner decision, #2618 comment 8096414696). Its SDL3 arm is a benchmark's own loop, with no caret and its own document, so it is kept to break a difference down, not to decide one.

`bench/stage-a3.sh` runs the SDL3 arm (keys typed by the compositor, vsync on and then off) and the Swing arm at one window size, and prints both side by side. From the unpacked `bench-<sha>` directory, with `LD_LIBRARY_PATH` set as in `DEVELOPMENT.md` ("Skia on NixOS"):

```bash
SDL3_LIB_DIR=/directory/holding/libSDL3.so.0 BENCH_JAVA=/path/to/jdk-25/bin/java \
  nix-shell -p wtype xdotool wmctrl python3 xorg.xwininfo \
  --run "bash bench/stage-a3.sh $PWD/Serenity.jar $PWD/serenity-perf.jar <label>"
```

The same comparison through the whole application is the renderer trial, timed in both windows by the app's own stamps: the SDL3 window's screen cannot be read on Wayland, so `-Dserenity.trial.clock=in-app` makes the Swing window use the same clock. Each run prints one `RENDERER_TRIAL` line, with `"clock":"in-app"`. A Swing run's line names the renderer it drew with as `backend`; an SDL3 run's says `"window":"sdl3"` instead, as that window draws with its own GL presenter (`renderApi` and `device` say which). Run it the same way, in alternating order:

```bash
for window in sdl3 swing sdl3 swing; do
  "$BENCH_JAVA" --enable-native-access=ALL-UNNAMED -Dserenity.trial.clock=in-app \
    -Dserenity.sdl3.library.path="$SDL3_LIB_DIR" -jar Serenity.jar \
    --window-host="$window" --renderer-trial=layer+image --safe-mode | grep RENDERER_TRIAL
done
```

The SDL3 window draws and swaps on a render thread of its own, except on Mesa's software renderers (llvmpipe, softpipe, swrast), where it keeps them on the thread that takes events; the `[WINDOW]` log line says which as `render_thread=`. `-Dserenity.sdl.renderThread=separate` or `=shared` forces either. To compare the two on a machine, run its trial in burst mode both ways, alternating. `-Dserenity.trial.burst=30` adds a `burst` block to each line: 60 bursts of 30 keys, 5 ms apart:

```bash
for threading in shared separate shared separate shared separate; do
  "$BENCH_JAVA" --enable-native-access=ALL-UNNAMED -Dserenity.trial.burst=30 \
    -Dserenity.sdl.renderThread="$threading" -Dserenity.sdl3.library.path="$SDL3_LIB_DIR" -jar Serenity.jar \
    --window-host=sdl3 --renderer-trial=layer+image --safe-mode | grep RENDERER_TRIAL
done
```

Compare `lastKeyP50Ms`, `worstKeyP50Ms`, `lastKeyP95Ms` and `drainP95Ms` across the three runs of each. Why the default follows the renderer (#3034):

- **GPU: separate.** On the laptop (Intel UHD 620, Hyprland, 2x scale), three rounds each: a burst's slowest key 109.7 ms against 132.4 ms at the median (-17%, the rounds' ranges do not overlap), its last key 80.2 ms against 90.9 ms (-12%, no overlap), typing 77.1 ms against 90.5 ms at the 95th percentile (-15%). Drain, page-down and full redraw moved by 5% or less (comment 8069231417).
- **Software renderer: shared.** On four cores saturated by llvmpipe, `separate` took about 4 ms off a burst's last key at the median but added up to 12 ms at the 95th percentile: the render thread competes with the rasteriser's own threads for the cores. With two cores left free it won on both.

It leaves 15 seconds (`BENCH_START_DELAY`) to go to an empty workspace. It prints `STOPPED:` and the reason, and exits non-zero, when the arms' windows differ (checked before any key is typed), the benchmark does not have the focus, a typed key never arrives, or a window changes size. It applies no pass bar. The sections below say how its parts work.

It prints two comparisons:

- **Steady typing only** is the like-for-like one. Every arm is typed the same 240 keys (40 of them warm-up) by `wtype`, one every 100 ms, with one more key to flush the last. Each arm runs three times, in alternating order. Each run is one pool of 200 keys, and an arm is the median of its runs. The lines under the table say how far each SDL3 arm is from each Swing one. The nearest ends to compare are `swing skia` (the end of Skiko's draw cycle) and SDL3 (the swap returning): on OpenGL both come after the buffer swap. `swing skia-raster` ends with the canvas paint, which leaves out whatever puts that paint on the screen.
- **Arms side by side** sets the same SDL3 runs against the older mixed script (typing at about 20/s, a burst, paging, wheel and arrows; the median of 5-second windows). It is kept so that runs can be compared with earlier ones, not to compare the arms.

Three differences remain in the steady runs. The SDL3 arm draws no caret. It has its own generated prose with the cursor in the middle, where the Swing arm has `lorem-bench.txt` with the cursor where the click landed. And Swing does not wait for vsync unless `ui.render.skia_vsync` is on, so its nearest partner is SDL3 at swap interval 0.

`BENCH_STEADY=1` is how `bench-laptop.sh` does the Swing side, and `BENCH_RUNS` (1 to 3, default 3) sets its launches. A run that did not paint every key it was typed fails.

### The application's two windows: the Stage A verdict (#2380)

This is the run Stage A is judged on (owner decision, #2618 comment 8096414696): both sides are the whole application, typed the same way. From the unpacked `bench-<sha>` directory, with `LD_LIBRARY_PATH` set as in `DEVELOPMENT.md` ("Skia on NixOS"):

```sh
SDL3_LIB_DIR=/directory/holding/libSDL3.so.0 BENCH_JAVA=/path/to/jdk-25/bin/java \
  nix-shell -p wtype xdotool wmctrl python3 --run "bash bench/sdl-app-abba.sh $PWD/Serenity.jar <label>"
```

It writes `bench/bench-results/<label>-size-run1.txt` (the Swing window's size, which both windows then use), then `<label>-sdl3-<N>-run1.txt` and `<label>-skia-<N>-run1.txt` for rounds 1 to 3, each with its `.applog` and `.stdout` beside it, and prints the comparison table last. Keep the whole `bench-results` directory and the printed table.

`bench/sdl-app-abba.sh` compares the application in its SDL3 window (`--window-host=sdl3`, natively on Wayland) with the same application in its Swing window through XWayland. It takes only the application jar:

```sh
SDL3_LIB_DIR=/directory/holding/libSDL3.so.0 BENCH_JAVA=/path/to/jdk-25/bin/java \
  bash bench/sdl-app-abba.sh $PWD/Serenity.jar <label>
```

Each window is launched three times, in alternating order, at the same size, with the same document and the steady typing above. Both sides are the whole application, so unlike the runs above neither is a benchmark's own loop: the caret, the document and the pacing are the same. A key's time runs from the stamp SDL gave it, or the time in the Swing key event, to the swap returning, or the end of Skiko's draw cycle. The Swing event time is in whole milliseconds; SDL's is in nanoseconds. Neither window waits for vsync unless `ui.render.skia_vsync` is on. It stops with `STOPPED:` and the reason when the windows differ in size, another window has the focus, or a key was not painted.

### Both arms at one window size

Each run file has a line saying what window the run really had, the X window's pixels as `xdotool getwindowgeometry` gives them:

```
[WINDOW] arm=swing backend=skia window=1480x1852px source=xdotool
```

`BENCH_WINDOW_PX=WIDTHxHEIGHT` asks the window manager for that size (`xdotool windowsize`) before the input starts. A tiling manager keeps the tile's size whatever is asked, and the run file then also says `size_mismatch: window is ...px, ...px was asked for`. The run goes on either way, unless `BENCH_WINDOW_STRICT=1` is set, which stops the script (status 3) before any input; otherwise it is the summary that refuses to compare. `BENCH_SIZE_ONLY=1` launches once, records the size and types nothing.

The SDL3 arm (`com.serenity.perf.SdlKeyToSwapBenchmark`) prints its window in its header (`[sdl3-key] header ... window=1480x1852px scale=2.0 ...`). With `-Dserenity.sdl3.window=granted` it asks for no size and keeps the one the compositor gives, so on a tiling compositor the way to one size for both is: run the SDL3 arm `granted` first, read `window=` from its header, and run the Swing arm with `BENCH_WINDOW_PX` set to it and the workspace arranged the same (the same tiles), so that its window gets the same tile. On a compositor that honours sizes, give both the same one (`-Dserenity.sdl3.window=WIDTHxHEIGHT` is in logical pixels, `BENCH_WINDOW_PX` in device pixels).

Give the SDL3 logs to the summary with the run files, or through `BENCH_SDL3_LOGS` to `key-to-screen-abba.sh`:

```bash
python3 -I bench/key_to_screen_summary.py bench/bench-results/<label>-*-run*.txt typed-swap1.log typed-swap0.log
```

When every window is the same size to within a pixel each way, it prints one row per arm (each Swing backend, each SDL3 swap interval) with the key latency and `render` split into `render_layout`, `render_draw` (without its flush), `render_flush`, `render_hand_over` (getting a frame to the thread that draws it and the answer back, which only an SDL3 application run has) and `render_other` (the rest of `render`). Otherwise it prints `size_mismatch: <arm> <size>; ...; the arms are not compared`, or `size_unknown` when a run file has no `[WINDOW]` line, and exits with status 2. It does the same, printing `unusable:`, for an SDL3 log that says keys were lost, the window changed size or a run failed. It applies no pass bar.

The two arms' key latencies are not the same interval: Swing's `key_to_screen` runs from the OS event time to the end of the paint or of Skiko's draw cycle, SDL3's `key_to_swap` from SDL's event timestamp to the swap returning. Under XWayland the X window's pixels are the JVM's drawing size only when the compositor does not scale X clients itself (Hyprland's `xwayland:force_zero_scaling` option); where it does, the Swing window is reported at its smaller, unscaled size and the summary reports the mismatch.

The clock is `System.nanoTime`, from the key's arrival at the AWT listener on the event thread to the end of the frame's presentation. For the Skia raster that is the end of the canvas paint; for the Skia layer it is the end of Skiko's draw cycle on the event thread (our callback, the replay on the GPU canvas, the flush and the swap), **not GPU completion and not display scan-out** (the lines say so with `presented=`). `when_to_edt` is the gap from `KeyEvent.getWhen` to the event thread, in wall-clock milliseconds on a time base the platform decides; it is shown on its own and is not part of `total`, but it is part of `key_to_screen` (and so of the `key-to-screen` columns of `key_to_screen_summary.py`). The OS input path and the display's scan-out are outside these figures.

### Running the Skia layer on OpenGL without a GPU (a container or CI)

Skiko refuses OpenGL on Linux when the GL renderer is Mesa's `llvmpipe` or `virgl` (its denylist in `isVideoCardSupported`), so under Xvfb the `skia` arm normally falls back to `SOFTWARE_FAST` and logs `Cannot create Linux GL context`. Mesa's other software driver is not on that list: with `GALLIUM_DRIVER=softpipe` (and Xvfb, `libgl1-mesa-dri`) the app's log shows `[RENDER] skia layer renderApi=OPENGL device=softpipe`, so the Skia layer's real OpenGL path (context, swap, and its release on quit) runs. It is slow, so use it for behaviour such as quitting (#2793), not for timings.

```bash
GALLIUM_DRIVER=softpipe xvfb-run -a -s "-screen 0 1920x1200x24" java -jar Serenity.jar --gui --renderer=skia
```

## Scaling with many open files and split panes (#2478)

`bench/bench-scaling.sh <jar> <label> <a|b|c|d> [skia|skia-raster]` is the laptop side of the harness rows that ask how
performance scales: `a` ctrl+Tab through 1 and through 20 open files, `b` typing, PageDown and the wheel with 1, 2 and 4
panes (a different file in each), `c` the heap in use after a GC with 1 file and with 20, `d` the time to the last of four
scrollbars, which the app's logs cannot show (the harness row `scrollbar.four_panes.all_bars` measures it). The documents
come from `bench/gen-scaling-docs.py` (distinct lines per file, prose or code with `BENCH_FILE_KIND`), so the app's text
caches cannot share entries between files. `--dry-run` prints what each mode would do without a jar or a display.

It was written where xdotool and a desktop session are not available: the documents, the pane key plans and the argument
handling are tested (`scripts/test_bench_scaling.py`), the driving of the app is not. Read the first result file before
trusting a table. The shape cache's lookups, misses and evictions are not in the app's logs: run
`java -cp serenity-perf.jar com.serenity.perf.ScalingShapeCacheBenchmarks`.
