#!/usr/bin/env python3
"""Writes the startup.cold.first_frame and startup.warm.first_frame rows for a packaged Serenity image (#2420).

    bench/startup.py <launcher> <runs> [--discard N] [--interactive] [--normal] [--session] [--configured] [--csv PATH]

The rows use the PerformanceBenchmarks CSV layout, so check_perf_regression.py, compare_perf_runs.py and abba_compare.py
read them like any other benchmark. "Warm" starts the image with its JDK 25 AOT cache, "cold" with the cache moved
aside; the OS file cache is warm for both. Launches alternate warm, cold, warm, cold so drift falls on both rows alike.
The first --discard launches of each mode (default 1) are not in the rows. The number is written as a `context` line,
and so are the discarded times (`discarded_warm_ms`, `discarded_cold_ms`), so a first-launch penalty stays visible. Needs a display ($DISPLAY) and an image whose cache has been trained (scripts/train-aot-cache.sh).
--interactive launches with --startup-probe instead of --smoke-test: the app injects one key after its first frame and
prints SERENITY_PROBE_INTERACTIVE once that key is painted, and the same launch yields startup.*.first_frame and
startup.*.interactive. The launch opens the fixture note, so the key is typed into a document: without one the start
page has focus, where a letter is a workflow shortcut that changes nothing (before #2422's fix, interactive measured
that). Its first_frame is therefore a launch with a file, not the plain launch's; the plain rows come from runs without
--interactive. Exits non-zero, writing nothing, when a mode has no launch that reached a metric.
--normal adds startup.normal.*: the launch a user makes, with the cache and without --safe-mode, so the user's config,
session and theme are read as they would be. Each normal launch gets a home of its own, made for it and removed after
it ($HOME, and user.home through JAVA_TOOL_OPTIONS), with the XDG directories left to default under it and the probe's
isolation marker in it, so it never reads or writes a real profile. A fresh home holds no session or config of the user's; it times the path, not their contents.
--session adds startup.returning.*: a normal launch into a home of its own whose session an earlier, untimed launch saved
after opening the fixture files written there (a Markdown note and a Scala source), which is what a returning user
starts from. With --interactive that launch also has startup.on_launch = last-session in its config, a setting a user
can choose, so the session opens at launch and the key is typed into its document; its first_frame then includes
restoring the session, unlike the returning row of a run without --interactive, which shows the start page.
--configured adds startup.normal_configured.* beside --normal's row and startup.returning_configured.* beside --session's:
the same launches into a home with a user's config.conf (docs/default-config.conf, which the app writes in full whenever it
saves the config, plus three changed settings), as every user who has changed a setting has. The rows without it stay as
they were, a home with no config at all, which skips reading and migrating one.
"""
import argparse
import math
import os
import shutil
import sys
import tempfile

import ttfw

HEADER = ("name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,"
          "allocation_p50_bytes,allocation_p95_bytes,retained_bytes")


def percentile(samples, fraction):
    ordered = sorted(samples)
    index = math.ceil(max(0.0, min(1.0, fraction)) * len(ordered)) - 1
    return ordered[max(0, min(len(ordered) - 1, index))]


def row(name, samples, discarded):
    return "%s,%d,%d,1,%.7f,%.7f,%.7f,%.7f,,," % (
        name, len(samples), discarded, min(samples), percentile(samples, 0.50), percentile(samples, 0.95), max(samples))


# The file StartupProbe.IsolatedHomeMarker names: a home that carries it is the harness's own, so --startup-probe may
# type into a launch without --safe-mode there.
ISOLATED_HOME_MARKER = ".serenity-startup-probe-home"
XDG_DIRECTORIES = ("XDG_CONFIG_HOME", "XDG_STATE_HOME", "XDG_DATA_HOME", "XDG_CACHE_HOME")


def modes_for(normal, session=False, configured=False):
    plain = (("normal",) if normal else ()) + (("returning",) if session else ())
    return ("warm", "cold") + plain + (tuple(mode + "_configured" for mode in plain) if configured else ())


def measure(launcher, cache, hidden, runs, discard, interactive, normal=False, session=False, configured=False):
    metrics = ("first_frame", "interactive") if interactive else ("first_frame",)
    modes = modes_for(normal, session, configured)
    samples = {mode: {metric: [] for metric in metrics} for mode in modes}
    discarded = {mode: {metric: [] for metric in metrics} for mode in modes}
    for index in range(runs + discard):
        for mode in modes:
            if mode == "cold":
                os.replace(cache, hidden)
            try:
                if mode in ("normal", "normal_configured"):
                    times = normal_launch_times(launcher, interactive, configured=mode.endswith("_configured"))
                elif mode in ("returning", "returning_configured"):
                    times = normal_launch_times(launcher, interactive, primed=True, configured=mode.endswith("_configured"))
                else:
                    times = launch_times(launcher, interactive)
            finally:
                if mode == "cold":
                    os.replace(hidden, cache)
            for metric, value in times.items():
                (samples if index >= discard else discarded)[mode][metric].append(value)
    return samples, discarded


def launch_times(launcher, interactive, args=None, env=None):
    """{metric: ms} for the markers a successful launch printed; empty when it did not exit cleanly."""
    if not interactive:
        seen, _, status = ttfw.launch(launcher, args or ttfw.SMOKE_ARGS, (ttfw.READY,), env)
        return {"first_frame": seen[ttfw.READY]} if ttfw.READY in seen and status == 0 else {}
    if args is None:
        scratch = tempfile.mkdtemp(prefix="serenity-startup-document-")
        try:
            return launch_times(launcher, True, (*ttfw.PROBE_ARGS, fixture_files(scratch)[0]), env)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)
    seen, _, status = ttfw.launch(launcher, args, (ttfw.READY, ttfw.INTERACTIVE), env)
    if status != 0:
        return {}
    names = {ttfw.READY: "first_frame", ttfw.INTERACTIVE: "interactive"}
    return {names[marker]: value for marker, value in seen.items()}


def normal_launch_times(launcher, interactive, primed=False, configured=False):
    """A launch without --safe-mode, in a home made for it and removed after it. A primed home first has the fixture
    files opened by an untimed launch, whose session the timed one then starts from. A configured home has a user's
    config.conf for both launches."""
    home = tempfile.mkdtemp(prefix="serenity-startup-home-")
    try:
        open(os.path.join(home, ISOLATED_HOME_MARKER), "w").close()
        env = {key: value for key, value in os.environ.items() if key not in XDG_DIRECTORIES}
        env["HOME"] = home
        env["USERPROFILE"] = home
        # Java takes user.home from the password database, not $HOME, and Serenity's config and session follow it.
        env["JAVA_TOOL_OPTIONS"] = " ".join(filter(None, (os.environ.get("JAVA_TOOL_OPTIONS"), "-Duser.home=" + home)))
        if configured:
            write_user_config(home)
        if primed and not launch_times(launcher, False, ("--smoke-test", *fixture_files(home)), env):
            return {}
        if configured:
            # The untimed launch may have rewritten it; the timed one starts from the user's file.
            write_user_config(home)
        if not interactive:
            args = ("--smoke-test",)
        elif primed:
            restore_session_at_launch(home)
            args = ("--startup-probe",)
        else:
            args = ("--startup-probe", fixture_files(home)[0])
        return launch_times(launcher, interactive, args, env)
    finally:
        shutil.rmtree(home, ignore_errors=True)


# The setting a returning user picks to have the last session opened at launch instead of the start page.
RESTORE_AT_LAUNCH = "startup.on_launch = last-session\n"


def restore_session_at_launch(home):
    """Has the next launch in `home` open its saved session directly, so an interactive key lands in its document."""
    config = os.path.join(home, ".serenity", "config.conf")
    os.makedirs(os.path.dirname(config), exist_ok=True)
    with open(config, "a") as handle:
        handle.write(RESTORE_AT_LAUNCH)


# docs/default-config.conf is generated from AppConfig.default, and the app writes every setting whenever it saves the
# config, so a user who has changed anything has this file with their changes in it.
DEFAULT_CONFIG = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "docs", "default-config.conf")
USER_CHANGES = "editor.line_numbers = true\neditor.tab_strip = auto\neditor.scrollbar = true\n"


def write_user_config(home):
    """Writes a user's config.conf into `home`: the documented default config, then three settings changed."""
    config = os.path.join(home, ".serenity", "config.conf")
    os.makedirs(os.path.dirname(config), exist_ok=True)
    with open(DEFAULT_CONFIG) as default, open(config, "w") as handle:
        handle.write(default.read() + USER_CHANGES)


def fixture_paths(home):
    """Where fixture_files writes the note and the source in `home`."""
    work = os.path.join(home, "work")
    return os.path.join(work, "Notes.md"), os.path.join(work, "Sample.scala")


def fixture_files(home):
    """Writes the files a returning user had open into `home`, the same every time, and returns their paths."""
    notes, source = fixture_paths(home)
    os.makedirs(os.path.dirname(notes))
    with open(notes, "w") as handle:
        handle.write("# Notes\n\n" + "\n\n".join(
            "Paragraph %d: prose long enough to wrap across the line in a typical window, as notes do." % i
            for i in range(200)) + "\n")
    with open(source, "w") as handle:
        handle.write("package sample\n\n" + "".join(
            "final case class Item%d(name: String, weight: Int):\n"
            "  def heavier(other: Item%d): Boolean = weight > other.weight\n\n" % (i, i) for i in range(150)))
    return notes, source


def main(argv):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("launcher")
    parser.add_argument("runs", type=int)
    parser.add_argument("--discard", type=int, default=1)
    parser.add_argument("--interactive", action="store_true")
    parser.add_argument("--normal", action="store_true")
    parser.add_argument("--session", action="store_true")
    parser.add_argument("--configured", action="store_true")
    parser.add_argument("--csv")
    args = parser.parse_args(argv[1:])
    if args.configured and not (args.normal or args.session):
        parser.error("--configured adds a twin of the --normal or --session row; give one of them")

    launcher = os.path.abspath(args.launcher)
    cache = os.path.join(os.path.dirname(os.path.dirname(launcher)), "lib", "app", "serenity.aot")
    if not os.path.isfile(cache):
        print("No AOT cache at %s; train the image first (scripts/train-aot-cache.sh)." % cache, file=sys.stderr)
        return 1

    modes = modes_for(args.normal, args.session, args.configured)
    samples, discarded = measure(
        launcher, cache, cache + ".hidden", args.runs, args.discard, args.interactive, args.normal, args.session,
        args.configured,
    )
    empty = ["%s launch reached its %s" % (mode, metric) for mode in modes for metric, values in samples[mode].items() if not values]
    if empty:
        print("No %s; no rows written." % " and no ".join(empty), file=sys.stderr)
        return 1

    lines = ["Serenity startup benchmarks", "context,discarded_runs,%d" % args.discard]
    for mode in modes:
        for metric, values in discarded[mode].items():
            if values:
                suffix = "" if metric == "first_frame" else "_" + metric
                lines.append("context,discarded_%s%s_ms,%s" % (mode, suffix, ",".join("%.1f" % v for v in values)))
    lines.append(HEADER)
    lines += [row("startup.%s.%s" % (mode, metric), samples[mode][metric], args.discard)
              for mode in sorted(modes) for metric in samples[mode]]
    text = "\n".join(lines) + "\n"
    if args.csv:
        with open(args.csv, "w") as handle:
            handle.write(text)
    sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
