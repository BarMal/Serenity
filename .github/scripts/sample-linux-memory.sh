#!/usr/bin/env bash
# Records how a Linux runner pages, swaps and is denied the CPU while the tests run, so a JVM stall that no thread's own
# work explains can be told apart from a machine that paged or was not scheduled (#3378; the macOS counterpart is
# sample-os-memory.sh). Usage:
#   sample-linux-memory.sh once                      one tab-separated record on stdout
#   sample-linux-memory.sh loop DIR SECONDS [COUNT]  appends a record to DIR/linux-mem.log every SECONDS, COUNT times
#                                                    or until the job ends
# A record is: UTC time, epoch, MemAvailable MB, SwapTotal MB, SwapFree MB, then the machine's cumulative major faults,
# swap-ins and swap-outs (pages), CPU ticks in all, steal ticks and iowait ticks, then the sbt JVM's pid, cumulative
# major faults, resident MB and MB read from the disk ("-" before it starts). Every SAMPLE_MAPS_EVERY samples (default
# 6, so every 30 s at the CI interval) it also appends to DIR/linux-maps.log the resident KB of each file the JVM maps,
# one "time, pid, KB, path, mappings" line a file: a file whose resident size jumps between two snapshots is one the JVM
# had to read from the disk (#3378), unless the jump is new mappings of a file already in memory (#3426). `sample-linux-memory.sh maps` prints one such snapshot. It reads only /proc (SAMPLE_PROC_ROOT, for the tests). On a
# machine without /proc it records nothing. It always exits 0, and a sample it cannot read is skipped, because a
# diagnostic must not fail the job.
set -uo pipefail

proc="${SAMPLE_PROC_ROOT:-/proc}"

has_proc() {
  [ -r "$proc/meminfo" ] && [ -r "$proc/vmstat" ] && [ -r "$proc/stat" ]
}

page_bytes() {
  if [ -n "${SAMPLE_PAGE_BYTES:-}" ]; then echo "$SAMPLE_PAGE_BYTES"; else getconf PAGESIZE 2>/dev/null || echo 4096; fi
}

# The sbt launcher's JVM: the test suite runs inside it (no fork).
sbt_jvm() {
  local dir
  for dir in "$proc"/[0-9]*; do
    [ -r "$dir/cmdline" ] || continue
    # A java process whose arguments name the launcher; not the grep or shell that merely mention it.
    if tr '\0' '\n' < "$dir/cmdline" 2>/dev/null |
      awk 'NR == 1 { java = ($0 ~ /(^|\/)java$/) } /sbt-launch|xsbt\.boot/ { named = 1 } END { exit !(java && named) }'; then
      basename "$dir"
      return
    fi
  done
}

sample() {
  has_proc || return 0
  local machine pid jvm
  machine="$(awk '
    FILENAME ~ /meminfo$/ && $1 == "MemAvailable:" { available = int($2 / 1024) }
    FILENAME ~ /meminfo$/ && $1 == "SwapTotal:" { swapTotal = int($2 / 1024) }
    FILENAME ~ /meminfo$/ && $1 == "SwapFree:" { swapFree = int($2 / 1024) }
    FILENAME ~ /vmstat$/ && $1 == "pgmajfault" { majfault = $2 }
    FILENAME ~ /vmstat$/ && $1 == "pswpin" { swapin = $2 }
    FILENAME ~ /vmstat$/ && $1 == "pswpout" { swapout = $2 }
    FILENAME ~ /stat$/ && $1 == "cpu" { for (i = 2; i <= 9; i++) total += $i; steal = $9; iowait = $6 }
    END { printf "%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s", available, swapTotal, swapFree, majfault, swapin, swapout, total, steal, iowait }
  ' "$proc/meminfo" "$proc/vmstat" "$proc/stat" 2>/dev/null)" || return 0
  pid="$(sbt_jvm)"
  jvm="-	-	-	-"
  if [ -n "$pid" ] && [ -r "$proc/$pid/stat" ]; then
    # The command name in field 2 may hold spaces and parentheses, so fields are counted after its last ")".
    jvm="$(awk -v pid="$pid" -v page="$(page_bytes)" '{
      rest = $0
      while (index(rest, ")") > 0) rest = substr(rest, index(rest, ")") + 1)
      n = split(rest, f, " ")
      printf "%s\t%s\t%d", pid, f[10], f[22] * page / 1048576
    }' "$proc/$pid/stat" 2>/dev/null)" || jvm="-	-	-"
    jvm="$jvm	$(awk '$1 == "read_bytes:" { found = 1; printf "%d", $2 / 1048576 } END { if (!found) printf "-" }' "$proc/$pid/io" 2>/dev/null || printf -- "-")"
  fi
  printf '%s\t%s\t%s\t%s\n' "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "$(date +%s)" "$machine" "$jvm"
}

# The resident KB of each file the sbt JVM maps, summed over its mappings. Anonymous memory and pseudo-files ([heap],
# [stack]) are left out: only a file can make the JVM wait on the disk.
maps() {
  has_proc || return 0
  local pid stamp
  pid="$(sbt_jvm)"
  [ -n "$pid" ] && [ -r "$proc/$pid/smaps" ] || return 0
  stamp="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
  awk -v pid="$pid" -v stamp="$stamp" '
    /^[0-9a-f]+-[0-9a-f]+ / {
      path = ""
      # The path is what follows the fifth field, and may hold spaces. (No {5}: not every awk has intervals.)
      if (NF >= 6) { path = $0; for (i = 1; i <= 5; i++) sub(/^[^ ]+ +/, "", path) }
      if (substr(path, 1, 1) != "/") path = ""
      if (path != "") mappings[path]++
      next
    }
    $1 == "Rss:" && path != "" { rss[path] += $2 }
    END { for (p in rss) if (rss[p] > 0) printf "%s\t%s\t%d\t%s\t%d\n", stamp, pid, rss[p], p, mappings[p] }
  ' "$proc/$pid/smaps" 2>/dev/null
}

case "${1:-}" in
  once)
    sample
    ;;
  maps)
    maps
    ;;
  loop)
    dir="${2:?directory}"
    seconds="${3:-5}"
    count="${4:-0}"
    maps_every="${SAMPLE_MAPS_EVERY:-6}"
    if has_proc; then
      mkdir -p "$dir"
      taken=0
      while [ "$count" -eq 0 ] || [ "$taken" -lt "$count" ]; do
        sample >> "$dir/linux-mem.log" 2>> "$dir/linux-mem.err"
        if [ $((taken % maps_every)) -eq 0 ]; then maps >> "$dir/linux-maps.log" 2>> "$dir/linux-mem.err"; fi
        taken=$((taken + 1))
        if [ "$count" -ne 0 ] && [ "$taken" -ge "$count" ]; then break; fi
        sleep "$seconds"
      done
    fi
    ;;
  *)
    echo "usage: sample-linux-memory.sh once | maps | loop DIR SECONDS [COUNT]" >&2
    ;;
esac
exit 0
