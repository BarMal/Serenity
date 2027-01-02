#!/usr/bin/env bash
# Prints a Markdown summary of the CI JVM diagnostics in DIR (default jvm-diag): the longest safepoint and GC pauses
# from gc-safepoint.log and its rotated gc-safepoint.log.N files (-Xlog:gc*,safepoint with time,uptime,level,tags
# decorations), the safepoints a thread kept the VM waiting for (with the thread -XX:+SafepointTimeout names), and the
# longest StallSampler wakes from stalls.log. Plain POSIX awk/sort so it runs on the Linux, macOS (BSD awk) and Windows (Git Bash) runners; it
# always exits 0 because a diagnostic must not fail the job.
set -uo pipefail

dir="${1:-jvm-diag}"
pause_log="$dir/gc-safepoint.log"
stall_log="$dir/stalls.log"
tab="$(printf '\t')"

echo "## JVM stall diagnostics"
echo

# -Xlog rotates the file once it is full, so the earlier part of a long run is in gc-safepoint.log.N. Every line starts
# with its ISO time stamp, so a stable sort on that field puts the parts back in order.
pause_input="$(mktemp)"
cat "$dir"/gc-safepoint.log.* "$pause_log" 2>/dev/null | LC_ALL=C sort -s -t ']' -k1,1 > "$pause_input"

if [ -s "$pause_input" ] || [ -f "$pause_log" ]; then
  pauses="$(mktemp)"
  awk '
    function stamp(   end) { end = index($0, "]"); return substr($0, 2, end - 2) }
    /\[safepoint *\]/ && index($0, "Safepoint \"") && index($0, "Total: ") {
      rest = substr($0, index($0, "Safepoint \"") + 11)
      cause = substr(rest, 1, index(rest, "\"") - 1)
      total = substr($0, index($0, "Total: ") + 7)
      sub(/ ns.*/, "", total)
      printf "%.3f\tsafepoint\t%s\t%s\n", total / 1000000, cause, stamp()
    }
    /\[gc *\]/ && / Pause / && $NF ~ /ms$/ {
      for (i = 1; i <= NF && $i != "Pause"; i++) {}
      cause = ""
      for (j = i + 1; j < NF && index($j, "->") == 0; j++) cause = cause (cause == "" ? "" : " ") $j
      ms = $NF
      sub(/ms$/, "", ms)
      printf "%.3f\tgc\t%s\t%s\n", ms, cause, stamp()
    }
  ' "$pause_input" | sort -t "$tab" -k1,1nr > "$pauses"

  total="$(wc -l < "$pauses" | tr -d ' ')"
  over_100ms="$(awk -F '\t' '$1 > 100' "$pauses" | wc -l | tr -d ' ')"
  over_1s="$(awk -F '\t' '$1 > 1000' "$pauses" | wc -l | tr -d ' ')"
  echo "Safepoint and GC pauses: $total logged, $over_100ms over 100 ms, $over_1s over 1 s."
  echo
  echo "| Pause ms | Kind | Cause | Timestamp |"
  echo "|---:|---|---|---|"
  head -n 10 "$pauses" | awk -F '\t' '{ printf "| %s | %s | %s | %s |\n", $1, $2, $3, $4 }'
  rm -f "$pauses"

  echo
  # Heap sizes in the "before->after(capacity)" token of each collection, in MB. A collection that leaves most of the
  # capacity occupied is what makes the next one a Full GC. Remark and Cleanup free nothing, so their figures are the
  # occupancy the next collection reclaims, not what is left; they are left out (#3378).
  awk '
    function mb(text,   value, unit) {
      value = text + 0
      unit = substr(text, length(text), 1)
      if (unit == "K") return value / 1024
      if (unit == "G") return value * 1024
      return value
    }
    /\[gc *\]/ && / Pause / && $NF ~ /ms$/ && !/ Pause (Remark|Cleanup) / {
      full = index($0, " Pause Full") > 0
      ms = $NF
      sub(/ms$/, "", ms)
      if (full) { fulls++; fullMs += ms }
      for (i = 1; i <= NF; i++) if (index($i, "->") > 0 && index($i, "(") > 0) {
        token = $i
        arrow = index(token, "->")
        open = index(token, "(")
        after = mb(substr(token, arrow + 2, open - arrow - 2))
        capacity = mb(substr(token, open + 1, length(token) - open - 1))
        seen++
        if (seen == 1 || after < smallest) smallest = after
        if (seen == 1 || after > largest) largest = after
        if (capacity > top) top = capacity
        if (full && (fullAfter == "" || after > fullAfter)) fullAfter = after
        break
      }
    }
    END {
      printf "Full GCs: %d, %.3f ms in total.\n", fulls, fullMs
      if (seen > 0) printf "Heap after a collection: smallest %d MB, largest %d MB, capacity %d MB.\n", smallest, largest, top
      else print "Heap after a collection: none logged."
      if (fulls > 0 && fullAfter != "") printf "Heap after a Full GC: %d MB.\n", fullAfter
      else print "Heap after a Full GC: none logged."
    }
  ' "$pause_input"

  echo
  # A safepoint's time is reaching it (every Java thread stopping) plus the work done at it. Only the work is GC; a
  # long reach is one thread that kept running, and -XX:+SafepointTimeout names it in a warning just before the
  # safepoint's own line.
  reaches="$(mktemp)"
  awk '
    function stamp(   end) { end = index($0, "]"); return substr($0, 2, end - 2) }
    function ns(label,   rest) {
      rest = substr($0, index($0, label) + length(label))
      sub(/ ns.*/, "", rest)
      return rest / 1000000
    }
    /\[safepoint *\]/ && index($0, "] # \"") {
      name = substr($0, index($0, "] # \"") + 5)
      name = substr(name, 1, index(name, "\"") - 1)
      if (index(" " late " ", " " name " ") == 0) late = late (late == "" ? "" : " ") name
      next
    }
    /\[safepoint *\]/ && index($0, "Safepoint \"") && index($0, "Reaching safepoint: ") {
      rest = substr($0, index($0, "Safepoint \"") + 11)
      cause = substr(rest, 1, index(rest, "\"") - 1)
      reach = ns("Reaching safepoint: ")
      at = index($0, "At safepoint: ") ? ns("At safepoint: ") : 0
      if (reach > 100) printf "%.3f\t%.3f\t%s\t%s\t%s\n", reach, at, cause, (late == "" ? "-" : late), stamp()
      late = ""
    }
  ' "$pause_input" | sort -t "$tab" -k1,1nr > "$reaches"
  echo "Time to safepoint: $(wc -l < "$reaches" | tr -d ' ') over 100 ms, $(awk -F '\t' '$1 > 1000' "$reaches" | wc -l | tr -d ' ') over 1 s."
  if [ -s "$reaches" ]; then
    echo
    echo "| Reaching ms | At safepoint ms | Cause | Thread not reaching it | Timestamp |"
    echo "|---:|---:|---|---|---|"
    head -n 10 "$reaches" | awk -F '\t' '{ printf "| %s | %s | %s | %s | %s |\n", $1, $2, $3, $4, $5 }'
  fi
  rm -f "$reaches"
else
  echo "No $pause_log."
fi
rm -f "$pause_input"

echo

if [ -f "$stall_log" ]; then
  stalls="$(mktemp)"
  awk '
    !/^#/ && /late=/ {
      late = ""; uptime = ""
      for (i = 1; i <= NF; i++) {
        if ($i ~ /^late=/) { late = $i; sub(/^late=/, "", late); sub(/ms$/, "", late) }
        if ($i ~ /^uptime=/) uptime = substr($i, 8)
      }
      printf "%d\t%s\t%s\n", late, $1, uptime
    }
  ' "$stall_log" | sort -t "$tab" -k1,1nr > "$stalls"

  echo "StallSampler: $(wc -l < "$stalls" | tr -d ' ') wakes more than 250 ms late (its lines carry no stack frames; match the wake time to a test in the JUnit report)."
  echo
  echo "| Late ms | Woke | JVM uptime |"
  echo "|---:|---|---|"
  head -n 5 "$stalls" | awk -F '\t' '{ printf "| %s | %s | %s |\n", $1, $2, $3 }'
  rm -f "$stalls"
else
  echo "No $stall_log."
fi

echo

# -XX:ErrorFile writes a JVM crash's report here. Its signal, the frame it died in and the thread running it are the
# first things to read, so they go in the summary; the whole report is in the uploaded artifact.
crash_reports="$(ls "$dir"/hs_err_pid*.log 2>/dev/null)"
if [ -n "$crash_reports" ]; then
  echo "JVM crash reports: $(printf '%s\n' "$crash_reports" | wc -l | tr -d ' ')."
  echo
  echo "| Report | Signal | Problematic frame | Thread |"
  echo "|---|---|---|---|"
  printf '%s\n' "$crash_reports" | while IFS= read -r report; do
    awk -v name="$(basename "$report")" '
      signal == "" && /^#  [A-Z_]+ \(0x/ { signal = $2 }
      frameNext && /^# / { frame = substr($0, 3); frameNext = 0 }
      /^# Problematic frame:/ { frameNext = 1 }
      thread == "" && /^Current thread/ {
        rest = substr($0, index($0, ":") + 1)
        sub(/^ +/, "", rest)
        sub(/ +\[.*/, "", rest)
        thread = rest
      }
      END { printf "| %s | %s | %s | %s |\n", name, signal, frame, thread }
    ' "$report"
  done
else
  echo "No JVM crash reports."
fi

echo

# warm-page-cache.sh's one line, when the job warmed the page cache in the background.
if [ -s "$dir/warm-page-cache.log" ]; then
  cat "$dir/warm-page-cache.log"
  echo
fi

mem_log="$dir/os-mem.log"
if [ -s "$mem_log" ]; then
  # Records are: epoch, page bytes, free pages, compressor pages, swapouts, swap used MB, free memory % (see
  # sample-os-memory.sh). Only macOS runners write this file.
  awk -F '\t' '
    NF >= 7 {
      samples++
      if (samples == 1) { first = $1; firstSwapouts = $5; lowestFree = $7; mostSwap = $6; mostCompressed = $4 }
      last = $1; lastSwapouts = $5; page = $2
      if ($7 + 0 < lowestFree + 0) lowestFree = $7
      if ($6 + 0 > mostSwap + 0) mostSwap = $6
      if ($4 + 0 > mostCompressed + 0) mostCompressed = $4
    }
    END {
      printf "OS memory: %d samples over %d s.\n", samples, last - first
      printf "Lowest free memory: %s%%.\n", lowestFree
      printf "Most swap in use: %s MB.\n", mostSwap
      printf "Swapouts: %s to %s pages (%d during the run).\n", firstSwapouts, lastSwapouts, lastSwapouts - firstSwapouts
      printf "Most memory held by the compressor: %s pages (%d MB at %s bytes a page).\n", mostCompressed, mostCompressed * page / 1048576, page
    }
  ' "$mem_log"
else
  echo "No OS memory samples."
fi

linux_mem_log="$dir/linux-mem.log"
if [ -s "$linux_mem_log" ]; then
  echo
  # Records from sample-linux-memory.sh (Linux runners). A JVM thread that is runnable yet misses a safepoint for a
  # second is one the machine did not run: a major fault waits on the disk, steal is time the host gave elsewhere.
  intervals="$(mktemp)"
  awk -F '\t' -v intervals="$intervals" '
    function pct(part, whole) { return whole > 0 ? 100 * part / whole : 0 }
    NF >= 14 {
      samples++
      if (samples == 1) { firstEpoch = $2; firstFaults = $6; firstIn = $7; firstOut = $8; firstTicks = $9; firstSteal = $10; firstWait = $11; lowest = $3 }
      if ($3 + 0 < lowest + 0) lowest = $3
      used = $4 - $5
      if (used > mostSwap) mostSwap = used
      swapTotal = $4
      # Each sbt invocation is a JVM of its own, whose fault count starts again from zero.
      jvmFaults = 0
      if ($12 != "-") {
        seenJvm = 1
        jvmFaults = ($12 == prevPid) ? $13 - prevJvm : $13
        allJvmFaults += jvmFaults
        if ($14 + 0 > largestRss) largestRss = $14
      }
      if (samples > 1) {
        ticks = $9 - prevTicks
        reads = (NF < 15 || $15 == "-") ? "-" : (($12 == prevPid && prevReads != "-") ? $15 - prevReads : $15)
        printf "%d\t%s\t%d\t%d\t%.1f\t%.1f\t%s\t%d\t%s\n", $6 - prevFaults, $1, $7 - prevIn, $8 - prevOut, pct($10 - prevSteal, ticks), pct($11 - prevWait, ticks), $3, jvmFaults, reads > intervals
      }
      prevFaults = $6; prevIn = $7; prevOut = $8; prevTicks = $9; prevSteal = $10; prevWait = $11; prevJvm = $13; prevPid = $12; prevReads = (NF < 15) ? "-" : $15
      lastEpoch = $2; lastFaults = $6; lastIn = $7; lastOut = $8; lastTicks = $9; lastSteal = $10; lastWait = $11
    }
    END {
      printf "Linux memory: %d samples over %d s.\n", samples, lastEpoch - firstEpoch
      printf "Lowest MemAvailable: %d MB. Most swap in use: %d MB of %d MB.\n", lowest, mostSwap, swapTotal
      ticks = lastTicks - firstTicks
      printf "Across the run: %d major faults, %d pages swapped in, %d swapped out; steal %.1f%% and iowait %.1f%% of CPU time.\n", lastFaults - firstFaults, lastIn - firstIn, lastOut - firstOut, pct(lastSteal - firstSteal, ticks), pct(lastWait - firstWait, ticks)
      if (seenJvm) printf "sbt JVM: largest resident %d MB, %d major faults.\n", largestRss, allJvmFaults
      else print "sbt JVM: not seen."
    }
  ' "$linux_mem_log"
  if [ -s "$intervals" ]; then
    echo
    echo "| Interval ending | Major faults | Swap-ins | Swap-outs | Steal % | iowait % | MemAvailable MB | JVM major faults | JVM disk reads MB |"
    echo "|---|---:|---:|---:|---:|---:|---:|---:|---:|"
    sort -t "$tab" -k1,1nr "$intervals" | head -n 5 |
      awk -F '\t' '{ printf "| %s | %s | %s | %s | %s | %s | %s | %s | %s |\n", $2, $1, $3, $4, $5, $6, $7, $8, $9 }'
  fi
  rm -f "$intervals"

  # Snapshots of the files the JVM maps. A file's resident size grows when its pages are brought in: from the page cache
  # (a minor fault) or from the disk (a major fault), so it is read beside the intervals above. Only snapshots of the
  # same JVM are compared; growth under 64 KB is left out.
  maps_log="$dir/linux-maps.log"
  if [ -s "$maps_log" ]; then
    growth="$(mktemp)"
    awk -F '\t' '
      function close_snapshot(   path, grew) {
        if (prevStamp != "" && pid == prevPid)
          for (path in cur) {
            grew = cur[path] - ((path in prev) ? prev[path] : 0)
            if (grew > best[path]) {
              best[path] = grew; from[path] = prevStamp; to[path] = stamp
              maps[path] = (curMaps[path] == "-") ? "-" : ((path in prevMaps) ? prevMaps[path] : 0) " → " curMaps[path]
            }
          }
        delete prev
        delete prevMaps
        for (path in cur) { prev[path] = cur[path]; prevMaps[path] = curMaps[path] }
        delete cur
        delete curMaps
        prevStamp = stamp; prevPid = pid
      }
      NF >= 4 {
        if ($1 != stamp && stamp != "") close_snapshot()
        stamp = $1; pid = $2; cur[$4] = $3; curMaps[$4] = (NF >= 5) ? $5 : "-"
      }
      END {
        if (stamp != "") close_snapshot()
        for (path in best) if (best[path] >= 64) printf "%.1f\t%s\t%s\t%s\t%s\n", best[path] / 1024, path, from[path], to[path], maps[path]
      }
    ' "$maps_log" | sort -t "$tab" -k1,1nr > "$growth"
    if [ -s "$growth" ]; then
      echo
      echo "Mapped files whose resident size grew most between two snapshots (pages brought in, from the disk when the same interval shows major faults):"
      echo
      echo "Resident size counts every mapping, so a file mapped many times over reads as many times its size: Mappings"
      echo "gives how many the JVM held at each snapshot."
      echo
      echo "| File | Grew MB | Mappings | From | To |"
      echo "|---|---:|---:|---|---|"
      head -n 10 "$growth" | awk -F '\t' '{ printf "| %s | %s | %s | %s | %s |\n", $2, $1, $5, $3, $4 }'
    fi
    rm -f "$growth"
  fi
fi

exit 0
