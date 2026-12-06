#!/usr/bin/env bash
# Checks Emacs startup in a terminal: lazy loading, startup time and behavior.
# Run after `just tangle`. EMACS_STARTUP_BUDGET (seconds) and EMACS_BENCH_RUNS override defaults.
set -euo pipefail

dir="$(cd "$(dirname "$0")/.." && pwd)"
repo="$(cd "$dir/../.." && pwd)"
budget="${EMACS_STARTUP_BUDGET:-0.09}"
runs="${EMACS_BENCH_RUNS:-10}"

if [ ! -f "$dir/init.elc" ] || [ "$dir/init.el" -nt "$dir/init.elc" ] ; then
    echo "init.elc is missing or stale: run just tangle" >&2
    exit 1
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/cwd"
touch "$tmp/file.txt"

# usage: run_tty PROBE OUT CWD COMMAND...
run_tty() {
    local probe="$1" out="$2" cwd="$3"
    shift 3
    rm -f "$out"
    (
        cd "$cwd"
        export TERM=xterm-256color TOY_EMACS_PROBE="$dir/test/$probe" TOY_EMACS_PROBE_OUT="$out"
        # Emacs needs a terminal; `script' gives it one
        if [ "$(uname)" = Darwin ] ; then
            timeout 60 script -q /dev/null "$@"
        else
            timeout 60 script -qec "$(printf '%q ' "$@")" /dev/null
        fi
    ) > /dev/null 2>&1 < /dev/null || true
    [ -s "$out" ] || echo "FAIL $probe ${TOY_SMOKE_CASE:-}: no result (Emacs failed or hung)" > "$out"
}

emacs_cmd=(emacs -nw --init-directory "$dir")

run_tty lazy.el "$tmp/lazy.txt" "$tmp/cwd" "${emacs_cmd[@]}"

for case in noarg file eg egl ; do
    case "$case" in
        noarg) cmd=("${emacs_cmd[@]}") ; cwd="$tmp/cwd" ;;
        file) cmd=("${emacs_cmd[@]}" "$tmp/file.txt") ; cwd="$tmp/cwd" ;;
        eg) cmd=("$repo/bin/eg") ; cwd="$repo" ;;
        egl) cmd=("$repo/bin/egl") ; cwd="$repo" ;;
    esac
    TOY_SMOKE_CASE="$case" run_tty smoke.el "$tmp/smoke-$case.txt" "$cwd" "${cmd[@]}"
done

for i in $(seq "$runs") ; do
    run_tty bench.el "$tmp/bench-$i.txt" "$tmp/cwd" "${emacs_cmd[@]}"
done
median="$(cat "$tmp"/bench-*.txt | grep -E '^[0-9.]+$' | sort -n | awk '{a[NR]=$1} END {print a[int((NR+1)/2)]}')"
if awk -v m="${median:-999}" -v b="$budget" 'BEGIN {exit !(m <= b)}' ; then
    echo "PASS startup median ${median}s within ${budget}s" > "$tmp/bench.txt"
else
    echo "FAIL startup median ${median:-unknown}s over ${budget}s" > "$tmp/bench.txt"
fi

cat "$tmp/lazy.txt" "$tmp"/smoke-*.txt "$tmp/bench.txt" | tee "$tmp/all.txt" | grep -v '^PASS' || true
echo "$(grep -c '^PASS' "$tmp/all.txt") passed, $(grep -c '^FAIL' "$tmp/all.txt" || true) failed"
! grep -q '^FAIL' "$tmp/all.txt"
