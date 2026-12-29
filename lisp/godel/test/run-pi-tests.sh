#!/usr/bin/env bash
# Run godel against a real Pi and a fake model server.  No model is called and
# ~/.pi and ~/.godel aren't touched.  Needs Pi on PATH, or its path in GODEL_PI.
# Rerun after updating Pi: it checks what godel relies on (flags, events, JSON
# output, the extension API).
here=$(cd "$(dirname "$0")" && pwd)
export GODEL_PI=${GODEL_PI:-$(command -v pi)}
[ -x "$GODEL_PI" ] || { echo "Pi not found; set GODEL_PI" >&2; exit 1; }
echo "Pi $("$GODEL_PI" --version </dev/null)"
build=${GODEL_BUILD_DIR:-$HOME/.config/emacs/.local/straight/build-30.2}
lp=()
for p in "$build"/*/; do lp+=(-L "$p"); done
exec emacs -Q --batch "${lp[@]}" -L "$here/.." -L "$here" -l godel-pi-e2e -f ert-run-tests-batch-and-exit
