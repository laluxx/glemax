#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
if [ -z "${DISPLAY:-}" ]; then
    echo "SKIP: XWayland/X11 DISPLAY is unavailable"
    exit 0
fi
mkdir -p "$root/build/test"
rm -f "$root/build/test/helpful-ui-pass"
log=$(mktemp "${TMPDIR:-/tmp}/glemax-helpful-ui.XXXXXX")
pid=
cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log"
}
trap cleanup EXIT INT TERM

(cd "$root" && env -u WAYLAND_DISPLAY "$bin" \
    --load tests/helpful-ui-hook.mon) >"$log" 2>&1 &
pid=$!

for _ in $(seq 1 100); do
    [ -s "$root/build/test/helpful-ui-pass" ] && break
    sleep 0.1
done
if ! grep -q '^ok: Helpful navigation, command Apropos, and mode links render in GUI$' \
    "$root/build/test/helpful-ui-pass" 2>/dev/null; then
    echo "FAIL: Helpful report was not rendered and audited in the GUI"
    cat "$log"
    exit 1
fi

cat "$root/build/test/helpful-ui-pass"
