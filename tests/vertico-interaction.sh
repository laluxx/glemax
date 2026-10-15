#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: Vertico interaction test needs X11 and xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
setup=/tmp/glemax-vertico-interaction-setup
result=/tmp/glemax-vertico-interaction-result
mouse_test=${1:-}
log=$(mktemp "${TMPDIR:-/tmp}/glemax-vertico-interaction.XXXXXX")
pid=
app_pid=
cleanup() {
    if [ -n "$app_pid" ] && kill -0 "$app_pid" 2>/dev/null; then
        kill "$app_pid" 2>/dev/null || true
    fi
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$setup" "$result" /tmp/glemax-vertico-interaction-input \
        /tmp/glemax-vertico-interaction-rows "$log"
}
trap cleanup EXIT HUP INT TERM
rm -f "$setup" "$result" /tmp/glemax-vertico-interaction-input \
    /tmp/glemax-vertico-interaction-rows

(cd "$root" && env -u WAYLAND_DISPLAY \
    ./glemax --load tests/vertico-interaction-fixture.mon \
    --funcall describe-variable) >"$log" 2>&1 &
pid=$!

window=
for _ in $(seq 1 500); do
    window=$(xdotool search --pid "$pid" --name 'Glemax' 2>/dev/null |
        head -n 1 || true)
    if [ -n "$window" ] && [ -f "$setup" ] &&
       [ "$(cat "$setup")" != started ]; then
        break
    fi
    if ! kill -0 "$pid" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
if [ -z "$window" ] || [ ! -f "$setup" ]; then
    echo "FAIL: Vertico minibuffer setup hook did not start"
    cat "$log"
    exit 1
fi

app_pid=$(xdotool getwindowpid "$window")
sleep 0.5
xdotool windowfocus --sync "$window"
if [ -n "${VERTICO_CAPTURE:-}" ]; then
    import -window "$window" "$VERTICO_CAPTURE"
fi
if [ "$mouse_test" = "--mouse" ]; then
    eval "$(xdotool getwindowgeometry --shell "$window")"
    xdotool mousemove --window "$window" 100 "$((HEIGHT - 30))" click 1
else
    xdotool key --clearmodifiers ctrl+g
fi
for _ in $(seq 1 100); do
    [ -f "$result" ] && break
    if ! kill -0 "$app_pid" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
if [ ! -f "$setup" ] || [ "$(cat "$setup")" != passed ]; then
    echo "FAIL: Vertico candidate filtering or navigation assertions failed"
    if [ -f "$setup" ]; then
        printf 'last Vertico fixture state: %s\n' "$(cat "$setup")"
    else
        echo "Vertico fixture setup hook did not report completion"
    fi
    if [ -f /tmp/glemax-vertico-interaction-rows ]; then
        printf 'rendered minibuffer: %s\n' \
            "$(cat /tmp/glemax-vertico-interaction-rows)"
    fi
    cat "$log"
    exit 1
fi
expected=cancelled
if [ "$mouse_test" = "--mouse" ]; then
    expected=accepted
fi
if [ ! -f "$result" ] || [ "$(cat "$result")" != "$expected" ]; then
    echo "FAIL: Vertico interaction did not reach $expected state"
    if [ "$mouse_test" = "--mouse" ]; then
        printf 'mouse click target: x=100 y=%s\n' "$((HEIGHT - 30))"
    fi
    [ ! -f "$result" ] || printf 'exit state: %s\n' "$(cat "$result")"
    [ ! -f /tmp/glemax-vertico-interaction-input ] ||
        printf 'minibuffer input: %s\n' \
            "$(cat /tmp/glemax-vertico-interaction-input)"
    cat "$log"
    exit 1
fi

if [ "$mouse_test" = "--mouse" ]; then
    printf 'Vertico interaction: clicking a candidate selected and accepted it\n'
else
    printf 'Vertico interaction: filtering, selection, navigation bounds, cycling, and C-g cancellation passed\n'
fi
