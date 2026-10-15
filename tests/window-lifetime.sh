#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"

# Window lifetime must funnel through window_destroy(), which invalidates the
# corresponding language wrapper before releasing storage.  The only raw
# free(win) allowed is therefore inside window_destroy itself.
count=$(grep -Ec '^[[:space:]]*free\(win\);' src/wm.c || true)
[ "$count" -eq 1 ] || {
    echo "error: expected exactly one raw free(win) in canonical window_destroy, found $count" >&2
    exit 1
}
if grep -Eq 'free\((completions_win|deleted|parent|top|bottom|left|right|top_wrapper|bottom_window)\)' src/wm.c src/minibuf.c; then
    echo 'error: window lifetime bypasses window_destroy()' >&2
    exit 1
fi

grep -q 'forget_window_object(win);' src/wm.c || {
    echo 'error: canonical window destructor does not invalidate language wrapper' >&2
    exit 1
}

echo 'ok: window lifetime funnels through canonical destructor'
