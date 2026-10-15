#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)
emacs_bin=${EMACS_BIN:-emacs}
selector=${1:-t}
if [ "$#" -gt 1 ]; then
    echo "usage: tests/ert/run-native.sh [TEST-NAME]" >&2
    exit 2
fi
case "$selector" in
    *[!A-Za-z0-9_+-]*)
        echo "invalid exact ERT selector: $selector" >&2
        exit 2
        ;;
esac

exec "$emacs_bin" -Q --batch -l ert \
  -l "$root/tests/ert-native-loader.el" \
  --eval "(glemax-ert-run-native '$selector)"
