#!/bin/sh
# The files of tests/emacs/ are run here, and what they print is compared with
# what Emacs has printed for them, NAME.out.  Where the two are known to differ
# (positions begin at 0 here, for one) NAME.out has no line, so only lines that
# are missing count.
#
#   tests/emacs.sh [NAME...]            compare
#   tests/emacs.sh --record [NAME...]   run Emacs again and keep what is common
set -u
cd "$(dirname "$0")/.." || exit 1
record=
[ "${1:-}" = --record ] && { record=1; shift; }
[ $# -gt 0 ] || set -- $(ls tests/emacs/*.el | sed 's|.*/||; s|\.el$||')
work=$(mktemp -d) || exit 1
trap 'rm -rf "$work"; rm -f /tmp/glemax-emacs-test.profile' EXIT

# Without the time of day, the place of this directory, and what Emacs says
# about files without `lexical-binding'.
plain() {
  sed -E -e "s|$PWD/||g" -e 's/20[0-9]{2}-[0-9]{2}-[0-9]{2} [A-Z][a-z]{2}/DATE/' \
    -e 's/DATE [0-9]{2}:[0-9]{2}/DATE TIME/' \
    -e '/lexical-binding|^See .\(elisp\)|^for more information/d'
}

compare() {
  file=tests/emacs/$1 got=$work/$1
  ./glemax --batch --load "$file.el" </dev/null 2>&1 | plain >"$got"
  if [ "$record" ]; then
    extra=
    [ "$1" = outline ] && extra='--load lisp/porg.el'
    emacs -Q --batch --eval '(setq make-backup-files nil create-lockfiles nil)' \
      -l cl-lib -l subr-x $extra --load "$file.el" </dev/null 2>&1 | plain >"$got.emacs"
    diff --old-line-format= --new-line-format= --unchanged-line-format='%L' \
      "$got.emacs" "$got" >"$file.out"
    echo "$1: $(wc -l <"$file.out") of $(wc -l <"$got.emacs") lines are the same"
  elif diff "$file.out" "$got" | grep '^<' >"$got.missing"; then
    echo "FAIL: $1 differs from Emacs"
    diff "$file.out" "$got" | head -20
    return 1
  else
    echo "ok: $1 is as in Emacs ($(wc -l <"$file.out") lines)"
  fi
}

# All at once: each takes a processor for itself, but not for long.
for name; do
  { compare "$name" >"$work/$name.said" 2>&1 || : >"$work/failed"; } &
done
wait
for name; do cat "$work/$name.said"; done
[ ! -e "$work/failed" ]
