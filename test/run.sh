#!/bin/sh
# Compiles cool-ai and runs its tests.
#
#   test/run.sh            all tests
#   test/run.sh REGEXP     those whose names match REGEXP, as Emacs reads it
#
# This is in the public domain, as all of cool-ai.
#
# It all happens in a copy in a temporary folder, with a home folder of its own.
# No account and no network is needed, as there is a stand-in for the claude
# command. The files with tests run side by side: the variable JOBS says how
# many at once, and EMACS which Emacs is used.

root=$(cd "$(dirname "$0")/.." && pwd) || exit 1
work=$(mktemp -d "${TMPDIR:-/tmp}/cool-ai-run-XXXXXX") || exit 1
trap 'rm -rf "$work"' EXIT
trap 'exit 130' INT TERM HUP

: "${EMACS:=emacs}"
: "${JOBS:=$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 2)}"
REGEXP=${1:-.}
copy=$work/cool-ai
export EMACS REGEXP copy work

mkdir "$copy" &&
    (cd "$root" && cp cool-ai.el README.md .elpaignore "$copy" &&
         for folder in core display emacs session editing test; do
             mkdir "$copy/$folder" && cp "$folder"/*.el "$copy/$folder" ||
                 exit 1
         done) || exit 1

echo "Compiling with $("$EMACS" --version | head -n 1)"
(cd "$copy" && HOME=$work "$EMACS" -Q --batch \
    --eval '(setq byte-compile-error-on-warn t)' \
    -L . -L core -L display -L emacs -L session -L editing \
    -f batch-byte-compile cool-ai.el core/*.el display/*.el emacs/*.el \
    session/*.el editing/*.el) || {
    echo "It does not compile"
    exit 1
}

# Each file runs in an Emacs of its own. What it prints is only of interest if
# something went wrong.
cat > "$work/one.sh" <<'END'
name=$(basename "$1" -tests.el)
home=$work/home-$name
mkdir "$home"
cd "$copy/test" || exit 1
if HOME=$home "$EMACS" -Q --batch --eval '(setq ert-quiet t)' \
       -l "$1" --eval '(ert-run-tests-batch-and-exit (getenv "REGEXP"))' \
       > "$home.out" 2>&1
then sed -n "s/^Ran \([1-9][0-9]*\) tests.*/${name#cool-ai-}: \1 fine/p" \
         "$home.out"
else
    echo "${name#cool-ai-}: something went wrong"
    cat -s "$home.out"
    touch "$work/failed"
fi
END
(cd "$copy/test" && ls ./*-tests.el) | xargs -n 1 -P "$JOBS" sh "$work/one.sh"

if [ -e "$work/failed" ]; then
    echo "Some tests failed"
    exit 1
fi
echo "All tests are fine"
