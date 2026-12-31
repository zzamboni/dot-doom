#!/bin/sh
# Run the independent test suites without modifying the configuration checkout.
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
cd "$root"
emacs=${EMACS:-emacs}
suite=${1:-quick}
if [ "$#" -gt 0 ]; then shift; fi

case "$suite" in
    quick)
        exec "$emacs" -Q --batch "$@" \
            -l tests/tangle.el -l tests/org-safety.el \
            -f ert-run-tests-batch-and-exit
        ;;
    hugo|completion)
        # --batch skips normal Doom startup; a new terminal session exercises
        # the installed Doom profile instead. Never reuse an existing server.
        export DOT_DOOM_TEST_SUITE="$suite"
        exec "$emacs" -nw --no-desktop --debug-init "$@" \
            -l "$root/tests/run-doom.el"
        ;;
    -h|--help|help)
        printf '%s\n' 'Usage: tests/run.sh [quick|hugo|completion] [Emacs options...]' \
            '  quick       Tangle verification + Org safety tests (default)' \
            '  hugo        Heading links + Hugo asset layout, in a fresh Doom session' \
            '  completion  Completion integration, in a fresh Doom session' \
            'Set EMACS to select the Emacs executable.'
        ;;
    *)
        printf 'Unknown test suite: %s (see tests/run.sh --help)\n' "$suite" >&2
        exit 2
        ;;
esac
