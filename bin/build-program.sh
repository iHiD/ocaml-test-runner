#!/usr/bin/env bash

# Synopsis:
# Build the program in a folder once, so bin/run-program.sh can run it any number of times.

# Arguments:
# $1: path to the folder that holds the program: a dune project with main.ml as its entry file

# Environment:
# INTEROP_CALLS, if set, is the path of the calls pipe. The build sends @launched on it,
# and one @error_raised for each error in main.ml if the build fails.

# Output:
# dune's output, error output and exit code.
# The built program is left in the folder as _build/default/main.exe.

# Example:
# ./bin/build-program.sh path/to/program/folder/

if [ -z "$1" ]; then
    echo "usage: ./bin/build-program.sh path/to/program/folder/" >&2
    exit 1
fi

features='tests.results_per_test tests.task_ids programs.stdout programs.structured_errors'
bin_dir=$(cd "$(dirname "$0")" && pwd)

if [ -n "${INTEROP_CALLS:-}" ]; then
    exec 9> "${INTEROP_CALLS}"
fi

cd "$1" || exit 1

output=$(mktemp)
dune build --root . --no-print-directory ./main.exe > "${output}" 2>&1
status=$?
cat "${output}" >&2

if [ -n "${INTEROP_CALLS:-}" ]; then
    printf '@launched\t%s\n' "${features// /$'\t'}" >&9
    if [ "${status}" -ne 0 ]; then
        # keep_frames.ml parses main.ml before the compiler sees it, and prints a
        # syntax error in the compiler's own form, so parsing on its own tells the two apart.
        if ocamlc -stop-after parsing -c main.ml > /dev/null 2>&1; then kind=compile; else kind=syntax; fi
        awk -v kind="${kind}" -f "${bin_dir}/compile-errors.awk" "${output}" >&9
    fi
fi

rm "${output}"
exit "${status}"
