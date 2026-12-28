#!/usr/bin/env bash

# Synopsis:
# Build the program in a folder once, so bin/run-program.sh can run it any number of times.

# Arguments:
# $1: path to the folder that holds the program: a dune project with main.ml as its entry file

# Environment:
# INTEROP_CALLS, if set, is the path of the calls pipe. The build sends @launched on it.

# Output:
# dune's output, error output and exit code.
# The built program is left in the folder as _build/default/main.exe,
# and a copy that sends each print with its line as _trace/default/main.exe.

# Example:
# ./bin/build-program.sh path/to/program/folder/

if [ -z "$1" ]; then
    echo "usage: ./bin/build-program.sh path/to/program/folder/" >&2
    exit 1
fi

features='tests.results_per_test tests.task_ids programs.stdout'
traced_features='programs.stdout_per_line'

if [ -n "${INTEROP_CALLS:-}" ]; then
    exec 9> "${INTEROP_CALLS}"
fi

cd "$1" || exit 1
rm -rf _trace

dune build --root . --no-print-directory ./main.exe
status=$?

# The world's keep_frames.ml adds the tracer calls to main.ml in a second build.
# It reads the type of every variable from the first build's typed tree, which
# dune writes when it compiles main.ml to bytecode. If the second build fails,
# bin/run-program.sh runs the first build's program, untraced.
if [ "${status}" -eq 0 ]; then
    if dune build --root . --no-print-directory ./.main.eobjs/byte/dune__exe__Main.cmo > /dev/null 2>&1 &&
        WORLDS_FEATURES="${traced_features}" WORLDS_CMT="${PWD}/_build/default/.main.eobjs/byte/dune__exe__Main.cmt" \
            dune build --root . --no-print-directory --build-dir _trace ./main.exe > /dev/null 2>&1; then
        echo "${traced_features}" > _trace/features
        features="${features} ${traced_features}"
    else
        rm -rf _trace
    fi
fi

if [ -n "${INTEROP_CALLS:-}" ]; then
    printf '@launched\t%s\n' "${features// /$'\t'}" >&9
fi

exit "${status}"
