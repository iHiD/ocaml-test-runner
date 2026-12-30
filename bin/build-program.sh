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
# The built program is left in the folder as _trace/default/main.exe if it sends
# the lines it runs and what it prints, and as _build/default/main.exe if it doesn't.

# Example:
# ./bin/build-program.sh path/to/program/folder/

if [ -z "$1" ]; then
    echo "usage: ./bin/build-program.sh path/to/program/folder/" >&2
    exit 1
fi

features='tests.results_per_test tests.task_ids programs.stdout programs.structured_errors'
traced_features='programs.executed_lines programs.stdout_per_line'
bin_dir=$(cd "$(dirname "$0")" && pwd)

if [ -n "${INTEROP_CALLS:-}" ]; then
    exec 9> "${INTEROP_CALLS}"
fi

cd "$1" || exit 1
rm -rf _trace

# Compiling main.ml to bytecode gives the compiler's errors and warnings about
# the student's own code. It also writes the typed tree that the world's
# keep_frames.ml reads to add the tracer calls with the type of each variable.
output=$(mktemp)
dune build --root . --no-print-directory ./.main.eobjs/byte/dune__exe__Main.cmo > "${output}" 2>&1
status=$?

# The traced program is built next, in the same build folder, so dune reuses
# what it has already compiled. The world's dune file makes the preprocessing
# depend on WORLDS_FEATURES, so dune runs keep_frames.ml again when it changes.
# A world without that dependency gets its traced program built in _trace.
# If the traced build fails, the plain build that follows gives the program,
# with any error the compiler only finds in native code.
if grep -q 'env_var WORLDS_FEATURES' dune; then trace_dir=_build; else trace_dir=_trace; fi
if [ "${status}" -eq 0 ]; then
    if WORLDS_FEATURES="${traced_features}" WORLDS_CMT="${PWD}/_build/default/.main.eobjs/byte/dune__exe__Main.cmt" \
        dune build --root . --no-print-directory --build-dir "${trace_dir}" ./main.exe > /dev/null 2>&1; then
        if [ "${trace_dir}" = _build ]; then
            mkdir -p _trace/default
            mv _build/default/main.exe _trace/default/main.exe
        fi
        echo "${traced_features}" > _trace/features
        features="${features} ${traced_features}"
    else
        rm -rf _trace
        dune build --root . --no-print-directory ./main.exe > "${output}" 2>&1
        status=$?
    fi
fi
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
