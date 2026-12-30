#!/usr/bin/env bash

# Synopsis:
# Run the program in a folder once, after bin/build-program.sh has built it.

# Arguments:
# $1: path to the folder that holds the program

# Environment:
# INTEROP_CALLS and INTEROP_REPLIES are the paths of two named pipes, set by the caller.
# The program inherits them, and its library uses them to talk to the caller.

# Output:
# The program's output, error output and exit code.

# Example:
# INTEROP_CALLS=/tmp/calls INTEROP_REPLIES=/tmp/replies ./bin/run-program.sh path/to/program/folder/

if [ -z "$1" ]; then
    echo "usage: ./bin/run-program.sh path/to/program/folder/" >&2
    exit 1
fi

features='tests.results_per_test tests.task_ids programs.stdout programs.structured_errors'

# The program inherits this open end of the calls pipe, so a caller that reads
# the pipe until it closes also reads the program's calls.
if [ -n "${INTEROP_CALLS:-}" ]; then
    exec 9> "${INTEROP_CALLS}"
fi

cd "$1" || exit 1

# The build leaves a traced program if it could build one.
program=_build/default/main.exe
if [ -x _trace/default/main.exe ]; then
    program=_trace/default/main.exe
    features="${features} $(cat _trace/features)"
fi

if [ -n "${INTEROP_CALLS:-}" ]; then
    printf '@launched\t%s\n' "${features// /$'\t'}" >&9
fi

if [ ! -x "${program}" ]; then
    echo "$1 has no built program. Run bin/build-program.sh first." >&2
    exit 1
fi

# The program's library reads the features. With programs.structured_errors,
# it sends an exception that nothing catches as @error_raised.
export WORLDS_FEATURES="${features}"
exec "${program}"
