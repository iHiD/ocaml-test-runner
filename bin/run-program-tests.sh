#!/usr/bin/env bash

# Synopsis:
# Test bin/build-program.sh and bin/run-program.sh by building the programs in
# program-tests/ and running them with a stand-in for the caller on the other
# end of the two named pipes.

# Output:
# Outputs what differs from the expected calls, output and exit codes.

# Example:
# ./bin/run-program-tests.sh

exit_code=0
work_dir=$(mktemp -d)

# Copies a program's folder to a place the build can write to, and builds it.
# The build's events go to the file build-calls.
# $1: program folder
build_program() {
    rm -rf "${work_dir}/program"
    cp -r "$1" "${work_dir}/program"
    # A folder that holds only main.ml uses the maze world's files.
    if [ ! -e "$1/dune" ]; then
        for file in dune dune-project interop.ml keep_frames.ml maze.ml; do
            cp "program-tests/maze/${file}" "${work_dir}/program/"
        done
    fi
    INTEROP_CALLS="${work_dir}/build-calls" bin/build-program.sh "${work_dir}/program" > "${work_dir}/build-output" 2>&1
    build_exit_code=$?
}

# Runs the built program, records each line it sends, and answers each one with the given reply.
# $1: reply to each call
run_program() {
    rm -f "${work_dir}/calls" "${work_dir}/replies"
    mkfifo "${work_dir}/calls" "${work_dir}/replies"
    : > "${work_dir}/received"

    INTEROP_CALLS="${work_dir}/calls" INTEROP_REPLIES="${work_dir}/replies" \
        bin/run-program.sh "${work_dir}/program" > "${work_dir}/output" 2>&1 &
    program=$!

    # A program that never opens the pipes would leave these opens waiting, so they run in the background.
    (
        exec 3< "${work_dir}/calls" 4> "${work_dir}/replies"
        while IFS= read -r call <&3; do
            echo "${call}" >> "${work_dir}/received"
            case "${call}" in @*) continue ;; esac
            case "${call}" in
                program_started*) printf 'ok\n' >&4 ;;
                *) printf '%b\n' "$1" >&4 ;;
            esac
        done
    ) &
    caller=$!

    wait "${program}"
    program_exit_code=$?
    # The caller stops once the program closes the pipe, after its last events.
    # A program that never opened the pipe leaves it waiting, so it is stopped after 2 seconds.
    for _ in $(seq 20); do
        kill -0 "${caller}" 2> /dev/null || break
        sleep 0.1
    done
    kill "${caller}" 2> /dev/null
    wait "${caller}" 2> /dev/null
}

check() {
    if [ "$2" != "$3" ]; then
        echo "$1: expected '$3', got '$2'"
        exit_code=1
    fi
}

echo "maze: one build, then three runs of it"
build_program program-tests/maze
check "maze: build exit code" "${build_exit_code}" 0
check "maze: build output" "$(cat "${work_dir}/build-output")" ""
# The runs below would fail if they built the program again.
rm "${work_dir}/program/main.ml"

echo "maze: comparing the calls to expected_calls.txt"
run_program 'ok\ttrue'
diff "${work_dir}/received" program-tests/maze/expected_calls.txt || exit_code=1
check "maze: exit code" "${program_exit_code}" 0
check "maze: output" "$(cat "${work_dir}/output")" ""

echo "maze: a failed call stops the program"
run_program 'error\tYou walked into a wall'
check "maze, failed call: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors programs.executed_lines programs.stdout_per_line,program_started 0,@line_started 8,move 8,"
check "maze, failed call: exit code" "${program_exit_code}" 1

echo "maze: a done reply ends the program"
run_program 'done'
check "maze, done: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors programs.executed_lines programs.stdout_per_line,program_started 0,@line_started 8,move 8,"
check "maze, done: exit code" "${program_exit_code}" 0

echo "does-not-compile: the compiler's error and exit code come back from the build"
build_program program-tests/does-not-compile
check "does-not-compile: build exit code" "${build_exit_code}" 1
grep -q 'File "main.ml", line 2,' "${work_dir}/build-output" || {
    echo "does-not-compile: the build's output has no compile error for line 2"
    cat "${work_dir}/build-output"
    exit_code=1
}
check "does-not-compile: build calls" "$(cut -f 1-8 "${work_dir}/build-calls" | tr '\n\t' ', ')" \
    "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors,@error_raised compile 2  This constant has type string but an expression was expected of type\\n         int file main.ml start_column,"
grep -qF "$(printf '\tstart_column\t21\tend_line\t2\tend_column\t26\traw\tFile "main.ml", line 2, characters 20-25:\\n')" "${work_dir}/build-calls" || {
    echo "does-not-compile: the error event has the wrong columns or raw text"
    cat "${work_dir}/build-calls"
    exit_code=1
}

echo "does-not-compile: a program that wasn't built doesn't run"
run_program 'ok'
check "does-not-compile: exit code" "${program_exit_code}" 1
grep -q "Run bin/build-program.sh first" "${work_dir}/output" || {
    echo "does-not-compile: the output doesn't say that the program wasn't built"
    exit_code=1
}

echo "traced: the program sends each line it runs and each variable it sets"
build_program program-tests/traced
check "traced: build exit code" "${build_exit_code}" 0
check "traced: build calls" "$(cat "${work_dir}/build-calls")" "$(head -1 program-tests/traced/expected_calls.txt)"
run_program 'ok\ttrue'
diff "${work_dir}/received" program-tests/traced/expected_calls.txt || exit_code=1
check "traced: exit code" "${program_exit_code}" 0

echo "long-loop: after 10,000 lines the program stops sending them and carries on"
build_program program-tests/long-loop
run_program 'ok'
check "long-loop: lines" "$(grep -c '^@line_started' "${work_dir}/received")" 10000
check "long-loop: end" "$(tail -2 "${work_dir}/received" | tr '\n\t' ', ')" "@lines_stopped 6,move 8,"

echo "syntax-error: the build sends the parser's error with the kind syntax"
build_program program-tests/syntax-error
check "syntax-error: build exit code" "${build_exit_code}" 1
check "syntax-error: build calls" "$(sed -n 2p "${work_dir}/build-calls" | cut -f 1-5)" "$(printf '@error_raised\tsyntax\t5\t\tSyntax error')"

echo "crashes: an exception that nothing catches is sent with its frames in main.ml"
build_program program-tests/crashes
check "crashes: build exit code" "${build_exit_code}" 0
run_program 'ok'
check "crashes: exit code" "${program_exit_code}" 2
check "crashes: calls" "$(grep -v '^@error_raised\|^@line_started\|^@variable_changed' "${work_dir}/received" | tr '\n\t' ', ')" \
    "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors programs.executed_lines programs.stdout_per_line,program_started 0,move 7,@error_frame_added 6 main.ml walk,@error_frame_added 11 main.ml ,"
check "crashes: error" "$(grep '^@error_raised' "${work_dir}/received" | cut -f 1-11)" \
    "$(printf '@error_raised\truntime\t6\tBlocked\tBlocked("wall ahead")\tfile\tmain.ml\tstart_column\t21\tend_line\t6')"
grep -q 'Fatal error: exception Dune__exe__Main.Blocked("wall ahead")' "${work_dir}/output" || {
    echo "crashes: the error output doesn't have the exception"
    cat "${work_dir}/output"
    exit_code=1
}

echo "prints: each print is sent with its line, and a student's own print_endline is left alone"
build_program program-tests/prints
check "prints: build exit code" "${build_exit_code}" 0
run_program 'ok'
diff "${work_dir}/received" program-tests/prints/expected_calls.txt || exit_code=1
check "prints: output" "$(cat "${work_dir}/output")" ""

echo "untraced: if the traced build fails, the program runs untraced"
build_program program-tests/untraced
check "untraced: build exit code" "${build_exit_code}" 0
check "untraced: build output" "$(cat "${work_dir}/build-output")" ""
run_program 'ok'
check "untraced: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors,program_started 0,move 10,"

echo "warnings: the build shows the compiler's warnings about main.ml once, and the program runs traced"
build_program program-tests/warnings
check "warnings: build exit code" "${build_exit_code}" 0
check "warnings: warnings for line 4" "$(grep -c 'File "main.ml", line 4, characters 6-12:' "${work_dir}/build-output")" 1
check "warnings: unused variable" "$(grep -c 'unused variable unused' "${work_dir}/build-output")" 1
check "warnings: traced" "$(grep -c programs.executed_lines "${work_dir}/build-calls")" 1
check "warnings: prints traced" "$(grep -c programs.stdout_per_line "${work_dir}/build-calls")" 1

echo "untraced-warnings: if the traced build fails, the build still shows the warnings once"
build_program program-tests/untraced-warnings
check "untraced-warnings: build exit code" "${build_exit_code}" 0
check "untraced-warnings: warnings for line 9" "$(grep -c 'File "main.ml", line 9, characters 6-12:' "${work_dir}/build-output")" 1
check "untraced-warnings: unused variable" "$(grep -c 'unused variable unused' "${work_dir}/build-output")" 1
check "untraced-warnings: traced" "$(grep -c programs.executed_lines "${work_dir}/build-calls")" 0
check "untraced-warnings: prints traced" "$(grep -c programs.stdout_per_line "${work_dir}/build-calls")" 0
run_program 'ok'
check "untraced-warnings: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched tests.results_per_test tests.task_ids programs.stdout programs.structured_errors,program_started 0,move 11,"

rm -r "${work_dir}"
exit ${exit_code}
