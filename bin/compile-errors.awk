# Reads dune's output and prints one @error_raised line for each error in main.ml.
#
# Variables:
# kind: syntax or compile
#
# Each error in dune's output starts with a line such as
#   File "main.ml", line 2, characters 14-17:
# or, for a span over several lines,
#   File "main.ml", lines 2-3, characters 10-5:
# then a copy of the code, then "Error: " and the message, which can go on over
# the following lines. Characters count from 0 and the end is exclusive, so
# 14-17 is sent as start_column 15 and end_column 18.
#
# Example:
# awk -v kind=compile -f bin/compile-errors.awk build-output

function escape(text,    out, i, c) {
    out = ""
    for (i = 1; i <= length(text); i++) {
        c = substr(text, i, 1)
        if (c == "\\") out = out "\\\\"
        else if (c == "\t") out = out "\\t"
        else if (c == "\n") out = out "\\n"
        else if (c == "\r") out = out "\\r"
        else out = out c
    }
    return out
}

function send(    fields) {
    if (file == "main.ml" && message != "") {
        sub(/\n+$/, "", message)
        sub(/\n+$/, "", raw)
        fields = "@error_raised\t" kind "\t" line "\t\t" escape(message) "\tfile\tmain.ml"
        if (start_column != "") {
            fields = fields "\tstart_column\t" start_column "\tend_line\t" end_line "\tend_column\t" end_column
        }
        print fields "\traw\t" escape(raw)
        # OCaml stops at its first syntax error, and anything after it would follow from it.
        if (kind == "syntax") done = 1
    }
    file = ""
    message = ""
}

done { next }

/^File "/ {
    send()
    if (done) next
    raw = $0
    in_message = 0
    file = substr($0, 7)
    file = substr(file, 1, index(file, "\"") - 1)
    numbers = substr($0, 8 + length(file))
    gsub(/[^0-9]+/, " ", numbers)
    n = split(numbers, part, " ")
    line = part[1]
    end_line = line
    start_column = ""
    if ($0 ~ /, lines [0-9]+-[0-9]+, characters/ && n >= 4) {
        end_line = part[2]
        start_column = part[3] + 1
        end_column = part[4] + 1
    } else if (n >= 3) {
        start_column = part[2] + 1
        end_column = part[3] + 1
    }
    next
}

file == "" { next }

{ raw = raw "\n" $0 }

/^Error: / {
    message = substr($0, 8)
    in_message = 1
    next
}

/^Warning/ {
    file = ""
    next
}

in_message { message = message "\n" $0 }

END { send() }
