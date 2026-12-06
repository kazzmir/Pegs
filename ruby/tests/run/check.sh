#!/bin/sh
set -eu

check() {
    file=$1
    expected=$2
    actual=$(./ruby/ruby "ruby/tests/run/$file.rb")
    if [ "$actual" != "$expected" ]; then
        printf '%s: expected output <%s>, got <%s>\n' "$file.rb" "$expected" "$actual" >&2
        exit 1
    fi
}

check test1 2
check test2 10
check test3 6
check test4 5,5,5,5
check test5 87
# This program only prints when an assertion fails.
check test_array ''

printf 'Ruby runtime smoke tests passed.\n'
