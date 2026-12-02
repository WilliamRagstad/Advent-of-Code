#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 1 || ! $1 =~ ^day([1-9]|1[0-9]|2[0-5])$ ]]; then
  printf 'Usage: %s day1..day25\n' "$0" >&2
  exit 2
fi

day=$(printf '%02d' "${1#day}")
script_dir=$(dirname "$(readlink -f "$0")")
day_dir="$script_dir/$day"
tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

nasm -f elf64 "$day_dir/main.asm" -o "$tmp_dir/solution.o"
nasm -f elf64 "$script_dir/run.asm" -o "$tmp_dir/run.o"
gcc -no-pie "$tmp_dir/run.o" "$tmp_dir/solution.o" -o "$tmp_dir/main"

ran_tests=0
tests_failed=0
for test_file in "$day_dir"/test*.txt; do
  [[ -f $test_file && $test_file != *_ans.txt ]] || continue
  ran_tests=1
  test_number=${test_file##*/test}
  test_number=${test_number%.txt}
  answer_file="${test_file%.txt}_ans.txt"
  actual_output=$("$tmp_dir/main" < "$test_file")
  mapfile -t actual_values <<< "$actual_output"
  if [[ -f $answer_file ]] && diff -q "$answer_file" <(printf '%s\n' "$actual_output") >/dev/null; then
    printf 'test %s: \033[32mpass\033[0m\n' "$test_number"
    continue
  fi
  tests_failed=1
  expected_values=()
  [[ -f $answer_file ]] && mapfile -t expected_values < "$answer_file"
  printf 'test %s:\n' "$test_number"
  [[ -f $answer_file ]] || printf '  missing expected file %s\n' "${answer_file##*/}"
  for index in 0 1; do
    part=$((index + 1))
    actual=${actual_values[$index]-missing}
    expected=${expected_values[$index]-missing}
    if [[ $actual == "$expected" && -f $answer_file ]]; then
      printf '  part %s: \033[33m%s\033[0m \033[32mpass\033[0m\n' "$part" "$actual"
    else
      printf '  part %s: \033[33m%s\033[0m \033[31mexpected\033[0m \033[33m%s\033[0m\n' \
        "$part" "$actual" "$expected"
    fi
  done
done
(( ran_tests )) && printf '\n'

if [[ -f $day_dir/input.txt ]]; then
  final_output=$("$tmp_dir/main" < "$day_dir/input.txt")
  mapfile -t final_values <<< "$final_output"
  printf 'solution:\n  part 1: \033[33m%s\033[0m\n  part 2: \033[33m%s\033[0m\n' \
    "${final_values[0]-missing}" "${final_values[1]-missing}"
fi

exit "$tests_failed"
