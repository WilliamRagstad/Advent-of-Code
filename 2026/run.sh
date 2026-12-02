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
nasm -f elf64 "$script_dir/test.asm" -o "$tmp_dir/test.o"
gcc -no-pie "$tmp_dir/test.o" "$tmp_dir/solution.o" -o "$tmp_dir/main"

ran_tests=false
for test_file in "$day_dir"/test*.txt; do
  [[ -f $test_file ]] || continue
  ran_tests=true
  test_number=${test_file##*/test}
  test_number=${test_number%.txt}
  printf '== Test %s ==\n' "$test_number"
  "$tmp_dir/main" < "$test_file"
done
if [[ $ran_tests == true ]]; then
  printf '\n'
fi

if [[ -f $day_dir/input.txt ]]; then
  printf '== Final solution ==\n'
  "$tmp_dir/main" < "$day_dir/input.txt"
fi
