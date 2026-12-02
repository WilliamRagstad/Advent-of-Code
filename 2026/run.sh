#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 1 || ! $1 =~ ^day([1-9]|1[0-9]|2[0-5])$ ]]; then
  printf 'Usage: %s day1..day25\n' "$0" >&2
  exit 2
fi

if ! command -v nasm >/dev/null 2>&1; then
  printf 'Error: NASM not found. Install NASM to build solutions.\n' >&2
  exit 127
fi

day=$(printf '%02d' "${1#day}")
day_dir="$(dirname "$(readlink -f "$0")")/day-$day"
year_dir=$(dirname "$(readlink -f "$0")")
tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

if [[ ! -f $day_dir/main.asm ]]; then
  printf 'Error: missing source: %s/main.asm\n' "$day_dir" >&2
  exit 1
fi

nasm -f elf64 "$day_dir/main.asm" -o "$tmp_dir/solution.o"
nasm -f elf64 "$year_dir/test.asm" -o "$tmp_dir/test.o"
gcc -no-pie "$tmp_dir/test.o" "$tmp_dir/solution.o" -o "$tmp_dir/main"

if [[ -f $day_dir/test.txt ]]; then
  "$tmp_dir/main" < "$day_dir/test.txt"
fi

if [[ -f $day_dir/input.txt ]]; then
  "$tmp_dir/main" < "$day_dir/input.txt"
elif [[ ! -f $day_dir/test.txt ]]; then
  "$tmp_dir/main"
fi
