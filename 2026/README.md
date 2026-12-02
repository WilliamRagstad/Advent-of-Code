<div align=center>
    <h1>Advent of Code | NASM x86-64</h1>
    <em>By William Rågstad, 2026</em>
</div>

## Introduction

This year, I'm solving the Advent of Code puzzles in NASM x86-64 assembly on Linux.

You can find all tasks on [AoC 2026](https://adventofcode.com/2026).

## Run tasks

Install NASM and GCC. From the repository root, run a day with:

```sh
./2026/run.sh day1
```

The runner assembles the day's `main.asm`, links it with the shared `test.asm` and the system C library, then runs the program with that day's `input.txt` on standard input.

Each day lives in a zero-padded directory such as `01/` or `02/`. Create a new day from the root template:

```sh
mkdir 2026/03
cp 2026/template.asm 2026/03/main.asm
```

Each `main.asm` exports `part1` and `part2`. Both receive a null-terminated input pointer in `RDI` and return their answer in `RAX`.
