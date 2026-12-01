default rel

global main
extern fread
extern stdin
extern printf
extern solve_both

section .rodata
    part1_format db "Part 1: %ld", 10, 0
    part2_format db "Part 2: %ld", 10, 0

section .bss
    input_buffer resb 8388608

section .text
main:
    push rbp
    mov rbp, rsp
    sub rsp, 16

    lea rdi, [input_buffer]
    mov esi, 1
    mov edx, 8388607
    mov rcx, [stdin]
    call fread
    lea rdi, [input_buffer]
    add rdi, rax
    mov byte [rdi], 0

    lea rdi, [input_buffer]
    call solve_both
    mov [rsp + 8], rdx
    mov rsi, rax
    lea rdi, [part1_format]
    xor eax, eax
    call printf

    mov rsi, [rsp + 8]
    lea rdi, [part2_format]
    xor eax, eax
    call printf

    xor eax, eax
    add rsp, 16
    pop rbp
    ret
