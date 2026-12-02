default rel

global main
extern fread
extern stdin
extern printf
extern part1
extern part2

section .rodata
    answer_format db "%ld", 10, 0

section .bss
    input_buffer resb 8388608

section .text
main:
    push rbp
    mov rbp, rsp

    lea rdi, [input_buffer]
    mov esi, 1
    mov edx, 8388607
    mov rcx, [stdin]
    call fread
    lea rdi, [input_buffer]
    add rdi, rax
    mov byte [rdi], 0

    lea rdi, [input_buffer]
    call part1
    mov rsi, rax
    lea rdi, [answer_format]
    xor eax, eax
    call printf

    lea rdi, [input_buffer]
    call part2
    mov rsi, rax
    lea rdi, [answer_format]
    xor eax, eax
    call printf

    xor eax, eax
    pop rbp
    ret
