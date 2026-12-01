global solve_both
global part1
global part2

section .bss
    frequencies resd 1000

section .text
; Input: RDI = null-terminated input text. Output: RAX = frequency table.
count_ids:
    push rbx
    push r12
    mov r12, rdi
    lea rbx, [rel frequencies]
    mov rdi, rbx
    xor eax, eax
    mov ecx, 1000
    rep stosd
    mov rdi, r12
.parse:
    movzx eax, byte [rdi]
    test al, al
    jz .done
    cmp al, '0'
    jb .skip
    cmp al, '9'
    ja .skip
    xor r9d, r9d
.digits:
    movzx eax, byte [rdi]
    cmp al, '0'
    jb .number_done
    cmp al, '9'
    ja .number_done
    imul r9d, r9d, 10
    sub eax, '0'
    add r9d, eax
    inc rdi
    jmp .digits
.number_done:
    cmp r9d, 1000
    jae .parse
    inc dword [rbx + r9*4]
    jmp .parse
.skip:
    inc rdi
    jmp .parse
.done:
    mov rax, rbx
    pop r12
    pop rbx
    ret

; Input: RDI = text. Output: RAX = Part 1, RDX = Part 2.
solve_both:
    push rbx
    push rbp
    push r12
    push r13
    push r14
    push r15
    sub rsp, 8
    call count_ids
    mov rbx, rax

    xor r10d, r10d          ; ID
    xor r8d, r8d            ; highest ID 1
    xor r9d, r9d            ; highest count 1
    xor r11d, r11d          ; highest ID 2
    xor r12d, r12d          ; highest count 2
    xor r13d, r13d          ; highest ID 3
    xor r14d, r14d          ; highest count 3
    mov r15d, 0xffffffff    ; lowest ID 1
    mov ebp, 0xffffffff     ; lowest count 1
    mov esi, 0xffffffff     ; lowest ID 2
    mov edi, 0xffffffff     ; lowest count 2
    mov edx, 0xffffffff    ; lowest ID 3
    mov ecx, 0xffffffff    ; lowest count 3
.scan:
    cmp r10d, 1000
    jae .done
    mov eax, [rbx + r10*4]

    cmp eax, r9d
    jbe .high2
    mov r13d, r11d
    mov r14d, r12d
    mov r11d, r8d
    mov r12d, r9d
    mov r8d, r10d
    mov r9d, eax
    jmp .low
.high2:
    cmp eax, r12d
    jbe .high3
    mov r13d, r11d
    mov r14d, r12d
    mov r11d, r10d
    mov r12d, eax
    jmp .low
.high3:
    cmp eax, r14d
    jbe .low
    mov r13d, r10d
    mov r14d, eax

.low:
    test eax, eax
    jz .next
    cmp eax, ebp
    jae .low2
    mov edx, esi
    mov ecx, edi
    mov esi, r15d
    mov edi, ebp
    mov r15d, r10d
    mov ebp, eax
    jmp .next
.low2:
    cmp eax, edi
    jae .low3
    mov edx, esi
    mov ecx, edi
    mov esi, r10d
    mov edi, eax
    jmp .next
.low3:
    cmp eax, ecx
    jae .next
    mov edx, r10d
    mov ecx, eax
.next:
    inc r10d
    jmp .scan

.done:
    mov eax, r8d
    imul rax, r11
    imul rax, r13
    mov r12, rax
    mov eax, r15d
    imul rax, rsi
    imul rax, rdx
    mov rdx, rax
    mov rax, r12
    add rsp, 8
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbp
    pop rbx
    ret

; Individual entry points remain available when needed.
part1:
    sub rsp, 8
    call solve_both
    add rsp, 8
    ret

part2:
    sub rsp, 8
    call solve_both
    mov rax, rdx
    add rsp, 8
    ret
