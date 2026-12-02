global part1
global part2

section .bss
    frequencies resd 1000
    last_input resq 1

section .text
; Input: RDI = null-terminated text. Output: RAX = frequency table.
count_ids:
    push rbx
    push r12
    mov r12, rdi
    lea rbx, [rel frequencies]
    cmp r12, [rel last_input]
    je .cached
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
    mov [rel last_input], r12
.cached:
    mov rax, rbx
    pop r12
    pop rbx
    ret

; Input: RDI = frequency table, ESI = 0 for most / 1 for least.
; Output: RAX = product of the three matching IDs.
product_of_three:
    push rbx
    push r12
    mov rbx, rdi
    mov r12d, esi
    xor r10d, r10d
    xor r11d, r11d
    xor ecx, ecx
    xor edx, edx
    xor esi, esi
    xor r8d, r8d
    xor r9d, r9d
    test r12d, r12d
    jz .rank
    mov r11d, 0xffffffff
    mov ecx, 0xffffffff
    mov edx, 0xffffffff
    mov esi, 0xffffffff
    mov r8d, 0xffffffff
    mov r9d, 0xffffffff
.rank:
    cmp r10d, 1000
    jae .done
    mov eax, [rbx + r10*4]
    test r12d, r12d
    jnz .least
    cmp eax, ecx
    ja .first
    cmp eax, esi
    ja .second
    cmp eax, r9d
    ja .third
    jmp .next
.least:
    test eax, eax
    jz .next
    cmp eax, ecx
    jb .first
    cmp eax, esi
    jb .second
    cmp eax, r9d
    jb .third
    jmp .next
.first:
    mov r8d, edx
    mov r9d, esi
    mov edx, r11d
    mov esi, ecx
    mov r11d, r10d
    mov ecx, eax
    jmp .next
.second:
    mov r8d, edx
    mov r9d, esi
    mov edx, r10d
    mov esi, eax
    jmp .next
.third:
    mov r8d, r10d
    mov r9d, eax
.next:
    inc r10d
    jmp .rank
.done:
    mov eax, r11d
    imul rax, rdx
    imul rax, r8
    pop r12
    pop rbx
    ret

part1:
    sub rsp, 8
    call count_ids
    mov rdi, rax
    xor esi, esi
    call product_of_three
    add rsp, 8
    ret

part2:
    sub rsp, 8
    call count_ids
    mov rdi, rax
    mov esi, 1
    call product_of_three
    mov qword [rel last_input], 0
    add rsp, 8
    ret
