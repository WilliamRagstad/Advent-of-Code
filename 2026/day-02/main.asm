global part1
global part2

section .rodata
    waypoint_pattern db "roygbv"
    waypoint_length db 6
section .text

; assign one register to the distance counter ECX
; index in waypoints pattern is distance mod length.
; Input: RDI = null-terminated text. Output: RAX = answer.
part1:
    sub rsp, 8
    call walk
    add rsp, 8
    ret

; Input: RDI = null-terminated robot program text. Output: RAX = distance traveled
walk:
    xor r8d, r8d          ; current position (0..5)
    xor r9d, r9d          ; total distance

.step:
    movzx ecx, byte [rdi]
    test cl, cl
    jz .done
    cmp cl, 10
    je .done
    cmp cl, 13
    je .done
    xor edx, edx
.search:
    inc edx
    cmp edx, 7
    je .step_done
    lea eax, [r8d + edx]
    cmp eax, 6
    jb .index_ready
    sub eax, 6
.index_ready:
    lea rsi, [rel waypoint_pattern]
    cmp cl, byte [rsi + rax]
    jne .search
.step_done:
    add r9d, edx
    lea eax, [r8d + edx]
    xor edx, edx
    mov ecx, 6
    div ecx
    mov r8d, edx
    inc rdi
    jmp .step

.done:
    mov eax, r9d
    ret

; Input: RDI = null-terminated text. Output: RAX = answer.
part2:
    sub rsp, 24
    xor eax, eax
    mov [rsp], rax
    mov [rsp + 8], rax
    mov [rsp + 16], rax
    xor r8d, r8d          ; current color index
    xor r9d, r9d          ; total distance
.count:
    movzx ecx, byte [rdi]
    test cl, cl
    jz .choose
    cmp cl, 10
    je .choose
    cmp cl, 13
    je .choose
    xor eax, eax
.find_color:
    lea rdx, [rel waypoint_pattern]
    cmp cl, byte [rdx + rax]
    je .count_color
    inc eax
    cmp eax, 6
    jb .find_color
.count_color:
    cmp eax, 6
    jae .next_char
    inc dword [rsp + rax*4]
.next_char:
    inc rdi
    jmp .count

.choose:
    xor r10d, r10d        ; greatest available distance
    xor r11d, r11d        ; selected color index
    mov ecx, 1
.scan:
    lea eax, [r8d + ecx]
    cmp eax, 6
    jb .scan_index
    sub eax, 6
.scan_index:
    cmp dword [rsp + rax*4], 0
    je .scan_next
    mov r10d, ecx
    mov r11d, eax
.scan_next:
    inc ecx
    cmp ecx, 6
    jbe .scan
    test r10d, r10d
    jz .finished
    add r9d, r10d
    dec dword [rsp + r11*4]
    mov r8d, r11d
    jmp .choose
.finished:
    mov eax, r9d
    add rsp, 24
    ret
