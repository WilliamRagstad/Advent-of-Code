global part1
global part2

section .rodata
    waypoint_pattern db "roygbv"
    waypoint_length db 6
section .text

; assign one register to the distance counter ECX
; index in waypoints pattern is distance mod length.
;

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
part1:
    sub rsp, 8
    call walk
    add rsp, 8
    ret

; Input: RDI = null-terminated text. Output: RAX = answer.
part2:
    xor eax, eax
    ret
