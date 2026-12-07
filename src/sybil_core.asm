; =====================================================================
;  SYBIL — noyau perft écrit à la main en assembleur x86-64 (NASM)
;  Génération des coups, jouer un coup (copie de la position),
;  détection d'attaque, perft récursif.
;  Même représentation que la version Fortran « lite » (sybil_lite) :
;    pièces : 12 bitboards (octets 0..95), occupation (96..119),
;    tableau des cases (120..183, octet = pièce 0..11 ou 12 = vide),
;    trait (184), roques (188), case en passant (192, -1 si aucune).
;  Attaques des pièces longues par PEXT (BMI2), tables construites par
;  le Fortran au démarrage.
;  Convention d'appel externe : System V (Linux) ; -DWIN pour Windows.
; =====================================================================
default rel

%define PC      0
%define OCC     96
%define BRD     120
%define SIDE    184
%define CASTLE  188
%define EP      192

extern sy_rmask, sy_roff, sy_rtab, sy_bmask, sy_boff, sy_btab
extern sy_knight, sy_king, sy_pawn

section .rodata
align 64
cmask:  db 13,15,15,15,12,15,15,14
        times 48 db 15
        db 7,15,15,15,3,15,15,11
pcolor: db 0,0,0,0,0,0,1,1,1,1,1,1

section .text

; ---------------------------------------------------------------------
;  Attaques : %1 = destination (≠ r11), %2 = case (r64), %3 = occupation
; ---------------------------------------------------------------------
%macro ROOK_ATT 3
        lea     r11, [sy_rmask]
        pext    %1, %3, [r11 + %2*8]
        lea     r11, [sy_roff]
        movsxd  r11, dword [r11 + %2*4]
        add     %1, r11
        lea     r11, [sy_rtab]
        mov     %1, [r11 + %1*8]
%endmacro
%macro BISHOP_ATT 3
        lea     r11, [sy_bmask]
        pext    %1, %3, [r11 + %2*8]
        lea     r11, [sy_boff]
        movsxd  r11, dword [r11 + %2*4]
        add     %1, r11
        lea     r11, [sy_btab]
        mov     %1, [r11 + %1*8]
%endmacro

; ajoute un coup : %1 = départ (r32), %2 = arrivée (r32), %3 = drapeau (immédiat)
%macro ADDMV 3
        mov     r11d, %2
        shl     r11d, 6
        or      r11d, %1
        or      r11d, (%3 << 12)
        mov     [r13 + r14*4], r11d
        inc     r14
%endmacro
%macro ADDPROMOS 3
        ADDMV   %1, %2, (%3 + 3)
        ADDMV   %1, %2, (%3 + 0)
        ADDMV   %1, %2, (%3 + 2)
        ADDMV   %1, %2, (%3 + 1)
%endmacro

; ---------------------------------------------------------------------
;  attacked : rdi = position, esi = case, edx = camp attaquant
;  retour eax = 1 si attaquée. Détruit rax, rcx, rsi, r8-r11.
; ---------------------------------------------------------------------
attacked:
        movsxd  rsi, esi
        imul    ecx, edx, 48
        mov     r8d, 1
        sub     r8d, edx
        shl     r8d, 6
        add     r8, rsi
        lea     r9, [sy_pawn]
        mov     rax, [r9 + r8*8]
        and     rax, [rdi + rcx + 0]
        jnz     .yes
        lea     r9, [sy_knight]
        mov     rax, [r9 + rsi*8]
        and     rax, [rdi + rcx + 8]
        jnz     .yes
        lea     r9, [sy_king]
        mov     rax, [r9 + rsi*8]
        and     rax, [rdi + rcx + 40]
        jnz     .yes
        mov     r10, [rdi + OCC + 16]
        BISHOP_ATT rax, rsi, r10
        mov     r8, [rdi + rcx + 16]
        or      r8, [rdi + rcx + 32]
        and     rax, r8
        jnz     .yes
        ROOK_ATT rax, rsi, r10
        mov     r8, [rdi + rcx + 24]
        or      r8, [rdi + rcx + 32]
        and     rax, r8
        jnz     .yes
        xor     eax, eax
        ret
.yes:   mov     eax, 1
        ret

; ---------------------------------------------------------------------
;  gen : rdi = position, rsi = tampon des coups ; retour eax = nombre
; ---------------------------------------------------------------------
%macro PIECES 2                          ; %1 = type de pièce, %2 = sorte d'attaque
        imul    eax, r15d, 48
        mov     rbx, [r12 + rax + %1*8]
%%loop:
        test    rbx, rbx
        jz      %%done
        tzcnt   rcx, rbx
        blsr    rbx, rbx
%if %2 == 1
        lea     r10, [sy_knight]
        mov     rbp, [r10 + rcx*8]
%elif %2 == 2
        mov     r10, [r12 + OCC + 16]
        BISHOP_ATT rbp, rcx, r10
%elif %2 == 3
        mov     r10, [r12 + OCC + 16]
        ROOK_ATT rbp, rcx, r10
%elif %2 == 4
        mov     r10, [r12 + OCC + 16]
        ROOK_ATT rbp, rcx, r10
        BISHOP_ATT rax, rcx, r10
        or      rbp, rax
%else
        lea     r10, [sy_king]
        mov     rbp, [r10 + rcx*8]
%endif
        mov     rax, [r12 + OCC + r15*8]
        andn    rbp, rax, rbp
        mov     eax, r15d
        xor     eax, 1
        mov     r9, [r12 + OCC + rax*8]  ; pièces adverses
%%tl:
        test    rbp, rbp
        jz      %%loop
        tzcnt   rdx, rbp
        blsr    rbp, rbp
        bt      r9, rdx
        jc      %%cap
        ADDMV   ecx, edx, 0
        jmp     %%tl
%%cap:
        ADDMV   ecx, edx, 4
        jmp     %%tl
%%done:
%endmacro

; roque : %1 = masque de droit, %2.. = cases vides (3 max, -1 sinon),
;         %5,%6 = cases non attaquées, %7 = départ, %8 = arrivée, %9 = drapeau
%macro DOCASTLE 9
        test    dword [r12 + CASTLE], %1
        jz      %%no
        cmp     byte [r12 + BRD + %2], 12
        jne     %%no
        cmp     byte [r12 + BRD + %3], 12
        jne     %%no
%if %4 >= 0
        cmp     byte [r12 + BRD + %4], 12
        jne     %%no
%endif
        mov     rdi, r12
        mov     esi, %5
        mov     edx, r15d
        xor     edx, 1
        call    attacked
        test    eax, eax
        jnz     %%no
        mov     rdi, r12
        mov     esi, %6
        mov     edx, r15d
        xor     edx, 1
        call    attacked
        test    eax, eax
        jnz     %%no
        mov     ecx, %7
        mov     edx, %8
        ADDMV   ecx, edx, %9
%%no:
%endmacro

gen:
        push    rbx
        push    rbp
        push    r12
        push    r13
        push    r14
        push    r15
        mov     r12, rdi
        mov     r13, rsi
        xor     r14d, r14d
        mov     r15d, [r12 + SIDE]

        ; --- pions
        imul    eax, r15d, 48
        mov     rbx, [r12 + rax]
.pawn:
        test    rbx, rbx
        jz      .pawns_done
        tzcnt   rcx, rbx
        blsr    rbx, rbx
        lea     edx, [rcx + 8]
        test    r15d, r15d
        jz      .p1
        lea     edx, [rcx - 8]
.p1:
        cmp     byte [r12 + BRD + rdx], 12
        jne     .pcaps
        mov     eax, edx
        shr     eax, 3
        mov     r8d, 7
        test    r15d, r15d
        jz      .p2
        xor     r8d, r8d
.p2:
        cmp     eax, r8d
        jne     .pnopromo
        ADDPROMOS ecx, edx, 8
        jmp     .pcaps
.pnopromo:
        ADDMV   ecx, edx, 0
        mov     eax, ecx
        shr     eax, 3
        mov     r8d, 1
        test    r15d, r15d
        jz      .p3
        mov     r8d, 6
.p3:
        cmp     eax, r8d
        jne     .pcaps
        lea     r9d, [rdx + 8]
        test    r15d, r15d
        jz      .p4
        lea     r9d, [rdx - 8]
.p4:
        cmp     byte [r12 + BRD + r9], 12
        jne     .pcaps
        ADDMV   ecx, r9d, 1
.pcaps:
        mov     eax, r15d
        shl     eax, 6
        add     eax, ecx
        lea     r10, [sy_pawn]
        mov     rbp, [r10 + rax*8]
        mov     r9d, [r12 + EP]
        test    r9d, r9d
        js      .pnoep
        bt      rbp, r9
        jnc     .pnoep
        ADDMV   ecx, r9d, 5
.pnoep:
        mov     eax, r15d
        xor     eax, 1
        and     rbp, [r12 + OCC + rax*8]
.pc_loop:
        test    rbp, rbp
        jz      .pawn
        tzcnt   rdx, rbp
        blsr    rbp, rbp
        mov     eax, edx
        shr     eax, 3
        mov     r8d, 7
        test    r15d, r15d
        jz      .p5
        xor     r8d, r8d
.p5:
        cmp     eax, r8d
        jne     .pcap_n
        ADDPROMOS ecx, edx, 12
        jmp     .pc_loop
.pcap_n:
        ADDMV   ecx, edx, 4
        jmp     .pc_loop
.pawns_done:

        PIECES  1, 1
        PIECES  2, 2
        PIECES  3, 3
        PIECES  4, 4
        PIECES  5, 5

        test    r15d, r15d
        jnz     .black_castle
        DOCASTLE  1, 5, 6, -1, 4, 5, 4, 6, 2
        DOCASTLE  2, 1, 2, 3, 4, 3, 4, 2, 3
        jmp     .gen_done
.black_castle:
        DOCASTLE  4, 61, 62, -1, 60, 61, 60, 62, 2
        DOCASTLE  8, 57, 58, 59, 60, 59, 60, 58, 3
.gen_done:
        mov     eax, r14d
        pop     r15
        pop     r14
        pop     r13
        pop     r12
        pop     rbp
        pop     rbx
        ret

; ---------------------------------------------------------------------
;  domove : rdi = position (copie à modifier), esi = coup
;  retour eax = 1 si légal
; ---------------------------------------------------------------------
%macro TOGGLE 2                          ; %1 = pièce (r64), %2 = case (r64)
        xor     eax, eax
        bts     rax, %2
        xor     [rdi + %1*8], rax
        lea     r8, [pcolor]
        movzx   r8d, byte [r8 + %1]
        xor     [rdi + OCC + r8*8], rax
        xor     [rdi + OCC + 16], rax
%endmacro

domove:
        push    rbx
        push    r12
        mov     ecx, esi
        and     ecx, 63                  ; départ
        mov     edx, esi
        shr     edx, 6
        and     edx, 63                  ; arrivée
        mov     r9d, esi
        shr     r9d, 12                  ; drapeau
        mov     r10d, [rdi + SIDE]       ; camp au trait
        movzx   r11d, byte [rdi + BRD + rcx]
        mov     dword [rdi + EP], -1

        cmp     r9d, 5
        jne     .notep
        lea     esi, [rdx - 8]
        test    r10d, r10d
        jz      .epw
        lea     esi, [rdx + 8]
.epw:
        movzx   ebx, byte [rdi + BRD + rsi]
        TOGGLE  rbx, rsi
        mov     byte [rdi + BRD + rsi], 12
        jmp     .moved
.notep:
        test    r9d, 4
        jz      .moved
        movzx   ebx, byte [rdi + BRD + rdx]
        TOGGLE  rbx, rdx
.moved:
        TOGGLE  r11, rcx
        mov     byte [rdi + BRD + rcx], 12
        mov     ebx, r11d
        cmp     r9d, 8
        jb      .np
        mov     ebx, r9d
        and     ebx, 3
        inc     ebx
        imul    eax, r10d, 6
        add     ebx, eax
.np:
        TOGGLE  rbx, rdx
        mov     byte [rdi + BRD + rdx], bl

        cmp     r9d, 2
        jne     .nk
        imul    ebx, r10d, 6
        add     ebx, 3
        lea     rsi, [rcx + 3]
        TOGGLE  rbx, rsi
        mov     byte [rdi + BRD + rsi], 12
        lea     rsi, [rcx + 1]
        TOGGLE  rbx, rsi
        mov     byte [rdi + BRD + rsi], bl
        jmp     .ck
.nk:
        cmp     r9d, 3
        jne     .nq
        imul    ebx, r10d, 6
        add     ebx, 3
        lea     rsi, [rcx - 4]
        TOGGLE  rbx, rsi
        mov     byte [rdi + BRD + rsi], 12
        lea     rsi, [rcx - 1]
        TOGGLE  rbx, rsi
        mov     byte [rdi + BRD + rsi], bl
        jmp     .ck
.nq:
        cmp     r9d, 1
        jne     .ck
        lea     esi, [rcx + rdx]
        shr     esi, 1                   ; case de prise en passant
        mov     eax, r10d
        shl     eax, 6
        add     eax, esi
        lea     r8, [sy_pawn]
        mov     rax, [r8 + rax*8]
        mov     r8d, r10d
        xor     r8d, 1
        imul    r8d, r8d, 48
        and     rax, [rdi + r8]
        jz      .ck
        mov     [rdi + EP], esi
.ck:
        lea     r8, [cmask]
        movzx   eax, byte [r8 + rcx]
        and     al, [r8 + rdx]
        and     [rdi + CASTLE], eax
        xor     dword [rdi + SIDE], 1
        imul    eax, r10d, 48
        mov     rax, [rdi + rax + 40]
        tzcnt   rsi, rax
        mov     edx, r10d
        xor     edx, 1
        call    attacked
        xor     eax, 1
        pop     r12
        pop     rbx
        ret

; ---------------------------------------------------------------------
;  perft_rec : rdi = position, esi = profondeur (>= 1) ; retour rax
; ---------------------------------------------------------------------
perft_rec:
        push    rbx
        push    rbp
        push    r12
        push    r13
        push    r14
        push    r15
        sub     rsp, 1240                ; 256 coups (1024) + position fille (208) + alignement
        mov     r12, rdi
        mov     r13d, esi
        xor     r14d, r14d
        mov     rdi, r12
        mov     rsi, rsp
        call    gen
        mov     r15d, eax
        xor     ebx, ebx
.lp:
        cmp     ebx, r15d
        jge     .done
        ; copie de la position (200 octets) dans la position fille
        vmovdqu ymm0, [r12]
        vmovdqu [rsp + 1024], ymm0
        vmovdqu ymm0, [r12 + 32]
        vmovdqu [rsp + 1056], ymm0
        vmovdqu ymm0, [r12 + 64]
        vmovdqu [rsp + 1088], ymm0
        vmovdqu ymm0, [r12 + 96]
        vmovdqu [rsp + 1120], ymm0
        vmovdqu ymm0, [r12 + 128]
        vmovdqu [rsp + 1152], ymm0
        vmovdqu ymm0, [r12 + 160]
        vmovdqu [rsp + 1184], ymm0
        mov     rax, [r12 + 192]
        mov     [rsp + 1216], rax
        lea     rdi, [rsp + 1024]
        mov     esi, [rsp + rbx*4]
        call    domove
        test    eax, eax
        jz      .next
        cmp     r13d, 1
        jne     .rec
        inc     r14
        jmp     .next
.rec:
        lea     rdi, [rsp + 1024]
        lea     esi, [r13 - 1]
        call    perft_rec
        add     r14, rax
.next:
        inc     ebx
        jmp     .lp
.done:
        mov     rax, r14
        add     rsp, 1240
        pop     r15
        pop     r14
        pop     r13
        pop     r12
        pop     rbp
        pop     rbx
        ret

; ---------------------------------------------------------------------
;  Point d'entrée appelé depuis Fortran : asm_perft(position, profondeur)
; ---------------------------------------------------------------------
global asm_perft
asm_perft:
%ifdef WIN
        push    rdi
        push    rsi
        sub     rsp, 8
        mov     rdi, rcx
        mov     esi, edx
%else
        push    rbx                      ; alignement de la pile
%endif
        test    esi, esi
        jnz     .go
        mov     eax, 1
        jmp     .out
.go:
        call    perft_rec
.out:
        vzeroupper
%ifdef WIN
        add     rsp, 8
        pop     rsi
        pop     rdi
%else
        pop     rbx
%endif
        ret

%ifndef WIN
section .note.GNU-stack noalloc noexec nowrite progbits
%endif
