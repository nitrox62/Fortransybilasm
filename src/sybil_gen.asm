; =====================================================================
;  SYBIL — génération des coups du moteur, en assembleur x86-64 (NASM)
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
%define BRD     120          ; entiers 32 bits dans position_t
%define SIDE    376
%define CASTLE  380
%define EP      384

extern sy_rmask, sy_roff, sy_rtab, sy_bmask, sy_boff, sy_btab
extern sy_knight, sy_king, sy_pawn

section .rodata
align 64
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
        cmp     dword [rsp], 0
        je      %%alltargets
        and     rbp, r9
%%alltargets:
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
        cmp     dword [r12 + BRD + %2*4], 12
        jne     %%no
        cmp     dword [r12 + BRD + %3*4], 12
        jne     %%no
%if %4 >= 0
        cmp     dword [r12 + BRD + %4*4], 12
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
        sub     rsp, 8
        mov     [rsp], edx               ; 1 = coups tactiques seulement (quiescence)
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
        cmp     dword [r12 + BRD + rdx*4], 12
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
        cmp     dword [rsp], 0
        jne     .ptacprom
        ADDPROMOS ecx, edx, 8
        jmp     .pcaps
.ptacprom:
        ADDMV   ecx, edx, 11
        jmp     .pcaps
.pnopromo:
        cmp     dword [rsp], 0
        jne     .pcaps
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
        cmp     dword [r12 + BRD + r9*4], 12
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
        cmp     dword [rsp], 0
        jne     .pctacprom
        ADDPROMOS ecx, edx, 12
        jmp     .pc_loop
.pctacprom:
        ADDMV   ecx, edx, 15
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

        cmp     dword [rsp], 0
        jne     .gen_done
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
        add     rsp, 8
        pop     r15
        pop     r14
        pop     r13
        pop     r12
        pop     rbp
        pop     rbx
        ret


; ---------------------------------------------------------------------
;  Point d'entrée : n = asm_gen(position, liste, tactique)
; ---------------------------------------------------------------------
global asm_gen
asm_gen:
%ifdef WIN
        push    rdi
        push    rsi
        push    r9                       ; adresse du résultat n
        mov     rdi, rcx
        mov     rsi, rdx
        mov     edx, r8d
        call    gen
        pop     r9
        mov     [r9], eax
        pop     rsi
        pop     rdi
        ret
%else
        push    rcx                      ; adresse du résultat n
        call    gen
        pop     rcx
        mov     [rcx], eax
        ret
%endif

; asm_cpu_ok : 1 si BMI1 et BMI2 sont disponibles (CPUID 7, EBX bits 3 et 8)
global asm_cpu_ok
asm_cpu_ok:
        push    rbx
        mov     eax, 7
        xor     ecx, ecx
        cpuid
        mov     eax, ebx
        and     eax, 0x108
        cmp     eax, 0x108
        sete    al
        movzx   eax, al
        pop     rbx
        ret

%ifndef WIN
section .note.GNU-stack noalloc noexec nowrite progbits
%endif
