/* SYBIL Fortran — attaques des tours et des fous par l'instruction PEXT (BMI2)
   attaque = table[offset[sq] + pext(occ, masque[sq])]
   Convention d'appel : System V (Linux) ou Microsoft x64 (Windows). */
        .intel_syntax noprefix
        .text
#ifdef _WIN32
#define ARG_SQ  ecx
#define ARG_OCC rdx
#else
#define ARG_SQ  edi
#define ARG_OCC rsi
#endif
        .globl  sybil_rook_pext
        .p2align 4
sybil_rook_pext:
        movsxd  r8, ARG_SQ
        lea     rax, [rip + sy_rmask]
        pext    r9, ARG_OCC, [rax + r8*8]
        lea     rax, [rip + sy_roff]
        movsxd  r10, dword ptr [rax + r8*4]
        add     r9, r10
        lea     rax, [rip + sy_rtab]
        mov     rax, [rax + r9*8]
        ret

        .globl  sybil_bishop_pext
        .p2align 4
sybil_bishop_pext:
        movsxd  r8, ARG_SQ
        lea     rax, [rip + sy_bmask]
        pext    r9, ARG_OCC, [rax + r8*8]
        lea     rax, [rip + sy_boff]
        movsxd  r10, dword ptr [rax + r8*4]
        add     r9, r10
        lea     rax, [rip + sy_btab]
        mov     rax, [rax + r9*8]
        ret
#ifndef _WIN32
        .section .note.GNU-stack,"",@progbits
#endif
