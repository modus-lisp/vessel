/* Entry: save every general register but RAX and all of XMM0-15, align the stack, call
   yuv_row, restore, answer fixnum 0 in RAX. */
    .text
    .globl _start
_start:
    push %rbx; push %rcx; push %rdx; push %rsi; push %rdi; push %rbp
    push %r8; push %r9; push %r10; push %r11; push %r12; push %r13; push %r14; push %r15
    mov %rsp, %rbp
    and $-16, %rsp
    sub $256, %rsp
    movdqu %xmm0, 0(%rsp);   movdqu %xmm1, 16(%rsp);  movdqu %xmm2, 32(%rsp);  movdqu %xmm3, 48(%rsp)
    movdqu %xmm4, 64(%rsp);  movdqu %xmm5, 80(%rsp);  movdqu %xmm6, 96(%rsp);  movdqu %xmm7, 112(%rsp)
    movdqu %xmm8, 128(%rsp); movdqu %xmm9, 144(%rsp); movdqu %xmm10, 160(%rsp); movdqu %xmm11, 176(%rsp)
    movdqu %xmm12, 192(%rsp); movdqu %xmm13, 208(%rsp); movdqu %xmm14, 224(%rsp); movdqu %xmm15, 240(%rsp)
    call yuv_row
    movdqu 0(%rsp), %xmm0;   movdqu 16(%rsp), %xmm1;  movdqu 32(%rsp), %xmm2;  movdqu 48(%rsp), %xmm3
    movdqu 64(%rsp), %xmm4;  movdqu 80(%rsp), %xmm5;  movdqu 96(%rsp), %xmm6;  movdqu 112(%rsp), %xmm7
    movdqu 128(%rsp), %xmm8; movdqu 144(%rsp), %xmm9; movdqu 160(%rsp), %xmm10; movdqu 176(%rsp), %xmm11
    movdqu 192(%rsp), %xmm12; movdqu 208(%rsp), %xmm13; movdqu 224(%rsp), %xmm14; movdqu 240(%rsp), %xmm15
    mov %rbp, %rsp
    pop %r15; pop %r14; pop %r13; pop %r12; pop %r11; pop %r10; pop %r9; pop %r8
    pop %rbp; pop %rdi; pop %rsi; pop %rdx; pop %rcx; pop %rbx
    xor %eax, %eax
    ret
