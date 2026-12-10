# x64-threads/stubs.s -- the native half of kernel/net/bare-threads-x64.lisp.
# One 8 KB exec page S: code from S, the data block at S+0x800 (RIP-relative).
# Assemble: as --64 -o stubs.o stubs.s && objdump -d stubs.o  (gen-bytes.sh turns
# the .text into the Lisp byte lists).
	.intel_syntax noprefix
	.text
	# the data block, label S at S+0x800:
	.equ D_FROM, 0              # record leaving
	.equ D_TO,   8              # record entering
	.equ D_TOPC, 16             # its per-CPU block (GS base)
	.equ D_TAB,  24             # the thread table
	.equ D_MPC,  32             # main's per-CPU block
	.equ D_OLD,  40             # the PIT ISR this one chains to
	.equ D_IDTR, 48             # SIDT scratch (10 bytes)
	.equ R0,     0x10000040     # region 0's GC block
	.equ PRE,    0x10000D40     # the preempt word (translate-x64 +X64-PREEMPT-ADDR+)

# S+0x000 SWITCH: leave record [D_FROM] (SAFE, SP published, frontier in region 0's
# block) for [D_TO]; returns when something switches back.  RAX = 0 (fixnum 0).
	.org 0x000
switch:
	cli
	push rbx; push rcx; push rdx; push rsi; push rdi; push rbp
	push r8; push r9; push r10; push r11; push r13
	sub rsp, 256
	movdqu [rsp+0x00], xmm0;  movdqu [rsp+0x10], xmm1
	movdqu [rsp+0x20], xmm2;  movdqu [rsp+0x30], xmm3
	movdqu [rsp+0x40], xmm4;  movdqu [rsp+0x50], xmm5
	movdqu [rsp+0x60], xmm6;  movdqu [rsp+0x70], xmm7
	movdqu [rsp+0x80], xmm8;  movdqu [rsp+0x90], xmm9
	movdqu [rsp+0xA0], xmm10; movdqu [rsp+0xB0], xmm11
	movdqu [rsp+0xC0], xmm12; movdqu [rsp+0xD0], xmm13
	movdqu [rsp+0xE0], xmm14; movdqu [rsp+0xF0], xmm15
	mov rax, [rip+S+D_FROM]
	mov [rax+0x70], rsp            # published SP
	mov ecx, R0
	mov [rcx+0x30], r12            # region 0's frontier
	test r14, r14                  # (a clamped limit is already in saved-limit)
	jz 1f
	mov [rcx+0x38], r14
1:	mov qword ptr [rax+0x68], 2    # SAFE
	mov rbx, [rip+S+D_TO]
	mov rax, [rbx+0x38]            # FS base = its window delta
	mov rdx, rax
	shr rdx, 32
	mov ecx, 0xC0000100
	wrmsr
	mov rax, [rip+S+D_TOPC]        # GS base = its per-CPU block
	mov rdx, rax
	shr rdx, 32
	mov ecx, 0xC0000101
	wrmsr
	mov qword ptr [rbx+0x68], 3    # RUNNING
	mov qword ptr [PRE], 0
	mov rsp, [rbx+0x70]
	mov ecx, R0
	mov r12, [rcx+0x30]
	mov r14, [rcx+0x38]
	movdqu xmm0,  [rsp+0x00]; movdqu xmm1,  [rsp+0x10]
	movdqu xmm2,  [rsp+0x20]; movdqu xmm3,  [rsp+0x30]
	movdqu xmm4,  [rsp+0x40]; movdqu xmm5,  [rsp+0x50]
	movdqu xmm6,  [rsp+0x60]; movdqu xmm7,  [rsp+0x70]
	movdqu xmm8,  [rsp+0x80]; movdqu xmm9,  [rsp+0x90]
	movdqu xmm10, [rsp+0xA0]; movdqu xmm11, [rsp+0xB0]
	movdqu xmm12, [rsp+0xC0]; movdqu xmm13, [rsp+0xD0]
	movdqu xmm14, [rsp+0xE0]; movdqu xmm15, [rsp+0xF0]
	add rsp, 256
	pop r13; pop r11; pop r10; pop r9; pop r8
	pop rbp; pop rdi; pop rsi; pop rdx; pop rcx; pop rbx
	xor eax, eax
	sti
	ret

# S+0x200 PREEMPT: called by the collector entry when the slice is over.  On a slot
# (CPU id >= 4): runnable, no deadline, switch to main.  On main: return.
	.org 0x200
preempt:
	mov rax, gs:[16]               # 2 * record index
	cmp rax, 8
	jb 2f
	mov rcx, [rip+S+D_TAB]
	shl rax, 6
	lea rax, [rcx+rax+0x100]
	mov dword ptr [rax+0x60], 1
	mov qword ptr gs:[0x3F00], 0
	mov [rip+S+D_FROM], rax
	lea rax, [rcx+0x100]
	mov [rip+S+D_TO], rax
	mov rax, [rip+S+D_MPC]
	mov [rip+S+D_TOPC], rax
	jmp switch
2:	ret

# S+0x300 ISR: the timer's.  Past the running thread's deadline (GS:[0x3F00], TSC;
# 0 = none): the preempt word.  Then the PIT ISR it replaced.
	.org 0x300
isr:
	push rax; push rcx; push rdx
	mov rcx, gs:[0x3F00]
	test rcx, rcx
	jz 3f
	rdtsc
	shl rdx, 32
	or rax, rdx
	cmp rax, rcx
	jb 3f
	mov qword ptr [PRE], 1
3:	pop rdx; pop rcx; pop rax
	jmp [rip+S+D_OLD]

# S+0x400 INIT: GS base = main's per-CPU block, FS base = 0, and IDT vector 0x20 to
# the ISR above (the old handler saved).  Once.
	.org 0x400
init:
	cli
	mov rax, [rip+S+D_MPC]
	mov rdx, rax
	shr rdx, 32
	mov ecx, 0xC0000101
	wrmsr
	xor eax, eax
	xor edx, edx
	mov ecx, 0xC0000100
	wrmsr
	sidt [rip+S+D_IDTR]
	mov rcx, [rip+S+D_IDTR+2]
	add rcx, 0x200
	movzx eax, word ptr [rcx]
	movzx edx, word ptr [rcx+6]
	shl rdx, 16
	or rax, rdx
	mov edx, dword ptr [rcx+8]
	shl rdx, 32
	or rax, rdx
	mov [rip+S+D_OLD], rax
	lea rax, [rip+isr]
	mov [rcx], ax
	shr rax, 16
	mov [rcx+6], ax
	shr rax, 16
	mov [rcx+8], eax
	sti
	xor eax, eax
	ret

# S+0x500 DEAD: where a slot's first frame returns to, never reached (%BT-SLOT-MAIN
# loops in its switch).
	.org 0x500
dead:
	cli
4:	hlt
	jmp 4b

	.org 0x800
S:	.zero 64
