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
	.equ D_O13,  64             # the fault ISR's #GP entry (boot-x64, IDT+0x820)
	.equ D_O14,  72             # its #PF entry
	.equ D_O6,   80             # its #UD entry (+4: no error code)
	.equ D_HB,   88             # x64-bare-hstack-base, read from its bytes 93..96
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
	call fault_init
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

# S+0x600 FAULT: #GP/#PF/#UD once threads are up.  The boot ISR's recovery, but
# reading and popping THIS thread's handler state (FS-relative: the fault keeps the
# interrupted thread's FS base; main's is 0, so on main it is the same words) and
# storing the faulting RIP at #x10000CD8: the boot ISR kept it at #x10000C30, main's
# self slot (until modus put it at CD8 too, 2026-12-27).  It records the pending fault the boot
# ISR leaves out, so the handler gets a MEMORY-FAULT-ERROR / ILLEGAL-INSTRUCTION-ERROR
# and not whatever *CURRENT-CONDITION* last held.  With no handler armed: the boot ISR
# (its rescue, or its halt).
	.org 0x600
fault_gp:
	push rax
	mov rax, fs:[0x10000180]
	test rax, rax
	pop rax
	jnz recover_ec
	jmp [rip+S+D_O13]
fault_pf:
	push rax
	mov rax, fs:[0x10000180]
	test rax, rax
	pop rax
	jnz recover_ec
	jmp [rip+S+D_O14]
fault_ud:
	push rax
	mov rax, fs:[0x10000180]
	test rax, rax
	pop rax
	jnz recover_ud
	jmp [rip+S+D_O6]
recover_ec:                            # %TAKE-PENDING-FAULT's word (absolute: one
	add rsp, 8                         # core, no switch before the handler reads it)
	mov dword ptr [0x10000CB0], 11     # SIGSEGV: MEMORY-FAULT-ERROR
	jmp recover
recover_ud:
	mov dword ptr [0x10000CB0], 4      # SIGILL: ILLEGAL-INSTRUCTION-ERROR
recover:                               # where it was, for the desk's log (modus :X64-BARE-FAULT-RIP)
	mov r11, [rsp]
	mov [0x10000CD8], r11
	mov rax, fs:[0x10000180]
	mov rbp, fs:[0x10000188]
	mov rdx, fs:[0x10000190]
	mov rbx, fs:[0x10000198]
	mov qword ptr [0x10000D20], 0
	mov r10, fs:[0x10000400]
	test r10, r10
	jz 6f
	dec r10
	mov fs:[0x10000400], r10
	shl r10, 5
	add r10, [rip+S+D_HB]
	mov r11, fs:[r10]
	mov fs:[0x10000180], r11
	mov r11, fs:[r10+8]
	mov fs:[0x10000188], r11
	mov r11, fs:[r10+16]
	mov fs:[0x10000190], r11
	mov r11, fs:[r10+24]
	mov fs:[0x10000198], r11
	jmp 7f
6:	xor r11, r11
	mov fs:[0x10000180], r11
	mov fs:[0x10000188], r11
	mov fs:[0x10000190], r11
	mov fs:[0x10000198], r11
7:	mov rsp, rax
	mov eax, 0xDEAD1009
	sti
	jmp rdx

fault_init:
	# the fault vectors: only when vector 13 is the boot ISR we know (its
	# `add r11, imm32` at +90, the frame base the imm32), else left alone.
	mov rcx, [rip+S+D_IDTR+2]
	add rcx, 13*16
	call vecget
	mov edx, dword ptr [rax+90]
	and edx, 0xFFFFFF
	cmp edx, 0xC38149
	jne 5f
	mov edx, dword ptr [rax+93]
	mov [rip+S+D_HB], rdx
	mov [rip+S+D_O13], rax
	lea rax, [rip+fault_gp]
	call vecset
	mov rcx, [rip+S+D_IDTR+2]
	add rcx, 14*16
	call vecget
	mov [rip+S+D_O14], rax
	lea rax, [rip+fault_pf]
	call vecset
	mov rcx, [rip+S+D_IDTR+2]
	add rcx, 6*16
	call vecget
	mov [rip+S+D_O6], rax
	lea rax, [rip+fault_ud]
	call vecset
5:	ret
vecget:                                # RAX = the handler of the gate at RCX
	movzx eax, word ptr [rcx]
	movzx edx, word ptr [rcx+6]
	shl rdx, 16
	or rax, rdx
	mov edx, dword ptr [rcx+8]
	shl rdx, 32
	or rax, rdx
	ret
vecset:                                # the gate at RCX's handler = RAX (IST kept)
	mov [rcx], ax
	shr rax, 16
	mov [rcx+6], ax
	shr rax, 16
	mov [rcx+8], eax
	ret

	.org 0x800
S:	.zero 96
