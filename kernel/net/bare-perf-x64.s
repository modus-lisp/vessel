# net/bare-perf-x64.s -- the native half of net/bare-perf-x64.lisp: bare-perf's sampler on bare
# x86-64 (the T420 desk).  bare-perf-x64-gen.sh assembles it and prints the hex the .lisp embeds;
# change this, not the hex.
#
# THE TICK.  Every bare x64 image already takes the PIT's IRQ0 at 1000 Hz as vector 0x20 (boot-x64
# programs it; the idle STI+HLT wakes on it, and the thread layer's ISR chains in front of it).
# ISR below chains in the same way: it records a sample every INTERVAL ticks and always ends in a
# jump to the handler it replaced, which does the EOI and the IRETQ.  Once installed it stays: the
# stop flag makes it a few instructions and the jump.
#
# THE RECORD is bare-perf's (net/bare-perf-fiq.s), so the same Lisp reads both:
#   [header = core | depth<<8 | (alloc pointer)<<15] [pc] [word at the interrupted rsp] [ret0..]
# The aarch64 header carries x24 (the allocation pointer, halved) << 16; here R12 is the pointer
# itself, so << 15 makes %PERF-EACH's 2*(header>>16) the same address (R12 is 16-aligned).  The
# third word is the interrupted RSP's top: a return address when the sample lands in a leaf
# before its PUSH RBP (aarch64's x30 slot); nothing reads it but PERF-REPORT.  The returns come
# from the RBP chain (every compiled function opens push rbp / mov rbp, rsp), bounded: 8-aligned,
# at or above the interrupted RSP, within 32 MB of it, strictly upward -- so a frame pointer that
# lies ends the record and never faults (all of it is identity-mapped RAM).
#
# The control block is bare-perf's (CTL, 64 bytes, raw u64s):
#   +0 ring base  +8 ring end  +16 write pointer  +24 interval (ticks)  +32 depth
#   +40 samples   +48 dropped  +56 stop flag
# and this file's own words after the four cores' blocks: CTL+0x100 the countdown.
	.intel_syntax noprefix
	.text
# 0x000 ISR (vector 0x20)
isr:
	push rax
	push rbx
	push rcx
	push rdx
	push rsi
	push rdi
	push r8
	mov rbx, [rip+ctl_lit]
	cmp qword ptr [rbx+56], 0
	jne out
	dec qword ptr [rbx+0x100]
	jg out
	mov rax, [rbx+24]
	mov [rbx+0x100], rax
	mov rdx, [rbx+16]		# write pointer
	mov rcx, [rbx+32]		# depth
	lea rsi, [rdx+rcx*8+24]		# end of this record
	cmp rsi, [rbx+8]
	ja full
	mov rax, r12
	shl rax, 15
	mov rsi, rcx
	shl rsi, 8
	or rax, rsi
	mov [rdx], rax			# header (core 0)
	mov rax, [rsp+56]		# the interrupted RIP: 7 pushes above the frame the CPU pushed
	mov [rdx+8], rax
	mov rsi, [rsp+80]		# the interrupted RSP
	mov rax, [rsi]
	mov [rdx+16], rax
	lea rdi, [rdx+24]
	mov r8, rbp
walk:
	test rcx, rcx
	jz padded
	test r8, 7
	jnz pad
	cmp r8, rsi
	jb pad
	mov rax, r8
	sub rax, rsi
	cmp rax, 0x2000000
	ja pad
	mov rax, [r8+8]			# return address: code is below 4 GB, so anything else is
	mov rdx, rax			# a word past the stack's last frame, and ends the chain
	shr rdx, 32
	jnz pad
	mov [rdi], rax
	add rdi, 8
	dec rcx
	mov rax, [r8]			# the caller's frame
	cmp rax, r8
	jbe pad				# must climb
	mov r8, rax
	jmp walk
pad:
	test rcx, rcx
	jz padded
	mov qword ptr [rdi], 0
	add rdi, 8
	dec rcx
	jmp pad
padded:
	mov [rbx+16], rdi
	inc qword ptr [rbx+40]
	jmp out
full:
	inc qword ptr [rbx+48]
out:
	pop r8
	pop rdi
	pop rsi
	pop rdx
	pop rcx
	pop rbx
	pop rax
	jmp [rip+old_lit]

	.balign 8
ctl_lit:	.quad 0			# CTL, patched
old_lit:	.quad 0			# the handler ISR replaced, written by INSTALL

# 0x200 INSTALL (%JIT-CALL): vector 0x20 to ISR, the old handler into OLD_LIT.  Once; a second
# call finds ISR there already and does nothing.  Interrupts off while the gate is half-written.
	.org 0x200
install:
	pushfq
	cli
	sidt [rip+idtr]
	mov rcx, [rip+idtr+2]
	add rcx, 0x200
	movzx eax, word ptr [rcx]
	movzx edx, word ptr [rcx+6]
	shl rdx, 16
	or rax, rdx
	mov edx, dword ptr [rcx+8]
	shl rdx, 32
	or rax, rdx
	lea rdx, [rip+isr]
	cmp rax, rdx
	je 1f
	mov [rip+old_lit], rax
	mov rax, rdx
	mov [rcx], ax
	shr rax, 16
	mov [rcx+6], ax
	shr rax, 16
	mov [rcx+8], eax
1:	popfq
	xor eax, eax
	ret

	.balign 16
idtr:	.quad 0, 0
