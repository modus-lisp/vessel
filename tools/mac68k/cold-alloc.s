| COLD-ALLOC and eviction, for modus mvm/translate-68k.lisp's COLD-ENTER (the
| design is there, at *68K-COLD-ALLOC-WORDS*, which holds these words).
| Regenerate: m68k-linux-gnu-as -m68000 cold-alloc.s, then the .text's words,
| each placeholder long 0x7AB1000N written as :N.
	.set TABLE,     0x7AB10001
	.set DESC,      0x7AB10002
	.set COLDENTER, 0x7AB10003
	.set FLOOR,     0x7AB10004
	.set JITTOP,    0x7AB10005
	.set APPLO,     0x7AB10006
	.set APPHI,     0x7AB10007
	.set STACKBASE, 0x7AB10008
	.set AHI,       0x7AB10009
	.set ALO,       0x7AB1000A
	.set HLO,       0x7AB1000B
	.set HHI,       0x7AB1000C
	.set HDEPTH,    0x7AB1000D
	.set HFR,       0x7AB1000E
	.set HMAX,      0x7AB1000F
	.set STKEND,    0x7AB10010      | the first stub that is not sticky
| the table
	.set CUR,       0               | the sweep's cursor (0: the top)
	.set CANDN,     4               | candidates gathered (-2 not yet, -1 too many)
	.set ZONE,      12              | the sticky zone's size (the build's)
	.set SCUR,      16              | its cursor (0: its top)
	.set NEVICT,    20              | counters: bodies evicted,
	.set NLOAD,     24              |   bodies read,
	.set NBYTES,    28              |   bytes read
	.set CAND,      32
	.set NCAND,     512
	.text
| in D2 = bytes, A1 = the stub + 6; out D4 = the buffer, A4 = the bottom of
| the free gap under it; carry set: no room
cold_alloc:
	movem.l %d0-%d3/%d5-%d7/%a0-%a3/%a5,-(%sp)
	movea.l #TABLE,%a3
	bsr.w   area
	move.l  %d6,%d3
	sub.l   ZONE(%a3),%d3           | the sticky zone's bottom
	cmpa.l  #STKEND,%a1             | the sticky bodies' stubs come first
	bcc.s   nonst
	move.l  SCUR(%a3),%d4
	bne.s   st1
	move.l  %d6,%d4
st1:	sub.l   %d2,%d4
	andi.l  #-16,%d4
	cmp.l   %d3,%d4
	bcs.w   full
	move.l  %d4,SCUR(%a3)
	movea.l %d3,%a4
	tst.l   (FLOOR).l
	bne.w   ok
	move.l  %d3,(FLOOR).l           | the JIT's limit
	bra.w   ok
| the rest sweep down from the zone's bottom to the JIT's top, and round
nonst:	move.l  %d3,%d6
	movea.l %d6,%a5                 | (GATHER's top: CLEAR reuses D6)
	moveq   #-2,%d0
	move.l  %d0,CANDN(%a3)
	moveq   #0,%d5                  | swept so far
	move.l  CUR(%a3),%d4
	bne.s   try
	move.l  %d6,%d4
try:	move.l  %d4,%d1                 | hi
	sub.l   %d2,%d4
	andi.l  #-16,%d4                | lo
	cmp.l   %d7,%d4
	bcc.s   inr
	add.l   %d1,%d5                 | under the bottom: round to the top
	sub.l   %d7,%d5
	move.l  %d6,%d4
	bra.s   chk
inr:	bsr.w   clear
	bcc.s   got
	add.l   %d1,%d5                 | a pinned body: on below it
	sub.l   %d0,%d5
	move.l  %d0,%d4
chk:	move.l  %d6,%d0
	sub.l   %d7,%d0
	add.l   %d0,%d0
	cmp.l   %d0,%d5
	bcc.s   full                    | twice round: everything is pinned
	bra.s   try
got:	move.l  %d4,CUR(%a3)
	move.l  (FLOOR).l,%d0
	beq.s   g1
	cmp.l   %d0,%d4
	bcc.s   ok
g1:	move.l  %d4,(FLOOR).l           | the lowest ever: the JIT's limit
ok:	addq.l  #1,NLOAD(%a3)
	add.l   %d2,NBYTES(%a3)
	movem.l (%sp)+,%d0-%d3/%d5-%d7/%a0-%a3/%a5
	andi.b  #0xFE,%ccr
	rts
full:	movem.l (%sp)+,%d0-%d3/%d5-%d7/%a0-%a3/%a5
	ori.b   #1,%ccr
	rts

| D6 = the area's top, D7 = its bottom (the JIT's top)
area:	move.l  (APPHI).l,%d6
	bne.s   a1
	move.l  #AHI,%d6
a1:	move.l  (JITTOP).l,%d7
	bne.s   a2
	move.l  (APPLO).l,%d7
	bne.s   a2
	move.l  #ALO,%d7
a2:	rts

| evict every loaded body in [D4, D1) -- or, at the first that is pinned,
| carry set and D0 its start.  A4 = the highest end of a body under D4.
clear:	movem.l %d1-%d3/%d6/%a0-%a2,-(%sp)
	movea.l %d7,%a4
	movea.l #DESC,%a0
	move.l  8(%a0),%d3
	movea.l 16(%a0),%a0
	bra.s   c_test
c_loop:	cmpi.w  #0x4EF9,(%a0)
	bne.s   c_next
	cmpa.l  #STKEND,%a0
	bcs.s   c_next                  | sticky
	move.l  2(%a0),%d0              | the body
	move.l  %d0,%d6
	add.l   10(%a0),%d6             | its end
	cmp.l   %d4,%d6
	bhi.s   c_ov
	cmpa.l  %d6,%a4                 | under the range
	bcc.s   c_next
	movea.l %d6,%a4
	bra.s   c_next
c_ov:	cmp.l   %d1,%d0
	bcc.s   c_next                  | above it
	bsr.s   pinned
	bcs.s   c_pin
	move.w  #0x4EB9,(%a0)           | evicted: JSR COLD-ENTER again
	move.l  #COLDENTER,2(%a0)
	addq.l  #1,NEVICT(%a3)
c_next:	lea     16(%a0),%a0
c_test:	subq.l  #1,%d3
	bcc.s   c_loop
	movem.l (%sp)+,%d1-%d3/%d6/%a0-%a2
	andi.b  #0xFE,%ccr
	rts
c_pin:	movem.l (%sp)+,%d1-%d3/%d6/%a0-%a2
	ori.b   #1,%ccr
	rts

| is a candidate in [D0, D6)?  carry set: yes (or too many to tell)
pinned:	movem.l %d1/%a1,-(%sp)
	move.l  CANDN(%a3),%d1
	cmpi.l  #-2,%d1
	bne.s   p1
	bsr.s   gather
	move.l  CANDN(%a3),%d1
p1:	bmi.s   p_yes
	lea     CAND(%a3),%a1
	bra.s   p_t
p_l:	cmp.l   (%a1),%d0
	bhi.s   p_n
	cmp.l   (%a1),%d6
	bhi.s   p_yes
p_n:	addq.l  #4,%a1
p_t:	subq.l  #1,%d1
	bcc.s   p_l
	movem.l (%sp)+,%d1/%a1
	andi.b  #0xFE,%ccr
	rts
p_yes:	movem.l (%sp)+,%d1/%a1
	ori.b   #1,%ccr
	rts

| the candidates: each long at a word of the stack, the jmpbuf block and the
| live handler frames that is in [D7, A5) -- return addresses, saved registers, resume addresses.
| Code reaches a cold function only through its stub, so nothing else can
| point into a body.
gather:	movem.l %d0-%d1/%a0-%a2,-(%sp)
	lea     CAND(%a3),%a2
	clr.l   CANDN(%a3)
	movea.l %sp,%a0
	movea.l (STACKBASE).l,%a1
	bsr.s   g_scan
	movea.l #HLO,%a0                | the jmpbuf and the longjmp scratch
	movea.l #HHI,%a1
	bsr.s   g_scan
	move.l  (HDEPTH).l,%d0          | the live handler frames, the depth
	cmpi.l  #HMAX,%d0               |   clamped to the fixed area's
	bls.s   g_fr
	move.l  #HMAX,%d0
g_fr:	lsl.l   #5,%d0
	movea.l #HFR,%a0
	lea     (%a0,%d0.l),%a1
	bsr.s   g_scan
	tst.l   CANDN(%a3)
	bmi.s   g_r
	move.l  %a2,%d0
	lea     CAND(%a3),%a0
	sub.l   %a0,%d0
	lsr.l   #2,%d0
	move.l  %d0,CANDN(%a3)
g_r:	movem.l (%sp)+,%d0-%d1/%a0-%a2
	rts
g_scan:	cmpa.l  %a1,%a0
	bcc.s   gs_r
	move.l  (%a0),%d0
	addq.l  #2,%a0
	cmp.l   %d7,%d0
	bcs.s   g_scan
	cmp.l   %a5,%d0
	bcc.s   g_scan
	move.l  %d0,(%a2)+
	move.l  %a2,%d1
	sub.l   %a3,%d1
	cmpi.l  #CAND+4*NCAND,%d1
	bcs.s   g_scan
	moveq   #-1,%d1                 | too many: everything in the way is pinned
	move.l  %d1,CANDN(%a3)
	subq.l  #4,%a2
gs_r:	rts
