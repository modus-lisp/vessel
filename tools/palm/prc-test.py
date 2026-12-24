"""prc-test.py MODUS.PRC: the PRC's own 68K code (built with MODUS_PALM_AUTOSTART=1) run on a CPU emulator,
Palm OS's traps answered here: each way it is launched, with and without the mark MODUS.PLM on the card.
Needs the unicorn module (pip install unicorn)."""
import struct,sys
from unicorn import *; from unicorn.m68k_const import *
prc=open(sys.argv[1],'rb').read(); n=struct.unpack('>H',prc[76:78])[0]
res=[(prc[78+10*i:82+10*i],)+struct.unpack('>HI',prc[82+10*i:88+10*i]) for i in range(n)]
off={(t,i):o for t,i,o in res}; ends=sorted(o for _,_,o in res)+[len(prc)]
o=off[(b'code',1)]; code=prc[o:ends[ends.index(o)+1]]
C,S,D=0x10000,0x30000,0x40000
def run(cmd,note=None,keys=0,vols=()):
    """vols: list of sets of paths; returns (d0, calls, vols, sp ok)"""
    vols=[set(v) for v in vols]; calls=[]; u=Uc(UC_ARCH_M68K,UC_MODE_BIG_ENDIAN); u.ctl_set_cpu_model(UC_CPU_M68K_M68000)
    u.mem_map(0,0x80000); u.mem_write(C,code)
    w32=lambda a,v:u.mem_write(a,struct.pack('>I',v)); w16=lambda a,v:u.mem_write(a,struct.pack('>H',v))
    r32=lambda a:struct.unpack('>I',u.mem_read(a,4))[0]; r16=lambda a:struct.unpack('>H',u.mem_read(a,2))[0]
    w16(D,cmd); w32(D+2,D+64); u.mem_write(D+64,note or b'    ')
    u.reg_write(UC_M68K_REG_A7,S); w32(S,0x70000)          # return address
    def intr(u,no,_):
        pc=u.reg_read(UC_M68K_REG_PC); sp=u.reg_read(UC_M68K_REG_A7)
        if r16(pc)==0x4E4F: pc+=2                          # at the TRAP itself, or past it
        t=r16(pc); d0=a0=0; name=hex(t)
        if t==0xA08F: w32(r32(sp),D); name='startup'
        elif t==0xA090: name='exit'
        elif t==0xA0AC: w16(r32(sp),0); w32(r32(sp+4),0x1234); name=None
        elif t==0xA353: name='register '+bytes(u.mem_read(sp+6,4)).decode()
        elif t==0xA2A2: d0=keys; name='keys'
        elif t==0xA356: name='deferred '+bytes(u.mem_read(r32(sp),4)).decode()
        elif t==0xA0A7: name='switch %x cmd %d'%(r32(sp+2),r16(sp+6))
        elif t==0xA234: name='sound %d'%r16(sp)
        elif t in(0xA200,0xA05F,0xA021): a0=0x50000; name=None
        elif t in(0xA3A2,0xA376): a0=0x50000; name=None
        elif t==0xA45A: name='TAKEOVER'
        elif t in(0xA022,0xA061): name=None
        elif t==0xA348:
            sel=u.reg_read(UC_M68K_REG_D2)
            if sel==27:
                vp,ip=r32(sp),r32(sp+4); it=r32(ip)
                if it>=len(vols): d0=0x2A0B; w32(ip,0xFFFFFFFF); name='enum none'
                else: w16(vp,it+1); w32(ip,it+1 if it+1<len(vols) else 0xFFFFFFFF); name='enum vol%d'%(it+1)
            elif sel==8:
                v=r16(sp); b=bytes(u.mem_read(r32(sp+2),32)).split(b'\0')[0].decode()
                if b in vols[v-1]: vols[v-1].discard(b); name='delete vol%d %s: ok'%(v,b)
                else: d0=0x2A05; name='delete vol%d %s: none'%(v,b)
            else: name='VFS?%d'%sel
        else: name='UNKNOWN '+name
        if name: calls.append(name)
        # Palm OS may change d0-d2, a0-a1: garbage in what is not a result
        for r in(UC_M68K_REG_D1,UC_M68K_REG_D2,UC_M68K_REG_A1): u.reg_write(r,0xDEADBEEF)
        u.reg_write(UC_M68K_REG_D0,d0|(0xBAD0000 if t==0xA348 else 0)); u.reg_write(UC_M68K_REG_A0,a0)
        u.reg_write(UC_M68K_REG_PC,pc+2)
    u.hook_add(UC_HOOK_INTR,intr)
    u.emu_start(C,0x70000,count=5000)
    return u.reg_read(UC_M68K_REG_PC)==0x70000 and u.reg_read(UC_M68K_REG_A7)==S+4, calls, vols
M='/MODUS.PLM'; bad=0
def case(name,want,gone=None,**k):
    global bad
    ok,c,v=run(**k); s=[x for x in c if x not in('startup','exit')]
    good=ok and c[0]=='startup' and c[-1]=='exit' and all(any(w in x for x in s) for w in want['yes']) and not any(w in x for x in s for w in want.get('no',())) and (gone is None or all(M not in x for x in v)==gone)
    bad+=not good; print('ok  ' if good else 'FAIL',name,'|',' ; '.join(s))
case('reset',{'yes':['register rstf','register Mdus']},cmd=5)
case('reset done, no button',{'yes':['deferred Mdus']},cmd=51,note=b'rstf')
case('reset done, button held',{'yes':['keys'],'no':['deferred']},cmd=51,note=b'rstf',keys=8)
case('auto-start, no mark',{'yes':['switch 1234 cmd 0']},cmd=51,note=b'Mdus',vols=[['/MODUS.BIN']])
case('auto-start, MARK',{'yes':['ok'],'no':['switch']},True,cmd=51,note=b'Mdus',vols=[['/MODUS.BIN',M]])
case('auto-start, mark on 2nd volume',{'yes':['vol2 '+M+': ok'],'no':['switch']},True,cmd=51,note=b'Mdus',vols=[[],[M]])
case('auto-start, card not mounted',{'yes':['switch']},cmd=51,note=b'Mdus')
case('launch, no mark',{'yes':['TAKEOVER']},cmd=0,vols=[['/MODUS.BIN']])
case('launch, no card',{'yes':['TAKEOVER']},cmd=0)
case('launch by a tap: the card not touched',{'yes':['TAKEOVER'],'no':['enum','delete']},False,cmd=0,vols=[[M]])
case('other launch code',{'yes':[],'no':['TAKEOVER','switch','enum']},cmd=1)
print('BAD' if bad else 'ALL OK',bad)
