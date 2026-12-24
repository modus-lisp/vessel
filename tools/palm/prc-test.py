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
def run(cmd,note=None,keys=0,vols=(),mount=0,stop=None,model=b'Zir4'):
    """vols: list of sets of paths; returns (d0, calls, vols, sp ok)"""
    vols=[set(v) for v in vols]; calls=[]; clock=[1000]; ev=[0]; u=Uc(UC_ARCH_M68K,UC_MODE_BIG_ENDIAN); u.ctl_set_cpu_model(UC_CPU_M68K_M68000)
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
        elif t==0xA27B:
            if (bytes(u.mem_read(sp,4)),r16(sp+4))!=(b'psys',21): name='FtrGet?'
            elif model: u.mem_write(r32(sp+6),model); name=None
            else: d0=0x0C01; name=None
        elif t==0xA194: name='ALERT %d %s'%(r16(sp),bytes(u.mem_read(r32(sp+2),8)).split(b'\0')[0].decode())
        elif t==0xA0F7: d0=clock[0]; name=None
        elif t==0xA11D:
            ev[0]+=1; clock[0]+=r32(sp+4); w16(r32(sp),22 if stop==ev[0] else 0); name=None if ev[0]>1 else 'events'
        elif t==0xA0A9: name=None
        elif t==0xA45A: name='TAKEOVER saw %08x'%r32(0x50000+80)
        elif t in(0xA022,0xA061): name=None
        elif t==0xA348:
            sel=u.reg_read(UC_M68K_REG_D2)
            if sel==27:
                vp,ip=r32(sp),r32(sp+4); it=r32(ip)
                if it>=len(vols) or clock[0]-1000<mount: d0=0x290D; w32(ip,0xFFFFFFFF); name='enum none' if 'enum none' not in calls else None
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
    u.emu_start(C,0x70000,count=50000)
    return u.reg_read(UC_M68K_REG_PC)==0x70000 and u.reg_read(UC_M68K_REG_A7)==S+4, calls, vols
M='/MODUS.PLM'; bad=0
def case(name,want,gone=None,**k):
    global bad
    ok,c,v=run(**k); s=[x for x in c if x not in('startup','exit')]
    good=ok and c[0]=='startup' and c[-1]=='exit' and all(any(w in x for x in s) for w in want['yes']) and not any(w in x for x in s for w in want.get('no',())) and (gone is None or all(M not in x for x in v)==gone)
    bad+=not good; print('ok  ' if good else 'FAIL',name,'|',' ; '.join(s))
TRY=sys.argv[2].encode() if len(sys.argv)>2 else None    # a MODUS_PALM_TRY build, for that model
if TRY:
    case('its own model',{'yes':['TAKEOVER'],'no':['ALERT']},cmd=0,model=TRY)
    for m in (b'Zir4',b'TnT5',b'Cct1',None):
        if m!=TRY: case('another: %s'%m,{'yes':['ALERT 1000 '+(m or b'????').decode()],'no':['TAKEOVER']},cmd=0,model=m)
    case('reset',{'yes':[],'no':['register']},cmd=5,model=TRY)
    print('BAD' if bad else 'ALL OK',bad); sys.exit(bad)
for m in (b'D050',b'Arz1',b'MT64',b'Zi22',b'Cct1',None):
    n=(m or b'????').decode()
    case('tapped on '+n,{'yes':['ALERT 1000 '+n],'no':['TAKEOVER','sound','enum']},cmd=0,model=m,vols=[[M]])
    case('reset on '+n,{'yes':[],'no':['register','ALERT']},cmd=5,model=m)
case('reset',{'yes':['register rstf','register Mdus']},cmd=5)
case('reset done, no button',{'yes':['deferred Mdus']},cmd=51,note=b'rstf')
case('reset done, button held',{'yes':['keys'],'no':['deferred']},cmd=51,note=b'rstf',keys=8)
case('our notification',{'yes':['switch 1234 cmd 32769'],'no':['enum']},cmd=51,note=b'Mdus',vols=[[M]])
A=0x8001
case('auto-start, no mark',{'yes':['TAKEOVER saw 80002a05'],'no':['events']},cmd=A,vols=[['/MODUS.BIN']])
case('auto-start, MARK',{'yes':['ok'],'no':['TAKEOVER']},True,cmd=A,vols=[['/MODUS.BIN',M]])
case('auto-start, mark on 2nd volume',{'yes':['vol2 '+M+': ok'],'no':['TAKEOVER']},True,cmd=A,vols=[[],[M]])
case('auto-start, MARK, mounted after 1.5 s',{'yes':['events','ok'],'no':['TAKEOVER']},True,cmd=A,vols=[[M]],mount=150)
case('auto-start, no mark, mounted after 1.5 s',{'yes':['TAKEOVER saw 80962a05']},cmd=A,vols=[[]],mount=150)
case('auto-start, no card: 3 s',{'yes':['TAKEOVER saw 812c290d']},cmd=A)
case('auto-start, another app wanted',{'yes':['events'],'no':['TAKEOVER']},cmd=A,stop=3)
case('launch, no mark',{'yes':['TAKEOVER']},cmd=0,vols=[['/MODUS.BIN']])
case('launch, no card',{'yes':['TAKEOVER']},cmd=0)
case('launch by a tap: the card not touched',{'yes':['TAKEOVER'],'no':['enum','delete']},False,cmd=0,vols=[[M]])
case('other launch code',{'yes':[],'no':['TAKEOVER','switch','enum']},cmd=1)
print('BAD' if bad else 'ALL OK',bad)
