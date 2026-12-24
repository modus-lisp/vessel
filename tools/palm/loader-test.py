"""loader-test.py LOADER [CASE...]: the Palm's second stage (palm-prc.lisp's loader or harness) against small
cards, each case its own QEMU, all at once: FAT16 and FAT32, DOWN held at the start or halfway for
MODUS.OLD, a file missing, a card that keeps real command times (PALM_MMC_TIMED), a card that stays silent
for a while after a reset (PALM_CARD_STICKY_MS).  The images on the cards are four instructions that print a
letter.  PALM_QEMU: a qemu-system-arm with qemu-palmte2.patch.  OUT=DIR keeps the cards and screenshots.
SAW=1 starts it as Palm OS's auto-start does.  Needs mtools."""
import subprocess, struct, sys, os, time, socket, json, threading, tempfile
Q=os.environ.get('PALM_QEMU','qemu-system-arm')
if os.environ.get('OUT'): D=os.path.abspath(os.environ['OUT']); os.makedirs(D,exist_ok=True)
else: T=tempfile.TemporaryDirectory(); D=T.name
loader=os.path.abspath(sys.argv[1])
def image(letter, mb):
    f=f'{D}/img{letter}{mb}'
    if not os.path.exists(f):
        open(f,'wb').write((struct.pack('<5I',0xE3A00000|ord(letter),0xE59F1004,0xE5810000,0xEAFFFFFE,0x40100000)).ljust(mb<<20,b'\xA5'))
    return f
def card(name, fat, files):
    c=f'{D}/{name}.card'
    if os.path.exists(c): os.remove(c)
    os.truncate(os.open(c,os.O_CREAT|os.O_RDWR),64<<20)
    mbr=bytearray(512); mbr[0x1BE:0x1CE]=bytes([0,0,0,0,6 if fat==16 else 12,0,0,0])+struct.pack('<II',2048,64*2048-2048); mbr[510:]=b'\x55\xAA'
    with open(c,'r+b') as f: f.write(mbr)
    subprocess.run(['mformat','-i',c+'@@1M']+([] if fat==16 else ['-F'])+['-v','MODUS','::'],check=True)
    for n,src in files: subprocess.run(['mcopy','-i',c+'@@1M',src,'::'+n],check=True)
    return c
N,O=image('N',4),image('O',3)
BIN,OLD=('MODUS.BIN',N),('MODUS.OLD',O)
cases={ # fat, files, press, expected ending, expected file lines
 'both32':(32,[BIN,OLD],None,'N',['BIN']), 'both16':(16,[OLD,BIN],None,'N',['BIN']),
 'press32':(32,[BIN,OLD],'mid','O',['BIN','OLD']), 'press16':(16,[BIN,OLD],'start','O',['BIN','OLD']),
 'oldonly':(16,[OLD],None,'O',['OLD']), 'binonly-press':(16,[BIN],'mid','N',['BIN','BIN']),
 'timed16':(16,[BIN,OLD],None,'N',['BIN']), 'timed32':(32,[BIN,OLD],None,'N',['BIN']), 'sticky300':(16,[BIN,OLD],None,'N',['BIN']), 'sticky1200':(16,[BIN,OLD],None,'N',['BIN']), 'sticky99999':(16,[BIN,OLD],None,'SDL! B',[]),
 'neither':(32,[],None,'SDL! G',[])}
res={}; shot=set()
def run(name):
    fat,files,press,want,lines=cases[name]
    c=card(name,fat,files); at=f'{D}/{name}.atags'; ser=f'{D}/{name}.ser'; qs=f'{D}/{name}.qmp'
    for f in (ser,qs):
        if os.path.exists(f): os.remove(f)
    open(at,'wb').write(struct.pack('<5I',5,0x54410001,1,4096,0)+struct.pack('<4I',4,0x54410002,16<<20,0xA0000000)+struct.pack('<2I',0,0))
    p=subprocess.Popen([Q,'-M','palmte2','-m','64','-drive',f'if=sd,format=raw,file={c}','-device',f'loader,file={at},addr=0xA0000100,force-raw=on',
      '-device',f'loader,file={loader},addr=0xA0E00000,force-raw=on,cpu-num=0',*(['-device','loader,data=0x052a9680,data-len=4,addr=0xA0A00050'] if os.environ.get('SAW') else []),'-display','none','-serial','file:'+ser,'-qmp',f'unix:{qs},server,nowait','-no-reboot']+(['-icount','shift=3'] if name.startswith('timed') else []),env=dict(os.environ,**({'PALM_MMC_TIMED':'1'} if name.startswith('timed') else {}),**({'PALM_CARD_STICKY_MS':name[6:]} if name.startswith('sticky') else {})),stderr=open(f'{D}/{name}.err','w'))
    try:
        while not os.path.exists(qs): time.sleep(.05)
        s=socket.socket(socket.AF_UNIX); s.connect(qs); f=s.makefile('rw'); f.readline()
        def qmp(cmd,args=None):
            f.write(json.dumps({'execute':cmd,**({'arguments':args} if args else {})})+'\n'); f.flush()
            while True:
                r=json.loads(f.readline())
                if 'return' in r or 'error' in r: return r
        qmp('qmp_capabilities')
        key=lambda d: qmp('input-send-event',{'events':[{'type':'key','data':{'down':d,'key':{'type':'qcode','data':'down'}}}]})
        if press=='start': key(True)
        t0=time.time(); pressed=False; txt=''
        while time.time()-t0<80:
            txt=open(ser,errors='replace').read() if os.path.exists(ser) else ''
            if press=='mid' and not pressed and 'BIN' in txt and '.' in txt.split('BIN')[-1]: key(True); pressed=True
            if 'SDL: go' in txt.replace('\r','') and txt.strip()[-1] in 'NO' or 'SDL! ' in txt and txt.strip()[-1].isupper() and 'SDL! ' in txt[-12:]: break
            if '.' in txt.split('MODUS.')[-1] and name not in shot: shot.add(name); qmp('screendump',{'filename':f'{D}/{name}-mid.ppm'})
            time.sleep(.03)
        time.sleep(.3); txt=open(ser,errors='replace').read()
        qmp('screendump',{'filename':f'{D}/{name}.ppm'})
        got=[l.split('MODUS.')[1][:3] for l in txt.splitlines() if 'SDL: MODUS.' in l]
        ok=txt.strip().endswith(want) and got==lines
        res[name]=(ok,f'{time.time()-t0:.0f}s files {got} end {txt.strip()[-8:]!r}')
    finally: p.kill()
ts=[threading.Thread(target=run,args=(n,)) for n in (sys.argv[2:] or cases)]
[t.start() for t in ts]; [t.join() for t in ts]
for n,(ok,m) in res.items(): print('ok  ' if ok else 'FAIL',n,m)
good=sum(o for o,_ in res.values()); print(good,'of',len(ts)); sys.exit(good!=len(ts))
