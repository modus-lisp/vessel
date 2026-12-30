import struct,sys,zlib,subprocess,os,tempfile,shutil
# check.py IMG SUMS [final]: a whole GPT, and p1's and p2's files as they were; "final": fsck finds nothing
img,sums=sys.argv[1:3]; final=len(sys.argv)>3; f=open(img,'rb'); n=os.path.getsize(img)//512
def rd(l,c): f.seek(l*512); return f.read(c*512)
def gpt(l):
    h=bytearray(rd(l,1)); 
    if h[:8]!=b'EFI PART': return None
    z,c=struct.unpack_from('<II',h,12); h[16:20]=b'\0'*4
    if zlib.crc32(h[:z])!=c: return None
    e=rd(struct.unpack_from('<Q',h,72)[0],32)
    return e if zlib.crc32(e)==struct.unpack_from('<I',h,88)[0] else None
a,b=gpt(1),gpt(n-1); e=a or b; ok=bool(e); why=[] if e else ['no GPT']
if final and (not a or a!=b): why.append('tables')
want=dict(reversed(l.split()) for l in open(sums)); t=tempfile.mkdtemp(dir=os.path.dirname(img)); env=dict(os.environ,MTOOLS_SKIP_CHECK='1')
if e:
  for k in (0,1):
    s,l=struct.unpack_from('<QQ',e,128*k+32); d=f"{t}/{k}"; os.mkdir(d)
    r=subprocess.run(['mcopy','-n','-s','-i',f'{img}@@{s*512}','::/*',d],env=env,capture_output=True,text=True)
    for x in 'abcd':
      p=f'{d}/f{k}{x}'
      if not os.path.exists(p) or subprocess.run(['md5sum',p],capture_output=True,text=True).stdout.split()[0]!=want[f'f{k}{x}']: why.append(f'f{k}{x} {r.stderr[:80]}')
    bs=rd(s,1); tot=struct.unpack_from('<I',bs,32)[0]; hid=struct.unpack_from('<I',bs,28)[0]
    if tot>l-s+1: why.append(f'p{k+1} volume longer than partition')
    if hid!=s: why.append(f'p{k+1} hidden {hid} not {s}')
    if final:
      v=f'{t}/v'; subprocess.run(['dd',f'if={img}',f'of={v}','bs=1M',f'skip={s//2048}',f'count={(l-s+1)//2048}','conv=sparse','status=none'])
      q=subprocess.run(['/sbin/fsck.vfat','-n',v],capture_output=True,text=True)
      if q.returncode or 'differ' in q.stdout: why.append(q.stdout[:300])
shutil.rmtree(t); print('ok' if not why else 'BAD '+'; '.join(why)); sys.exit(bool(why))
