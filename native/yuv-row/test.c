#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
static int clamp(int v){return v<0?0:v>255?255:v;}
static uint32_t ref(int y,int u,int v){int c=298*(y-16),d=u-128,e=v-128;
 return (uint32_t)clamp((c+409*e+128)>>8)<<16|(uint32_t)clamp((c-100*d-208*e+128)>>8)<<8|(uint32_t)clamp((c+516*d+128)>>8);}
int main(){
  FILE*f=fopen("blob.bin","rb"); uint8_t buf[8192]; size_t n=fread(buf,1,sizeof buf,f); fclose(f);
  void*code=mmap(0,8192,PROT_READ|PROT_WRITE|PROT_EXEC,MAP_PRIVATE|MAP_ANONYMOUS|MAP_32BIT,-1,0);
  memcpy(code,buf,n);
  uint32_t*blk=(uint32_t*)((char*)mmap((void*)0x0F4FF000,4096,PROT_READ|PROT_WRITE,MAP_PRIVATE|MAP_ANONYMOUS|MAP_FIXED,-1,0)+0xC0);
  uint8_t*Y=mmap(0,1<<16,PROT_READ|PROT_WRITE,MAP_PRIVATE|MAP_ANONYMOUS|MAP_32BIT,-1,0),*U=Y+4096,*V=Y+8192;
  uint32_t*out=(uint32_t*)(Y+16384); long bad=0,cases=0;
  srand(7);
  for(int t=0;t<20000;t++){
    for(int i=0;i<2000;i++){Y[i]=rand();} for(int i=0;i<1000;i++){U[i]=rand();V[i]=rand();}
    if(t<256){for(int i=0;i<2000;i++)Y[i]=t;}       /* every Y with extreme chroma */
    if(t%3==0){for(int i=0;i<1000;i++){U[i]=(i&1)?255:0;V[i]=(i&2)?255:0;}}
    int x0=rand()%300, cnt=rand()%600, k=1+(t%7==0)+(t%11==0), wide=(t&1);
    memset(out,0xAB,cnt*k*8+64);
    blk[0]=(uint32_t)(uintptr_t)(Y+x0); blk[1]=(uint32_t)(uintptr_t)U; blk[2]=(uint32_t)(uintptr_t)V;
    blk[3]=x0; blk[4]=cnt; blk[5]=(uint32_t)(uintptr_t)out; blk[6]=k; blk[7]=wide?8:4;
    long r=((long(*)(void))code)();
    if(r!=0){printf("rax %ld\n",r);return 1;}
    for(int i=0;i<cnt;i++){uint32_t w=ref(Y[x0+i],U[(x0+i)>>1],V[(x0+i)>>1]);
      for(int j=0;j<k;j++){uint64_t got=wide?((uint64_t*)out)[i*k+j]:out[i*k+j], want=wide?(uint64_t)w<<1:w;
        if(got!=want){bad++; if(bad<5)printf("t%d x0=%d i=%d k=%d wide=%d got %llx want %llx\n",t,x0,i,k,wide,(unsigned long long)got,(unsigned long long)want);}}}
    if((wide?((uint32_t*)((uint64_t*)out+cnt*k))[0]:out[cnt*k])!=0xABABABAB){printf("overrun t%d\n",t);bad++;}
    cases++;
  }
  printf("cases %ld, mismatches %ld\n",cases,bad);
  /* speed: 1280 px rows */
  struct timespec a,b; clock_gettime(CLOCK_MONOTONIC,&a);
  for(int r=0;r<10000;r++){blk[3]=0;blk[4]=1280;blk[6]=1;blk[0]=(uint32_t)(uintptr_t)Y;blk[7]=4;((long(*)(void))code)();}
  clock_gettime(CLOCK_MONOTONIC,&b);
  printf("%.2f ns/px\n",((b.tv_sec-a.tv_sec)*1e9+(b.tv_nsec-a.tv_nsec))/(10000.0*1280));
  return bad!=0;
}
