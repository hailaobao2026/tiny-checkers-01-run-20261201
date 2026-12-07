import json,os,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL")or exit("no env")
S=[[-1]*4 for _ in range(32)]
J=[[-1]*4 for _ in range(32)]
for q in range(32):
 r=q//4;f=q%4*2+r%2
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r1,f1=r+a,f+b
  if 0<=r1<8 and 0<=f1<8:
   S[q][d]=r1*4+(f1-r1%2)//2
   r2,f2=r+2*a,f+2*b
   if 0<=r2<8 and 0<=f2<8:J[q][d]=r2*4+(f2-r2%2)//2
PM=[0]*32;PK=[0]*32
for q in range(32):
 r=q//4;f=q%4*2+r%2
 v=(0,2,5,9,14,20,27,0)[r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6)else 4 if f==4 else 0
 PM[q]=v;PK[q]=3*(min(f,7-f)+min(r,7-r))-6
def ev(B,W,K,blk):
 s=m=p=0
 for M,g in((B,1),(W,-1)):
  b=M
  while b:
   x=b&-b;q=x.bit_length()-1;b^=x;p+=1;k=K>>q&1
   v=260+PK[q]if k else 100+PM[q if g>0 else 31-q]
   s+=g*v;m+=g*(260 if k else 100)
 t=s+m*(24-p)//96
 return t if blk else-t
def jmp(q,oc,th,kg,f0,l0,blk,fr,tk,out):
 a=0
 for d in range(f0,l0+1):
  l=J[q][d]
  if l<0 or oc>>l&1:continue
  mid=S[q][d]
  if not th>>mid&1:continue
  a=1;n=tk|1<<mid
  if not kg and((blk and l>27)or(not blk and l<4)):out.append((fr,l,n,1))
  else:jmp(l,oc&~(1<<mid),th&~(1<<mid),kg,f0,l0,blk,fr,n,out)
 if not a and tk:out.append((fr,q,tk,0))
def gen(us,th,K,blk):
 oc=us|th;cp=[];m=us
 while m:
  x=m&-m;q=x.bit_length()-1;m^=x;kg=K>>q&1
  jmp(q,oc&~(1<<q),th,kg,0 if kg or blk else 2,3 if kg or not blk else 1,blk,q,0,cp)
 if cp:return cp,1
 mv=[];m=us
 while m:
  x=m&-m;q=x.bit_length()-1;m^=x;kg=K>>q&1
  for d in range(0 if kg or blk else 2,4 if kg or not blk else 2):
   t=S[q][d]
   if t>=0 and not oc>>t&1:mv.append((q,t,0,1 if not kg and((blk and t>27)or(not blk and t<4))else 0))
 return mv,0
TT={}
ND=0
BD=8000
class X(Exception):pass
def ng(us,th,K,blk,d,a,b,pl,q):
 global ND
 ND+=1
 if ND>=BD:raise X
 if q>=40:return 0
 k=(us,th,K,blk,q);e=TT.get(k);a0=a;b0=b
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1 and e[2]>a:a=e[2]
  elif e[1]==-1 and e[2]<b:b=e[2]
  if a>=b:return e[2]
 mv,cp=gen(us,th,K,blk)
 if not mv:return -9999+pl
 if d<=0 and not cp:return ev(us if blk else th,th if blk else us,K,blk)
 if e and e[3]:
  for i,mo in enumerate(mv):
   if mo==e[3]:mv.insert(0,mv.pop(i));break
 elif len(mv)>1:mv.sort(key=lambda m:-(m[2].bit_count()*4+(m[2]&K>0)+m[3]))
 bs=-10**9;bm=mv[0];al=a
 for mo in mv:
  fr,to,tk,cr=mo
  nu=th&~tk;nt=(us&~(1<<fr))|(1<<to);nk=K&~(1<<fr)&~tk
  if cr or K>>fr&1:nk|=1<<to
  sc=-ng(nu,nt,nk,1-blk,d-1 if d>0 else 0,-b,-al,pl+1,0 if tk else q+1)
  if sc>bs:bs=sc;bm=mo
  if bs>al:al=bs
  if al>=b:break
 if len(TT)>400000:TT.clear()
 TT[k]=(d,-1 if bs<=a0 else 1 if bs>=b0 else 0,bs,bm)
 return bs
def sq(s):
 f=ord(s[0])-97;r=int(s[1])-1
 return r*4+(f-r%2)//2
def rmv(mv,blk,K):
 ss=[mv[i:i+2]for i in range(0,len(mv),2)]
 fr=sq(ss[0]);to=sq(ss[-1]);tk=0
 for i in range(len(ss)-1):
  a=ss[i];c=ss[i+1]
  mf=(ord(a[0])+ord(c[0])-194)//2;mr=(int(a[1])+int(c[1]))//2-1
  tk|=1<<(mr*4+(mf-mr%2)//2)
 return(fr,to,tk,1 if((blk and to>27)or(not blk and to<4))and not K>>fr&1 else 0)
def parse(pos):
 p=pos.split();B=W=K=0
 for i,c in enumerate(p[0]):
  if c!='.':
   x=1<<i
   if c in'bB':B|=x
   else:W|=x
   if c.isupper():K|=x
 return B,W,K,p[1]=='b',int(p[2])
def post(p,body):
 q=u.Request(U+p,data=json.dumps(body).encode())
 with u.urlopen(q)as r:return json.load(r)
def main():
 global ND
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   B,W,K,blk,qu=parse(g["position"])
   us=B if blk else W;th=W if blk else B
   lm=g["legal_moves"]
   if len(lm)==1:mv=lm[0]
   else:
    rm=[(rmv(m,blk,K),m)for m in lm]
    best=rm[0][1]
    ND=0
    try:
     for d in range(1,50):
      cur=-10**9;cm=rm[0][1];al=-10**9
      for mo,ms in rm:
       fr,to,tk,cr=mo
       nu=th&~tk;nt=(us&~(1<<fr))|(1<<to);nk=K&~(1<<fr)&~tk
       if cr or K>>fr&1:nk|=1<<to
       sc=-ng(nu,nt,nk,1-blk,d-1,-10**9,-al,1,qu)
       if sc>cur:cur=sc;cm=ms
       if cur>al:al=cur
      best=cm
    except X:pass
    mv=best
   g=post("/move",{"game":g["game"],"move":mv})
if __name__=="__main__":main()
