import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL")
R=[i//4 for i in range(32)]
F=[(i%4)*2+(i//4)%2 for i in range(32)]
C=[3-abs(2*F[i]-7)//2 for i in range(32)]
D=((1,-1),(1,1),(-1,-1),(-1,1))
ST=[[-1]*4 for _ in range(32)]
JM=[[-1]*4 for _ in range(32)]
MD=[[-1]*4 for _ in range(32)]
for i in range(32):
 for d,(dr,df) in enumerate(D):
  r,f=R[i]+dr,F[i]+df
  if 0<=r<8 and 0<=f<8:
   j=r*4+f//2;ST[i][d]=j;MD[i][d]=j
   r2,f2=r+dr,f+df
   if 0<=r2<8 and 0<=f2<8:JM[i][d]=r2*4+f2//2
def sq(i):return chr(97+F[i])+str(R[i]+1)
def ix(n):return (ord(n[1])-49)*4+(ord(n[0])-97)//2
def parse(m):return tuple(ix(m[i:i+2]) for i in range(0,len(m),2))
def mid(a,c):return ((R[a]+R[c])//2)*4+((F[a]+F[c])//2)//2
def J(m):return abs(R[m[1]]-R[m[0]])==2
def caps(b,s,q,pa,out):
 p=b[q];f=0
 for d in range(4):
  if abs(p)==1 and (p>0)!=(d<2):continue
  m=MD[q][d];t=JM[q][d]
  if m<0 or t<0 or b[t] or not b[m] or b[m]*s>0:continue
  v=b[m];b[m]=0;b[q]=0;b[t]=p
  cr=abs(p)==1 and (R[t]==7 if p>0 else R[t]==0)
  if cr:b[t]=p*2;out.append(pa+(t,));f=1
  elif caps(b,s,t,pa+(t,),out):f=1
  else:out.append(pa+(t,));f=1
  b[t]=0;b[m]=v;b[q]=p
 return f
def gen(b,s):
 out=[]
 for q in range(32):
  p=b[q]
  if p and p*s>0:caps(b,s,q,(q,),out)
 if out:return out
 for q in range(32):
  p=b[q]
  if p and p*s>0:
   for d in range(4):
    if abs(p)==1 and (p>0)!=(d<2):continue
    t=ST[q][d]
    if t>=0 and not b[t]:out.append((q,t))
 return out
def ev(b,s):
 v=0
 for i,p in enumerate(b):
  if p==1:v+=100+6*R[i]+C[i]
  elif p==2:v+=200+C[i]
  elif p==-1:v-=100+6*(7-R[i])+C[i]
  elif p==-2:v-=200+C[i]
 return v*s
def do(b,m):
 p=b[m[0]];cap=[];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if J((a,c)):
   j=mid(a,c);cap.append((j,b[j]));b[j]=0
 cr=abs(p)==1 and (R[m[-1]]==7 if p>0 else R[m[-1]]==0)
 b[m[-1]]=p*2 if cr else p
 return (m,cap,p)
def undo(b,u):
 m,cap,p=u;b[m[-1]]=0
 for j,v in cap:b[j]=v
 b[m[0]]=p
N=[0];TT={};BUD=32000
class TO(Exception):pass
def qs(b,s,a,be,ply,nc):
 N[0]+=1
 if N[0]>BUD:raise TO
 st=ev(b,s)
 if nc>27:st=st*(40-nc)//12
 if st>=be:return be
 if st>a:a=st
 ms=gen(b,s)
 if not ms:return -100000+ply
 if not J(ms[0]):return a
 ms.sort(key=lambda m:-(abs(b[mid(m[0],m[1])])))
 for m in ms:
  u=do(b,m);v=-qs(b,-s,-be,-a,ply+1,0);undo(b,u)
  if v>a:a=v
  if a>=be:return be
 return a
def sr(b,s,d,a,be,ply,nc):
 N[0]+=1
 if N[0]>BUD:raise TO
 if nc>=40:return 0
 if d<=0:return qs(b,s,a,be,ply,nc)
 k=(tuple(b),s)
 e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  elif e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
 ms=gen(b,s)
 if not ms:return -100000+ply
 bm=e[3] if e else None
 ms.sort(key=lambda m:(m!=bm,not J(m),-len(m),-(abs(b[mid(m[0],m[1])]) if J(m) else 0),-(R[m[-1]] in(0,7))))
 bv=-1000000;fl=2;bb=None;f=0
 for m in ms:
  u=do(b,m);c=0 if J(m) else nc+1
  if f:
   v=-sr(b,-s,d-1,-a-1,-a,ply+1,c)
   if a<v<be:v=-sr(b,-s,d-1,-be,-a,ply+1,c)
  else:v=-sr(b,-s,d-1,-be,-a,ply+1,c);f=1
  undo(b,u)
  if v>bv:bv=v;bb=m
  if v>a:a=v;fl=0
  if a>=be:fl=1;break
 TT[k]=(d,bv,fl,bb)
 return bv
def choose(b,s,legal,nc):
 if len(legal)==1:return legal[0]
 best=legal[0];N[0]=0
 for D in range(1,15):
  try:
   cb=-10**9;cm=best
   for ms in legal:
    m=parse(ms);bb=list(b);u=do(bb,m)
    v=-sr(bb,-s,D-1,-10**9,10**9,1,0 if J(m) else nc+1)
    undo(bb,u)
    if v>cb:cb=v;cm=ms
   best=cm
  except TO:
   break
 return best
def post(p,body):
 q=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(q) as r:return json.load(r)
V={"b":1,"B":2,"w":-1,"W":-2}
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  f=g["position"].split();b=[V.get(c,0) for c in f[0]]
  s=1 if f[1]=="b" else -1
  g=post("/move",{"game":g["game"],"move":choose(b,s,g["legal_moves"],int(f[2]))})
 print("game",g["game"],g.get("outcome"),g.get("reason"),file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
