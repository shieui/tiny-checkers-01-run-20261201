import json,os,sys,urllib.request,urllib.error
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
F="abcdefgh"
NM=[F[(i%4)*2+i//4%2]+str(i//4+1)for i in range(32)]
SQ={n:i for i,n in enumerate(NM)}
ST=[];JP=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;s=[];j=[]
 for a,b in((-1,-1),(-1,1),(1,-1),(1,1)):
  x=r+a;y=f+b
  s.append(x*4+(y-(x&1))//2 if 0<=x<8 and 0<=y<8 else -1)
  x=r+2*a;y=f+2*b
  j.append((x*4+(y-(x&1))//2,(r+a)*4+(f+b-((r+a)&1))//2) if 0<=x<8 and 0<=y<8 else None)
 ST.append(s);JP.append(j)
V=[[0]*32 for _ in range(5)];MV=[0]*5
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;c=3 if 2<=f<=5 else 0
 V[3][i]=100+r*4+c;V[4][i]=175+c;V[1][i]=-100-(7-r)*4-c;V[0][i]=-175-c
MV[3]=100;MV[4]=175;MV[1]=-100;MV[0]=-175
LIM=50000;TT={};KL=[None]*13;N=0
class A(Exception):pass
def jp(b,i,p,s,pa,ca):
 o=[]
 ds=(2,3) if p==s and s>0 else (0,1) if p==s else (0,1,2,3)
 for d in ds:
  g=JP[i][d]
  if g and b[g[1]]*s<0 and not b[g[0]]:
   n=b[:];n[i]=0;n[g[1]]=0;n[g[0]]=p
   if p==s and g[0]//4==(7 if s>0 else 0):o.append((pa+(g[0],),ca+(g[1],)))
   else:
    r=jp(n,g[0],p,s,pa+(g[0],),ca+(g[1],))
    o+=r if r else[(pa+(g[0],),ca+(g[1],))]
 return o
def gen(b,s):
 c=[];m=[];f=7 if s>0 else 0
 for i,p in enumerate(b):
  if p*s<=0:continue
  ds=(2,3) if p==s and s>0 else (0,1) if p==s else (0,1,2,3)
  for d in ds:
   g=JP[i][d]
   if g and b[g[1]]*s<0 and not b[g[0]]:
    n=b[:];n[i]=0;n[g[1]]=0;n[g[0]]=p
    if p==s and g[0]//4==f:c.append(((i,g[0]),(g[1],)))
    else:
     r=jp(n,g[0],p,s,(i,g[0]),(g[1],))
     c+=r if r else[((i,g[0]),(g[1],))]
   else:
    t=ST[i][d]
    if t>=0 and not b[t]:m.append(((i,t),()))
 return c if c else m
def ap(b,m):
 n=b[:];q,c=m;p=n[q[0]];n[q[0]]=0
 for x in c:n[x]=0
 if p==1 and q[-1]//4==7:p=2
 if p==-1 and q[-1]//4==0:p=-2
 n[q[-1]]=p
 return n
def ev(b,s):
 v=0;m=0;n=0
 for i,p in enumerate(b):
  if p:
   k=p+2;v+=V[k][i];m+=MV[k];n+=1
 v+=m*(24-n)//48
 return v if s>0 else -v
def qs(b,s,a,be,q):
 global N;N+=1
 if N>LIM:raise A
 g=gen(b,s)
 if not g:return -10000
 t=ev(b,s)
 if t>=be:return be
 if t>a:a=t
 if q<=0 or not g[0][1]:return a
 for m in g:
  v=-qs(ap(b,m),-s,-be,-a,q-1)
  if v>=be:return be
  if v>a:a=v
 return a
def sr(b,s,d,a,be):
 global N;N+=1
 if N>LIM:raise A
 k=(tuple(b),s);e=TT.get(k);t=None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
  t=e[3]
 if d<=0:return qs(b,s,a,be,10)
 ms=gen(b,s)
 if not ms:return -10000-d
 ms.sort(key=lambda m:(m!=t,m!=KL[d],-len(m[1])))
 bs=-10**9;bm=ms[0];fl=2;oa=a
 for m in ms:
  v=-sr(ap(b,m),-s,d-1,-be,-a)
  if v>bs:bs=v;bm=m
  if v>a:a=v
  if a>=be:fl=1;break
 if fl!=1:fl=0 if bs>oa else 2
 else:KL[d]=bm
 if len(TT)<60000:TT[k]=(d,bs,fl,bm)
 return bs
def pm(mv):
 pa=tuple(SQ[mv[i:i+2]]for i in range(0,len(mv),2));ca=[]
 for x,y in zip(pa,pa[1:]):
  if abs(x//4-y//4)==2:
   r,s=x//4,(x%4)*2+(x//4)%2;u,w=y//4,(y%4)*2+(y//4)%2
   q,v=(r+u)//2,(s+w)//2
   ca.append(q*4+(v-(q&1))//2)
 return(pa,tuple(ca))
def ms(m):return"".join(NM[x]for x in m[0])
def bo(p):
 q={"b":1,"B":2,"w":-1,"W":-2,".":0}
 return[q[c]for c in p.split()[0]]
def ch(b,s,le):
 global N
 ms2=[pm(m)for m in le]
 if len(ms2)==1:return le[0]
 ms2.sort(key=lambda m:-len(m[1]));N=0;bm=ms2[0]
 try:
  for d in range(1,13):
   a=-10**9;be=10**9;bv=-10**9;cm=ms2[0]
   for m in ms2:
    v=-sr(ap(b,m),-s,d-1,-be,-a)
    if v>bv:bv=v;cm=m
    if v>a:a=v
   bm=cm;ms2.remove(cm);ms2.insert(0,cm)
 except A:pass
 return ms(bm)
def post(p,bo):
 q=urllib.request.Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:return{"_http":e.code}
while True:
 g=post("/game",{})
 if g.get("_http"):sys.exit(1)
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  p=g["position"];s=1 if p.split()[1]=="b" else -1
  mv=ch(bo(p),s,g["legal_moves"])
  r=post("/move",{"game":g["game"],"move":mv})
  if r.get("_http")==400:r=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  g=r
