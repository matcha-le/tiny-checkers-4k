import json,os,sys,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
R=[i//4 for i in range(32)]
C=[(i%4)*2+i//4%2 for i in range(32)]
NM=[F[C[i]]+str(R[i]+1)for i in range(32)]
def nb(i,dr,df):
 r=R[i]+dr;f=C[i]+df
 if 0<=r<8 and 0<=f<8 and f%2==r%2:
  s=r*4+(f-r%2)//2;r+=dr;f+=df
  if 0<=r<8 and 0<=f<8 and f%2==r%2:return s,r*4+(f-r%2)//2
  return s,-1
 return -1,-1
NB=[[nb(i,dr,df)for dr,df in((1,1),(1,-1),(-1,1),(-1,-1))]for i in range(32)]
PM=[(0,3,6,10,14,19,25,34)[R[i]]+(6 if R[i]==0 else 0)for i in range(32)]
PK=[int(6-2*max(abs(C[i]-3.5),abs(R[i]-3.5)))for i in range(32)]
TT={};KL=[None]*64;HS=[0]*1024;NN=0;BUD=15000
class A(Exception):pass
def cap(b,s,i,p,path,out):
 f=0
 for d in range(4):
  if p==1 and d>1:continue
  if p==3 and d<2:continue
  j,l=NB[i][d]
  if l>=0:
   q=b[j]
   if q and (q<=2)!=(s==0) and b[l]==0:
    f=1;b[j]=0;b[i]=0;b[l]=p
    if(p==1 and l>=28)or(p==3 and l<4):out.append(path+[l])
    else:cap(b,s,l,p,path+[l],out)
    b[j]=q;b[i]=p;b[l]=0
 if not f and len(path)>1:out.append(path)
def gen(b,s):
 cp=[]
 for i,p in enumerate(b):
  if p and(p<=2)==(s==0):cap(b,s,i,p,[i],cp)
 if cp:return cp
 mv=[]
 for i,p in enumerate(b):
  if p and(p<=2)==(s==0):
   for d in range(4):
    if p==1 and d>1:continue
    if p==3 and d<2:continue
    j,_=NB[i][d]
    if j>=0 and b[j]==0:mv.append([i,j])
 return mv
def do(b,m):
 p=b[m[0]];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:
   r=(R[a]+R[c])//2;f=(C[a]+C[c])//2;b[r*4+(f-r%2)//2]=0
 if p==1 and m[-1]>=28:p=2
 if p==3 and m[-1]<4:p=4
 b[m[-1]]=p
def ev(b):
 v=0
 for i,p in enumerate(b):
  if p==1:v+=100+PM[i]
  elif p==2:v+=280+PK[i]
  elif p==3:v-=100+PM[31-i]
  elif p==4:v-=280+PK[31-i]
 return v
def cv(b,m):
 v=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:
   r=(R[a]+R[c])//2;f=(C[a]+C[c])//2
   q=b[r*4+(f-r%2)//2];v+=100 if q%2 else 280
 if(b[m[0]]==1 and m[-1]>=28)or(b[m[0]]==3 and m[-1]<4):v+=60
 return v
def qs(b,s,a,be,pl):
 global NN
 NN+=1
 if NN>BUD:raise A
 ms=gen(b,s)
 if not ms:return -9999+pl
 st=ev(b)if s==0 else -ev(b)
 if st>a:a=st
 if a>=be:return a
 if abs(R[ms[0][1]]-R[ms[0][0]])!=2:return st
 for m in ms:
  b2=b[:];do(b2,m)
  v=-qs(b2,1-s,-be,-a,pl+1)
  if v>a:a=v
  if a>=be:return a
 return a
def sr(b,s,d,a,be,pl):
 global NN
 NN+=1
 if NN>BUD:raise A
 ms=gen(b,s)
 if not ms:return -9999+pl
 if d<=0:return qs(b,s,a,be,pl)
 k=(bytes(b),s);e=TT.get(k);tm=e[3]if e else None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  if e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
 ao=a;bo=be;bm=None;best=-10**9
 ms.sort(key=lambda m:(m==tm,m==KL[pl],cv(b,m),HS[m[0]*32+m[-1]]),reverse=True)
 for m in ms:
  b2=b[:];do(b2,m)
  v=-sr(b2,1-s,d-1,-be,-a,pl+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:
   KL[pl]=m
   HS[m[0]*32+m[-1]]+=d*d
   break
 if len(TT)>300000:TT.clear()
 TT[k]=(d,best,2 if best<=ao else 1 if best>=bo else 0,bm)
 return best
def root(b,s,d):
 ms=gen(b,s)
 e=TT.get((bytes(b),s));tm=e[3]if e else None
 ms.sort(key=lambda m:(m==tm,cv(b,m),HS[m[0]*32+m[-1]]),reverse=True)
 best=-10**9;bm=ms[0];a=-10**9
 for m in ms:
  b2=b[:];do(b2,m)
  v=-sr(b2,1-s,d-1,-10**9,-a,1)
  if v>best:best=v;bm=m
  if v>a:a=v
 return best,bm
def choose(b,s):
 global NN
 ms=gen(b,s)
 if len(ms)==1:return ms[0]
 NN=0;best=ms[0]
 try:
  for d in range(1,40):
   _,best=root(b,s,d)
 except A:pass
 return best
def post(p,body):
 q=u.Request(E+p,json.dumps(body).encode(),{"content-type":"application/json"})
 try:
  with u.urlopen(q)as r:return json.load(r)
 except Exception as x:sys.exit(p,x)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=[0]*32
  for i,ch in enumerate(t[0]):b[i]="bBwW".find(ch)+1
  s=0 if t[1]=='b' else 1
  m=choose(b,s);ms="".join(NM[x] for x in m)
  if ms not in g["legal_moves"]:ms=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":ms})
 print("game",g['game'],g['outcome'],g['reason'],file=sys.stderr)
print("done",g['wins'],g['draws'],g['losses'],file=sys.stderr)
