import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
T=range(32)
R=[i//4 for i in T]
C=[(i%4)*2+i//4%2 for i in T]
NM=["abcdefgh"[C[i]]+str(R[i]+1)for i in T]
def nb(i,dr,df):
 r,f=R[i]+dr,C[i]+df
 if 0<=r<8 and 0<=f<8:
  j=r*4+(f-r%2)//2;r+=dr;f+=df
  return j,r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 else-1
 return -1,-1
NB=[[nb(i,dr,df)for dr,df in((1,1),(1,-1),(-1,1),(-1,-1))]for i in T]
DS=((0,1),(0,1),(0,1,2,3),(2,3),(0,1,2,3))
CP=[[[NB[i][d]for d in DS[p]if NB[i][d][1]>=0]for p in range(5)]for i in T]
PM=[(0,4,8,13,19,30,48,0)[R[i]]+(9 if R[i]==0 else 0)+(C[i]in(2,3,4,5))*3 for i in T]
PK=[12-4*max(abs(C[i]-3.5),abs(R[i]-3.5))for i in T]
VT=[[0]*32,[100+x for x in PM],[300+x for x in PK],[-100-PM[31-i]for i in T],[-300-PK[31-i]for i in T]]
def md(a,c):
 r=(R[a]+R[c])//2;f=(C[a]+C[c])//2;return r*4+(f-r%2)//2
TT={};KL=[0]*64;HS=[0]*1024;NN=0;BUD=20000
class A(Exception):pass
def cap(b,s,i,p,path,out):
 f=0
 for j,l in CP[i][p]:
  q=b[j]
  if q and(q<3)==s and b[l]==0:
   f=1;b[j]=0;b[i]=0;b[l]=p
   if(p==1 and l>=28)or(p==3 and l<4):out.append(path+[l])
   else:cap(b,s,l,p,path+[l],out)
   b[j]=q;b[i]=p;b[l]=0
 if not f and len(path)>1:out.append(path)
def gen(b,s):
 cp=[];mv=[]
 for i,p in enumerate(b):
  if p and(p<3)==(s==0):
   cap(b,s,i,p,[i],cp)
   for d in DS[p]:
    j=NB[i][d][0]
    if j>=0 and b[j]==0:mv.append([i,j])
 return cp or mv
def do(b,m):
 p=b[m[0]];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:b[md(a,c)]=0
 if p==1 and m[-1]>=28 or p==3 and m[-1]<4:p+=1
 b[m[-1]]=p
def ev(b):
 v=c=kc=0
 for i,p in enumerate(b):
  if p:c+=1;v+=VT[p][i];kc+=PK[i]if p==2 else-PK[i]if p==4 else 0
 e=24-c
 return v+v*e//24+kc*e//12
def cv(b,m):
 v=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:
   q=b[md(a,c)];v+=100 if q%2 else 300
 if(b[m[0]]==1 and m[-1]>=28)or(b[m[0]]==3 and m[-1]<4):v+=60
 return v
def qs(b,s,a,be,pl,n):
 global NN
 NN+=1
 if NN>BUD:raise A
 ms=gen(b,s)
 if not ms:return -9999+pl
 st=ev(b)*(1-2*s)
 if abs(R[ms[0][1]]-R[ms[0][0]])!=2:return st+3*len(ms)
 for m in ms:
  b2=b[:];do(b2,m)
  v=-qs(b2,1-s,-be,-a,pl+1,0)
  if v>a:a=v
  if a>=be:return a
 return a
def sr(b,s,d,a,be,pl,n):
 global NN
 NN+=1
 if NN>BUD:raise A
 if n>=40:return 0
 ms=gen(b,s)
 if not ms:return -9999+pl
 if d<=0:return qs(b,s,a,be,pl,n)
 k=(bytes(b),s);e=TT.get(k);tm=e[3]if e else None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  if e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
 ao=a;bo=be;bm=None;best=-10**9
 ms.sort(key=lambda m:(m==tm,m==KL[pl],cv(b,m),HS[m[0]*32+m[-1]]),reverse=True)
 for j,m in enumerate(ms):
  b2=b[:];do(b2,m)
  c=abs(R[m[1]]-R[m[0]])==2
  nn=0 if c else n+1
  pr=(b[m[0]]==1 and m[-1]>=28)or(b[m[0]]==3 and m[-1]<4)
  w=d if pr else d-1 if c or j<4 or d<4 else d-2
  if j==0:v=-sr(b2,1-s,w,-be,-a,pl+1,nn)
  else:
   v=-sr(b2,1-s,w,-a-1,-a,pl+1,nn)
   if v>a and v<be:v=-sr(b2,1-s,d-1,-be,-a,pl+1,nn)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:
   KL[pl]=m
   HS[m[0]*32+m[-1]]+=d*d
   break
 if len(TT)>3e5:TT.clear()
 TT[k]=(d,best,2 if best<=ao else 1 if best>=bo else 0,bm)
 return best
def root(b,s,d,n):
 ms=gen(b,s)
 e=TT.get((bytes(b),s));tm=e[3]if e else None
 ms.sort(key=lambda m:(m==tm,cv(b,m),HS[m[0]*32+m[-1]]),reverse=True)
 a=best=-10**9;bm=ms[0]
 for m in ms:
  b2=b[:];do(b2,m)
  v=-sr(b2,1-s,d-1,-10**9,-a,1,0 if abs(R[m[1]]-R[m[0]])==2 else n+1)
  if v>best:best=v;bm=m
  if v>a:a=v
 return best,bm
def choose(b,s,n):
 global NN
 ms=gen(b,s)
 if len(ms)==1:return ms[0]
 NN=0;best=ms[0]
 try:
  for d in range(1,40):
   _,best=root(b,s,d,n)
 except A:pass
 return best
def post(p,body):
 with u.urlopen(u.Request(E+p,json.dumps(body).encode(),{"content-type":"application/json"}))as r:return json.load(r)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=["bBwW".find(ch)+1 for ch in t[0]]
  s=t[1]!='b'
  m=choose(b,s,int(t[2]));ms="".join(NM[x]for x in m)
  L=g["legal_moves"]
  if ms not in L:ms=L[0]
  g=post("/move",{"game":g["game"],"move":ms})
