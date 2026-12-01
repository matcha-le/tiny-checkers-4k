import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
R=[i//4 for i in range(32)]
C=[(i%4)*2+i//4%2 for i in range(32)]
NM=["abcdefgh"[C[i]]+str(R[i]+1)for i in range(32)]
def O(r,f):return 0<=r<8 and 0<=f<8 and f%2==r%2
def nb(i,dr,df):
 r,f=R[i]+dr,C[i]+df
 if O(r,f):
  j=r*4+(f-r%2)//2;r+=dr;f+=df
  return(j,r*4+(f-r%2)//2)if O(r,f)else(j,-1)
 return -1,-1
NB=[[nb(i,dr,df)for dr,df in((1,1),(1,-1),(-1,1),(-1,-1))]for i in range(32)]
PM=[(0,4,8,13,19,26,36,0)[R[i]]+(6 if R[i]==0 else 0)for i in range(32)]
PK=[6-2*max(abs(C[i]-3.5),abs(R[i]-3.5))for i in range(32)]
def md(a,c):
 r=(R[a]+R[c])//2;f=(C[a]+C[c])//2;return r*4+(f-r%2)//2
TT={};KL=[0]*64;HS=[0]*1024;NN=0;BUD=45000
class A(Exception):pass
def cap(b,s,i,p,path,out):
 f=0
 for d in range(4):
  if p==1 and d>1 or p==3 and d<2:continue
  j,l=NB[i][d]
  if l>=0:
   q=b[j]
   if q and(q<=2)!=(s==0) and b[l]==0:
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
    if p==1 and d>1 or p==3 and d<2:continue
    j,_=NB[i][d]
    if j>=0 and b[j]==0:mv.append([i,j])
 return mv
def do(b,m):
 p=b[m[0]];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:b[md(a,c)]=0
 if p==1 and m[-1]>=28 or p==3 and m[-1]<4:p+=1
 b[m[-1]]=p
def ev(b):
 v=0;c=0
 for i,p in enumerate(b):
  if p:
   c+=1;v+=[0,100+PM[i],300+PK[i],-100-PM[31-i],-300-PK[31-i]][p]
 return v+v*(24-c)//24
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
 q=abs(R[ms[0][1]]-R[ms[0][0]])!=2
 if q:st+=2*len(ms)
 if st>a:a=st
 if a>=be:return a
 if q:return st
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
 k=(bytes(b),s,n);e=TT.get(k);tm=e[3]if e else None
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
  w=d-1 if c or j<4 or d<4 else d-2
  v=-sr(b2,1-s,w,-be,-a,pl+1,0 if c else n+1)
  if w<d-1 and v>a:v=-sr(b2,1-s,d-1,-be,-a,pl+1,0 if c else n+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:
   KL[pl]=m
   HS[m[0]*32+m[-1]]+=d*d
   break
 if len(TT)>300000:TT.clear()
 TT[k]=(d,best,2 if best<=ao else 1 if best>=bo else 0,bm)
 return best
def root(b,s,d,n):
 ms=gen(b,s)
 e=TT.get((bytes(b),s,n));tm=e[3]if e else None
 ms.sort(key=lambda m:(m==tm,cv(b,m),HS[m[0]*32+m[-1]]),reverse=True)
 best=-10**9;bm=ms[0];a=-10**9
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
  t=g["position"].split();b=[0]*32
  for i,ch in enumerate(t[0]):b[i]="bBwW".find(ch)+1
  s=0 if t[1]=='b' else 1
  m=choose(b,s,int(t[2]));ms="".join(NM[x] for x in m)
  if ms not in g["legal_moves"]:ms=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":ms})
