import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
T=range(32)
R=[i//4 for i in T]
C=[(i%4)*2+i//4%2 for i in T]
NM=[chr(97+C[i])+str(R[i]+1)for i in T]
def nb(i,dr,df):
 r,f=R[i]+dr,C[i]+df
 if-1<r<8 and-1<f<8:
  j=r*4+(f-r%2)//2;r+=dr;f+=df
  return j,r*4+(f-r%2)//2 if-1<r<8 and-1<f<8 else-1
 return -1,-1
NB=[[nb(i,dr,df)for dr,df in((1,1),(1,-1),(-1,1),(-1,-1))]for i in T]
DS=((0,1),)*2+((0,1,2,3),(2,3),(0,1,2,3))
CP=[[[x for d in DS[p]if(x:=NB[i][d])[1]>=0]for p in range(5)]for i in T]
PM=[(0,4,8,13,19,30,48,0)[R[i]]+(R[i]<1)*16+(1<C[i]<6)*3 for i in T]
PK=[12-4*max(abs(C[i]-3.5),abs(R[i]-3.5))for i in T]
VT=[[0]*32,[100+x for x in PM],[315+x for x in PK],[-100-x for x in PM[::-1]],[-315-x for x in PK[::-1]]]
def md(a,c):return(R[a]+R[c])//2*4+((C[a]+C[c])//2-(R[a]+R[c])//2%2)//2
def pg(p,l):return p==1 and l>=28 or p==3 and l<4
def cq(m):return abs(R[m[1]]-R[m[0]])==2
TT={};NN=0;BUD=11000
class A(Exception):pass
def cap(b,s,i,p,path,out):
 f=0
 for j,l in CP[i][p]:
  q=b[j]
  if q and(q<3)==s and b[l]==0:
   f=1;b[j]=0;b[i]=0;b[l]=p
   if pg(p,l):out.append(path+[l])
   else:cap(b,s,l,p,path+[l],out)
   b[j]=q;b[i]=p;b[l]=0
 if not f and len(path)>1:out.append(path)
def gen(b,s):
 cp=[];mv=[]
 for i,p in enumerate(b):
  if p and(p<3)==(s==0):
   cap(b,s,i,p,[i],cp)
   mv+=[[i,j]for d in DS[p]if(j:=NB[i][d][0])>-1 and b[j]<1]
 return cp or mv
def do(b,m):
 p=b[m[0]];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if cq([a,c]):b[md(a,c)]=0
 if pg(p,m[-1]):p+=1
 b[m[-1]]=p
def ev(b):
 v=c=kc=mb=0;bp=[];wp=[];bk=[];wk=[]
 for i,p in enumerate(b):
  if p:
   c+=1;v+=VT[p][i];sg=1 if p<3 else-1
   if p%2<1:kc+=sg*PK[i]
   mb+=sg*sum(b[j]<1 for d in DS[p]if(j:=NB[i][d][0])>-1)
   bp.append(i)if p<3 else wp.append(i)
   bk.append(i)if p==2 else wk.append(i)if p==4 else 0
 e=24-c;v+=v*e//24+kc*e//12+2*mb
 if c<13 and v>0 and bk:v-=5*min(max(abs(R[k]-R[j]),abs(C[k]-C[j]))for k in bk for j in wp)
 if c<13 and v<0 and wk:v+=5*min(max(abs(R[k]-R[j]),abs(C[k]-C[j]))for k in wk for j in bp)
 return v
def cv(b,m):
 v=0
 for a,c in zip(m,m[1:]):
  if cq([a,c]):
   v+=100 if b[md(a,c)]%2 else 300
 if pg(b[m[0]],m[-1]):v+=60
 return v
def so(b,ms,tm):ms.sort(key=lambda m:(m==tm,cv(b,m)),reverse=True)
def qs(b,s,a,be,pl,n):
 global NN
 NN+=1
 if NN>BUD:raise A
 ms=gen(b,s)
 if not ms:return -9999+pl
 st=ev(b)*(1-2*s)
 if not cq(ms[0]):return st+len(ms)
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
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 ao=a;bm=None;best=-1e9
 so(b,ms,tm)
 for j,m in enumerate(ms):
  b2=b[:];do(b2,m)
  c=cq(m);nn=0 if c else n+1
  w=d if pg(b[m[0]],m[-1])else d-1 if c or j<4 or d<4 else d-2
  v=-sr(b2,1-s,w,-be,-a,pl+1,nn)
  if w<d-1 and v>a:v=-sr(b2,1-s,d-1,-be,-a,pl+1,nn)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:break
 if len(TT)>3e5:TT.clear()
 TT[k]=(d,best,(best<=ao)*2+(best>=be),bm)
 return best
def root(b,s,d,n):
 ms=gen(b,s);e=TT.get((bytes(b),s));tm=e[3]if e else None
 so(b,ms,tm)
 a=best=-1e9;bm=ms[0]
 for m in ms:
  b2=b[:];do(b2,m)
  v=-sr(b2,1-s,d-1,-1e9,-a,1,0 if cq(m) else n+1)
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
   best=root(b,s,d,n)[1]
 except A:pass
 return best
def post(p,body):
 with u.urlopen(u.Request(E+p,json.dumps(body).encode(),{"content-type":"application/json"}))as r:return json.load(r)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=["bBwW".find(ch)+1 for ch in t[0]]
  s=t[1]>'b';m=choose(b,s,int(t[2]));ms="".join(NM[x]for x in m)
  if ms not in g["legal_moves"]:ms=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":ms})
