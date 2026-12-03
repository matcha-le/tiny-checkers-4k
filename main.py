import json,os,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL");T=range(32);R=[i>>2 for i in T];C=[i%4*2+R[i]%2 for i in T]
q=lambda r,f:r*4+(f-r%2)//2 if-1<r<8 and-1<f<8 else-1
def nb(i,a,b):
 r,f=R[i]+a,C[i]+b
 return q(r,f),q(r+a,f+b)
NB=[[nb(i,a,b)for a in(1,-1)for b in(1,-1)]for i in T]
DS=((),(0,1),(0,1,2,3),(2,3),(0,1,2,3))
JP=[[[NB[i][d]for d in DS[p]if NB[i][d][1]>=0]for p in T[:5]]for i in T]
PM=[R[i]*(R[i]+3)//3+(1<R[i]<6)*(1<C[i]<6)*3+(i<4)*(0,8,4,8)[i%4]-(C[i]%7==0)for i in T]
PK=[3*(min(C[i],7-C[i])+min(R[i],7-R[i]))-6 for i in T]
VT=[[100+x for x in PM],[150+x for x in PK],[-100-PM[31-i]for i in T],[-150-PK[i]for i in T]]
MV=(0,100,150,-100,-150);M=2**64-1;x=1;I=10**9
Z=[[(x:=x^x<<13&M,x:=x^x>>7,x:=x^x<<17&M)[2]for i in T]for _ in T[:5]];ZS=x
B=[0]*32;H=V=MT=PC=0;TT={};HS=[0]*1024;NN=0;BUD=55e3;CT=[0]*3
class A(Exception):0
cr=lambda p,l:p%2 and(l>=28 if p<2 else l<4)
ic=lambda m:abs(m[1]-m[0])>5
def adj(p,i,g):
 global H,V,MT;H^=Z[p][i];V+=g*VT[p-1][i];MT+=g*MV[p]
def cap(s,i,path,out):
 b=B;p=b[i];f=0
 for j,l in JP[i][p]:
  q=b[j]
  if q and(q<3)==s and b[l]==0:
   f=1;b[j]=0;b[i]=0;b[l]=p
   if cr(p,l):out.append(path+[l])
   else:cap(s,l,path+[l],out)
   b[j]=q;b[i]=p;b[l]=0
 if not f and len(path)>1:out.append(path)
def gen(s):
 b=B;own=[i for i,p in enumerate(b)if p and(p<3)!=s];cp=[]
 for i in own:cap(s,i,[i],cp)
 if cp:return cp
 return[[i,j]for i in own for d in DS[b[i]]if(j:=NB[i][d][0])>=0 and b[j]==0]
def do(m):
 global PC
 b=B;p=b[m[0]];caps=[];b[m[0]]=0;adj(p,m[0],-1)
 for a,c in zip(m,m[1:]):
  if abs(c-a)>5:
   j=(a+c)//2+R[a]%2;q=b[j];caps.append((j,q));b[j]=0;adj(q,j,-1);PC-=1
 np=p+cr(p,m[-1])
 b[m[-1]]=np;adj(np,m[-1],1)
 return caps,p,np
def undo(m,u):
 global PC
 b=B;caps,p,np=u;b[m[-1]]=0;adj(np,m[-1],-1)
 for j,q in caps:b[j]=q;adj(q,j,1);PC+=1
 b[m[0]]=p;adj(p,m[0],1)
def cv(m):
 b=B;v=0
 for a,c in zip(m,m[1:]):
  if abs(c-a)>5:v+=abs(MV[b[(a+c)//2+R[a]%2]])
 p=b[m[0]];return v+35*cr(p,m[-1])
od=lambda ms,tm:ms.sort(key=lambda m:(m==tm,cv(m),HS[m[0]*32+m[-1]]),reverse=True)
def qs(s,a,be,pl):
 global NN;NN+=1
 if NN>BD:raise A
 ms=gen(s)
 if not ms:return -9999+pl
 ms.sort(key=cv,reverse=True)
 if not ic(ms[0]):return(V+MT*(24-PC)//64)*(1-2*s)+3*len(ms)
 for m in ms:
  u=do(m);v=-qs(1-s,-be,-a,pl+1);undo(m,u)
  if v>a:a=v
  if a>=be:return a
 return a
def sr(s,d,a,be,pl,n):
 global NN;NN+=1
 if NN>BD:raise A
 if n>=40:return 0
 if d<=0:return qs(s,a,be,pl)
 k=H^n*2654435761^ZS*s;e=TT.get(k);tm=e and e[3]
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  if e[2]==2:be=min(be,e[1])
  if a>=be:return e[1]
 ms=gen(s)
 if not ms:return -9999+pl
 ao=a;best=-I;od(ms,tm)
 for j,m in enumerate(ms):
  c=ic(m);nn=0 if c else n+1;p=B[m[0]]
  w=d if cr(p,m[-1])or len(ms)<2 or(c and d<3) else d-1 if c or j<4 or d<4 else d-2
  u=do(m)
  if j==0:v=-sr(1-s,w,-be,-a,pl+1,nn)
  else:
   v=-sr(1-s,w,-a-1,-a,pl+1,nn)
   if v>a and(v<be or w<d-1):v=-sr(1-s,d-1,-be,-a,pl+1,nn)
  undo(m,u)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:HS[m[0]*32+m[-1]]+=d*d;break
 len(TT)>4e5 and TT.clear()
 TT[k]=(d,best,(best<=ao)*2+(best>=be),bm)
 return best
def choose(b,s,n):
 global B,H,V,MT,PC,NN,BD
 B=b[:];H=V=MT=PC=NN=0;CT[1]+=1
 for i,p in enumerate(B):
  if p:adj(p,i,1);PC+=1
 ms=gen(s)
 if len(ms)<2:return ms[0]
 BD=max(6e3,min(BUD,(34e6-CT[2])//max(1200-CT[0]*48-CT[1],6)))
 best=ms[0];k0=H^n*2654435761^ZS*s
 try:
  for d in T:
   od(ms,TT.get(k0,(0,)*4)[3])
   a=-I;b2=best
   for m in ms:
    u=do(m);v=-sr(1-s,d-1,-I,-a,1,0 if ic(m) else n+1);undo(m,u)
    if v>a:a=v;b2=m
   best=b2
 except A:pass
 CT[2]+=NN
 return best
post=lambda p,b:json.load(u.urlopen(u.Request(E+p,json.dumps(b).encode(),{"content-type":"application/json"})))
while True:
 g=post("/game",{});CT[0]+=1;CT[1]=0
 if g["status"]=="done":break
 while g["status"]=="your_move":
  p,s,n=g["position"].split()
  m=choose([1+"bBwW".find(ch)for ch in p],s!='b',int(n))
  ms="".join("abcdefgh"[C[x]]+str(R[x]+1)for x in m);L=g["legal_moves"]
  g=post("/move",{"game":g["game"],"move":ms*(ms in L)or L[0]})
