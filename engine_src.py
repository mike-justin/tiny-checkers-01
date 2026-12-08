import os,json,time,urllib.request as R
U=""
N=[0];EL=[0.0];DL=[0.0];LM=[40000];TT={}
def sq(n):
 f=ord(n[0])-97;r=int(n[1])-1
 return r*4+(f//2 if r%2==0 else (f-1)//2)
NB=[];ST=[]
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1);a=[];b=[]
 for d in range(4):
  dr=-1 if d<2 else 1;df=-1 if d%2==0 else 1;r2=r+dr;f2=f+df
  if 0<=r2<8 and 0<=f2<8:
   j=r2*4+(f2//2 if r2%2==0 else (f2-1)//2);b.append((d,j))
   r3=r+2*dr;f3=f+2*df
   if 0<=r3<8 and 0<=f3<8:
    k=r3*4+(f3//2 if r3%2==0 else (f3-1)//2);a.append((d,j,k))
 NB.append(a);ST.append(b)
def jm(b,i,ds,pt):
 r=[]
 for d,j,k in NB[i]:
  if d in ds and b[k]==0 and b[j] and (b[j]<3)!=(b[i]<3):
   v=b[i];w=b[j];b[j]=0;b[i]=0;b[k]=v
   kr=(v==1 and k//4==7) or (v==3 and k//4==0)
   if kr:r.append(pt+[k])
   else:
    x=jm(b,k,ds,pt+[k]);r+=x if x else [pt+[k]]
   b[i]=v;b[j]=w;b[k]=0
 return r
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p and (p<3)==(s==0):
   ds=(0,1,2,3) if p in(2,4) else((2,3) if s==0 else(0,1))
   c+=jm(b,i,ds,[i])
 if c:return c
 q=[]
 for i,p in enumerate(b):
  if p and (p<3)==(s==0):
   ds=(0,1,2,3) if p in(2,4) else((2,3) if s==0 else(0,1))
   for d,j in ST[i]:
    if d in ds and b[j]==0:q.append((i,j))
 return q
def domv(b,mv):
 p=b[mv[0]];b[mv[0]]=0;cp=[]
 for a,c in zip(mv,mv[1:]):
  for d,j,k in NB[a]:
   if k==c:cp.append((j,b[j]));b[j]=0;break
 b[mv[-1]]=p
 if p==1 and mv[-1]//4==7:b[mv[-1]]=2
 if p==3 and mv[-1]//4==0:b[mv[-1]]=4
 return p,cp
def undmv(b,mv,p,cp):
 b[mv[0]]=p;b[mv[-1]]=0
 for j,w in cp:b[j]=w
def ev(b):
 v=0
 for i,p in enumerate(b):
  if p==1:v+=100+(i//4)*7
  elif p==2:v+=190
  elif p==3:v-=100+(7-i//4)*7
  elif p==4:v-=190
 return v
class TO(Exception):pass
def qs(b,s,a,be):
 N[0]+=1
 if N[0]>LM[0] or (N[0]&1023)==0 and time.time()>DL[0]:raise TO
 st=ev(b) if s==0 else -ev(b)
 if st>=be:return be
 if a<st:a=st
 ms=gen(b,s)
 if not ms:return -10000
 if len(ms[0])==2:return a
 for mv in ms:
  p,cp=domv(b,mv);x=-qs(b,1-s,-be,-a);undmv(b,mv,p,cp)
  if x>=be:return be
  if x>a:a=x
 return a
def sr(b,s,d,a,be):
 N[0]+=1
 if N[0]>LM[0] or (N[0]&1023)==0 and time.time()>DL[0]:raise TO
 if d<=0:return qs(b,s,a,be)
 k=(bytes(b),s);e=TT.get(k)
 if e and e[0]>=d:return e[1]
 ms=gen(b,s)
 if not ms:return -10000-d
 ms.sort(key=lambda m:-len(m))
 f=0;best=-99999
 for mv in ms:
  p,cp=domv(b,mv);x=-sr(b,1-s,d-1,-be,-a);undmv(b,mv,p,cp)
  if x>best:best=x
  if best>a:a=best
  if a>=be:f=1;break
 if not f:TT[k]=(d,best)
 return best
def _pick(pos,lm):
 if len(lm)==1:return lm[0]
 t0=time.time();b=[0]*32;mp={'b':1,'B':2,'w':3,'W':4}
 for i,ch in enumerate(pos[:32]):
  if ch!='.':b[i]=mp[ch]
 s=0 if pos[33]=='b' else 1
 ms=[]
 for m in lm:
  ms.append((m,[sq(m[k:k+2]) for k in range(0,len(m),2)]))
 ms.sort(key=lambda x:-len(x[1]))
 rem=360-EL[0];DL[0]=t0+max(.3,min(2.,rem/250))
 pc=sum(1 for x in b if x)
 md=9 if pc<=10 else 8
 best=ms[0][0]
 for d in range(4,md+1):
  N[0]=0
  try:
   a=-99999;bb=None
   for m,pt in ms:
    p,cp=domv(b,pt);x=-sr(b,1-s,d-1,-99999,-a);undmv(b,pt,p,cp)
    if x>a:a=x;bb=m
   if bb:best=bb
  except TO:break
  if time.time()>DL[0]:break
 EL[0]+=time.time()-t0
 return best
def pick(pos,lm):
 try:return _pick(pos,lm)
 except Exception:return lm[0]
