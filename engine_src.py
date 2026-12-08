import json,os,urllib.request as R
U=os.environ["MAKEFUN_ENV_URL"]
NM=[];XY=[]
for r in range(8):
 for k in range(4):
  f=k*2+r%2;NM.append("abcdefgh"[f]+str(r+1));XY.append((f,r))
def ix(x,y):return y*4+x//2 if 0<=x<8 and 0<=y<8 and (x+y)%2==0 else -1
DR=[(1,1),(-1,1),(1,-1),(-1,-1)];NB={}
for p,ds in (("b",DR[:2]),("w",DR[2:]),("B",DR),("W",DR)):
 NB[p]=[[(j,ix(x+2*dx,y+2*dy)) for dx,dy in ds if (j:=ix(x+dx,y+dy))>=0] for x,y in XY]
MID={}
for i in range(32):
 for j,k in NB["B"][i]:
  if k>=0:MID[i,k]=j
PB=[];PK=[]
for x,y in XY:
 c=6-abs(2*x-7)//2-abs(2*y-7)//2
 PB.append(y*7+c+(4 if y==0 else 0)+(14 if y>=6 else 7 if y==5 else 0));PK.append(c*2)
PW=[PB[(7-y)*4+(7-x)//2] for x,y in XY]
def caps(bd,i,path,out):
 p=bd[i];s=p.lower()
 for j,k in NB[p][i]:
  if k<0:continue
  q=bd[j]
  if q=="." or q.lower()==s or bd[k]!=".":continue
  nb=list(bd);nb[i]=".";nb[j]="."
  cr=(p=="b" and k>27)or(p=="w" and k<4)
  nb[k]=p.upper() if cr else p;np=path+(k,)
  if cr:out.append(np)
  else:
   n0=len(out);caps(nb,k,np,out)
   if len(out)==n0:out.append(np)
def gen(bd,s):
 out=[]
 for i,p in enumerate(bd):
  if p.lower()==s:caps(bd,i,(i,),out)
 if out:return out,1
 return [(i,j) for i,p in enumerate(bd) if p.lower()==s for j,k in NB[p][i] if bd[j]=="."],0
def apply(bd,m):
 nb=list(bd);p=nb[m[0]];nb[m[0]]="."
 for a,c in zip(m,m[1:]):
  if (md:=MID.get((a,c))) !=None:nb[md]="."
 if p=="b" and m[-1]>27:p="B"
 elif p=="w" and m[-1]<4:p="W"
 nb[m[-1]]=p
 return tuple(nb)
def ev(bd,s):
 t=0;n=24-bd.count(".")
 for i,p in enumerate(bd):
  if p==".":continue
  t+=(100+PB[i]) if p=="b" else -(100+PW[i]) if p=="w" else (250+PK[i]) if p=="B" else -(250+PK[i])
 if n<=10:t+=t//6
 return t if s=="b" else -t
N=[0];BUD=[0];TT={};KL={};HS={};INF=10**9
def order(bd,ms,ttm,ply=0):
 def sc(m):
  v=(90000 if m==ttm else 0)+(6000 if m in KL.get(ply,()) else 0)+HS.get((m[0],m[-1]),0)
  for a,c in zip(m,m[1:]):
   md=MID.get((a,c))
   if md !=None:v+=1000+(250 if bd[md].isupper() else 100)
  if (bd[m[0]]=="b" and m[-1]>27)or(bd[m[0]]=="w" and m[-1]<4):v+=800
  return -v
 return sorted(ms,key=sc)
def qs(bd,s,nc,a,b):
 N[0]+=1
 if N[0]>BUD[0]:raise EOFError
 if nc>=40:return 0
 ms,isc=gen(bd,s)
 if not ms:return -100000
 if not isc:return ev(bd,s)
 best=-INF
 for m in order(bd,ms,None):
  v=-qs(apply(bd,m),"bw"[s=="b"],0,-b,-a)
  if v>best:best=v
  if v>a:a=v
  if a>=b:break
 return best
def sr(bd,s,nc,d,a,b,ply):
 N[0]+=1
 if N[0]>BUD[0]:raise EOFError
 if nc>=40:return 0
 if d<=0:return qs(bd,s,nc,a,b)
 key=(bd,s,d,nc);ent=TT.get(key);ttm=None
 if ent:
  ttm=ent[1]
  if ent[0]>=d:
   if ent[2]==0:return ent[3]
   a,b=(max(a,ent[3]),b) if ent[2]==1 else (a,min(b,ent[3]))
   if a>=b:return ent[3]
 ms,isc=gen(bd,s)
 if not ms:return -100000+ply
 best=-INF;bm=ms[0];a0=a;nd=d if len(ms)==1 and ply<60 else d-1
 for i,m in enumerate(order(bd,ms,ttm,ply)):
  nb=apply(bd,m);ns="bw"[s=="b"];nn=0 if isc else nc+1
  if i==0:v=-sr(nb,ns,nn,nd,-b,-a,ply+1)
  else:
   rd=nd-1 if nd>1 and i>=3 and not isc else nd
   v=-sr(nb,ns,nn,rd,-a-1,-a,ply+1)
   if v>a and (rd<nd or v<b):v=-sr(nb,ns,nn,nd,-b,-a,ply+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=b:
   if not isc:
    kk=KL.setdefault(ply,[])
    if m not in kk:kk.insert(0,m);del kk[2:]
    HS[m[0],m[-1]]=min(5000,HS.get((m[0],m[-1]),0)+d*d)
   break
 TT[key]=(d,bm,0 if a0<best<b else (1 if best>=b else 2),best)
 return best
def pick(pos,legal):
 bd,s,nc=pos.split();bd=tuple(bd);nc=int(nc)
 ms,isc=gen(bd,s);by={"".join(NM[i] for i in m):m for m in ms}
 cand=[by[x] for x in legal if x in by]
 if len(cand)<2:return legal[0]
 BUD[0]=13000+bd.count(".")*600
 TT.clear();KL.clear();HS.clear();N[0]=0;bestm=cand[0]
 try:
  for d in range(1,16):
   bv=-INF;bm=cand[0];a=-INF
   for i,m in enumerate(order(bd,cand,bestm)):
    nb=apply(bd,m);ns="bw"[s=="b"];nn=0 if isc else nc+1
    if i==0:v=-sr(nb,ns,nn,d-1,-INF,-a,1)
    else:
     v=-sr(nb,ns,nn,d-1,-a-1,-a,1)
     if v>a:v=-sr(nb,ns,nn,d-1,-INF,-a,1)
    if v>bv:bv=v;bm=m
    if v>a:a=v
   bestm=bm
 except EOFError:pass
 return "".join(NM[i] for i in bestm)

def call(p,o):return json.load(R.urlopen(R.Request(U+p,data=json.dumps(o).encode(),headers={"content-type":"application/json"})))
g=call("/game",{})
while g["status"]!="done":
 while g["status"]=="your_move":g=call("/move",{"game":g["game"],"move":pick(g["position"],g["legal_moves"])})
 if g["status"]=="over":g=call("/game",{})
