import json as J,os,sys,urllib.request as Q
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
D=((1,1),(1,-1),(-1,1),(-1,-1))
NM=[];N=[];S=[];MI=[-1]*1024
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);NM.append(F[f]+str(r+1));ns=[];ss=[]
 for dr,df in D:
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:
   m=a*4+(b-a%2)//2;ss.append(m);c,e=r+2*dr,f+2*df
   if 0<=c<8 and 0<=e<8:l=c*4+(e-c%2)//2;ns.append((m,l));MI[s*32+l]=m
   else:ns.append((m,-1))
  else:ss.append(-1);ns.append((-1,-1))
 N.append(ns);S.append(ss)
C=(0,1,2,3,3,2,1,0)
T=[0]*160
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 T[32+s]=100+7*r+C[f]+(6 if r==0 else 0)
 T[64+s]=300+2*C[f]+2*C[r]
for s in range(32):T[96+s]=T[32+31-s];T[128+s]=T[64+31-s]
SG=(0,1,1,-1,-1)
cp=lambda m:abs((m[1]>>2)-(m[0]>>2))==2
def jp(b,sd,s,pa,out):
 p=b[s];ds=(0,1) if p==1 else (2,3) if p==3 else (0,1,2,3);mv=0
 for d in ds:
  m,l=N[s][d]
  if m>=0 and l>=0 and b[m] and b[m]//3!=sd and b[l]==0:
   q=b[m];b[m]=0;b[s]=0;b[l]=p;mv=1
   if (p==1 and l>27) or (p==3 and l<4):out.append(pa+[l])
   else:jp(b,sd,l,pa+[l],out)
   b[l]=0;b[s]=p;b[m]=q
 if not mv and len(pa)>1:out.append(pa)
def gn(b,sd):
 c=[]
 for s,p in enumerate(b):
  if p and p//3==sd:jp(b,sd,s,[s],c)
 if c:return c
 m=[]
 for s,p in enumerate(b):
  if p and p//3==sd:
   ds=(0,1) if p==1 else (2,3) if p==3 else (0,1,2,3)
   for d in ds:
    t=S[s][d]
    if t>=0 and b[t]==0:m.append([s,t])
 return m
def ev(b,sd):
 t=0
 for s,p in enumerate(b):
  if p:t+=SG[p]*T[p*32+s]
 return t if sd==0 else -t
def ap(b,pa):
 o=b[pa[0]];p=o;cs=[]
 for a,bb in zip(pa,pa[1:]):
  if abs((bb>>2)-(a>>2))==2:
   m=MI[a*32+bb];cs.append((m,b[m]));b[m]=0
 b[pa[0]]=0;q=pa[-1]
 if (p==1 and q>27) or (p==3 and q<4):p+=1
 b[q]=p
 return o,cs
def un(b,pa,cs,o):
 b[pa[0]]=o;b[pa[-1]]=0
 for m,v in cs:b[m]=v
BG=Exception
NN=0;NB=25000;TT={}
def qs(b,sd,a,be,pl,nc,ps,qd):
 global NN
 NN+=1
 if NN>NB:raise BG
 mv=gn(b,sd)
 if ps>=400:return -100000+pl if not mv else 0
 if nc>=40:return 0
 if not mv:return -100000+pl
 st=ev(b,sd)
 if st>=be:return be
 if st>a:a=st
 if qd<=0 or not cp(mv[0]):return a
 mv.sort(key=len,reverse=True)
 for m in mv:
  o,cs=ap(b,m);v=-qs(b,1-sd,-be,-a,pl+1,0,ps+1,qd-1);un(b,m,cs,o)
  if v>=be:return be
  if v>a:a=v
 return a
def sr(b,sd,d,a,be,pl,nc,ps):
 global NN
 NN+=1
 if NN>NB:raise BG
 mv=gn(b,sd)
 if ps>=400:return -100000+pl if not mv else 0
 if nc>=40:return 0
 if not mv:return -100000+pl
 if d<=0:return qs(b,sd,a,be,pl,nc,ps,8)
 ao=a;bo=be;z=(bytes(b),sd);e=TT.get(z);bm=None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
  bm=e[3]
 best=-1000000
 mv.sort(key=lambda m:(m==bm,len(m),1 if (m[-1]>>2)==7-sd*7 else 0),reverse=True)
 for m in mv:
  o,cs=ap(b,m);v=-sr(b,1-sd,d-1,-be,-a,pl+1,0 if cp(m) else nc+1,ps+1);un(b,m,cs,o)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:break
 if len(TT)>200000:TT.clear()
 TT[z]=(d,best,1 if best>=bo else 2 if best<=ao else 0,bm)
 return best
def best(b,sd,nc,ps):
 global NN
 mv=gn(b,sd)
 if len(mv)==1:return mv[0]
 bm=mv[0];NN=0;s0=bytes(b)
 for d in range(2,11):
  try:
   a=-1000000
   mv.sort(key=lambda m:m==bm,reverse=True)
   for m in mv:
    o,cs=ap(b,m);v=-sr(b,1-sd,d-1,-1000000,-a,1,0 if cp(m) else nc+1,ps+1);un(b,m,cs,o)
    if v>a:a=v;bm=m
  except BG:b[:]=s0;break
 return bm
def rq(p,bo):
 r=Q.Request(E+p,data=J.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with Q.urlopen(r) as s:return J.load(s)
 except Q.HTTPError:return {"status":"err"}
while True:
 g=rq("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  pp=g["position"].split();b=bytearray('.bBwW'.index(c) for c in pp[0]);sd=0 if pp[1]=='b' else 1
  m=best(b,sd,int(pp[2]),g["plies"])
  h=rq("/move",{"game":g["game"],"move":''.join(NM[s] for s in m)})
  if h.get("status")=="err":
   h=rq("/move",{"game":g["game"],"move":g["legal_moves"][0]})
   if h.get("status")=="err":h=rq("/resign",{"game":g["game"]})
  g=h
