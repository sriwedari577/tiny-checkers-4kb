import json as j,os,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL")
S=[r1*4+(f1>>1) if 0<=r1<8 and 0<=f1<8 else -1 for s in range(32) for r,f in[(s>>2,(s&3)*2+(s>>2&1))] for d in range(4) for r1 in[r+(1,1,-1,-1)[d]] for f1 in[f+(-1,1,-1,1)[d]]]
J=[S[S[i]*4+(i&3)] if S[i]+1 else -1 for i in range(128)]
P=[];Q=[]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);v=(0,2,4,7,11,16,24,0)[r]+(0,9,0,0,5,0,9,0)[f]*(r==0);P.append(v);Q.append(3*(min(f,7-f)+min(r,7-r))-6)
NC=[0];LM=[0];TT={};KL=[0]*64
A=Exception
Y=lambda a,b,c:not c and(b>27 if not a else b<4)
def G(B,W,K,sd):
 a,t=(B,W)[sd],(W,B)[sd];o=B|W;out=[];v2=[];p=a
 while p:
  l=p&-p;q=l.bit_length()-1;p^=l;g=K>>q&1;e=range(4) if g else range(2*sd,2*sd+2)
  for d in e:
   to=S[q*4+d]
   if to>=0 and not o>>to&1:v2.append(q|to<<5|(Y(sd,to,g)<<10))
  w=[(q,o&~l,t,0,g)]
  while w:
   c,o2,t2,c2,g2=w.pop();an=0
   for d in e:
    z=J[c*4+d]
    if z<0 or o2>>z&1:continue
    m=S[c*4+d]
    if not t2>>m&1:continue
    an=1;n=c2|1<<m
    if Y(sd,z,g2):out.append(q|z<<5|1<<10|n<<11)
    else:w.append((z,o2&~(1<<m),t2&~(1<<m),n,g2))
   if not an and c2:out.append(q|c<<5|c2<<11)
 return out or v2
def V(B,W,K,sd):
 s=0;mt=0;n=0;b=B|W
 while b:
  l=b&-b;q=l.bit_length()-1;b^=l;n+=1;g=K>>q&1;x=31-q;mv=160 if g else 100
  if B>>q&1:s+=mv+(Q[q] if g else P[q]);mt+=mv
  else:s-=mv+(Q[x] if g else P[x]);mt-=mv
 s+=mt*(24-n)//80
 return s if sd==0 else -s
def M(B,W,K,sd,mv):
 f=mv&31;to=mv>>5&31;cp=mv>>11
 if sd==0:B2=B^1<<f|1<<to;W2=W&~cp
 else:W2=W^1<<f|1<<to;B2=B&~cp
 K2=K&~cp&~(1<<f)
 if K>>f&1 or mv>>10&1:K2|=1<<to
 return B2,W2,K2
def N(B,W,K,sd,dp,al,be,pl,qu,gp):
 NC[0]+=1
 if LM[0] and NC[0]>LM[0]:raise A
 if qu>=40 or gp>=400:return 0
 v=G(B,W,K,sd)
 if not v:return pl-100000
 if dp<=0 and not v[0]>>11:return V(B,W,K,sd)
 k=(B,W,K,sd,qu);x=TT.get(k);tt=-1
 if x and x[1]>=dp:
  sc,_,fl,tt=x
  if fl==1 or fl==2 and sc>=be or fl==3 and sc<=al:return sc
 y=[]
 for m in v:
  c=m>>11
  if m==tt:s=6000000
  elif c:s=5000000+c.bit_count()*8+(m>>10&1)
  elif m>>10&1:s=4000000
  elif m==KL[pl]:s=3000000
  else:s=0
  y.append((-s,m))
 y.sort();a0=al;bm=v[0]
 for _,m in y:
  B2,W2,K2=M(B,W,K,sd,m);q=0 if m>>11 else qu+1
  sc=-N(B2,W2,K2,sd^1,dp-1,-be,-al,pl+1,q,gp+1)
  if sc>al:bm=m;al=sc
  if al>=be:
   if not m>>11 and not m>>10&1:KL[pl]=m
   break
 TT[k]=(al,dp,1+2*(al<=a0)+(al>=be),bm)
 return al
def C(B,W,K,sd,qu,gp,bd):
 v=G(B,W,K,sd)
 if len(v)==1:return v[0]
 o=v;h=v[0]
 for d in range(1,17):
  LM[0]=bd*(d>1);NC[0]=0;al=-1000000;y=[]
  try:
   for m in o:
    B2,W2,K2=M(B,W,K,sd,m);q=0 if m>>11 else qu+1
    sc=-N(B2,W2,K2,sd^1,d-1,-1000000,-al,1,q,gp+1);y.append((sc,m))
    if sc>al:al=sc
  except A:break
  y.sort(key=lambda x:-x[0]);o=[m for _,m in y];h=o[0]
 return h
def R(ps):
 p=ps.split();b=p[0];sd=1 if p[1]=='w' else 0;qu=int(p[2]);B=W=K=0
 for i,ch in enumerate(b):
  v='bBwW'.find(ch)
  if v+1:B|=1<<i if v<2 else 0;W|=1<<i if v>1 else 0;K|=1<<i if v&1 else 0
 return B,W,K,sd,qu
def T(B,W,K,sd,mv):
 f=mv&31;to=mv>>5&31;cp=mv>>11
 if not cp:pa=[f,to]
 else:
  def df(q,o,rm,pa,g):
   if q==to and not rm:return pa
   for d in range(4) if g else range(2*sd,2*sd+2):
    z=J[q*4+d]
    if z<0 or o>>z&1:continue
    m=S[q*4+d]
    if not rm>>m&1:continue
    if Y(sd,z,g):
     if z==to and rm==1<<m:return pa+[z]
    else:
     r=df(z,o&~(1<<m),rm&~(1<<m),pa+[z],g)
     if r:return r
  pa=df(f,(B|W)&~(1<<f),cp,[f],K>>f&1) or [f,to]
 s=""
 for q in pa:r=q>>2;s+=chr(97+(q&3)*2+(r&1))+str(r+1)
 return s
if __name__[0]=='_':
 def p(a,b):
  try:return j.load(u.urlopen(E+a,j.dumps(b).encode()))
  except Exception:return {"e":1}
 while True:
  g=p("/game",{})
  if g.get("status")=="done":break
  TT.clear()
  while g["status"]=="your_move":
   l=g["legal_moves"];B,W,K,sd,qu=R(g["position"]);n=g["game"]
   try:x=T(B,W,K,sd,C(B,W,K,sd,qu,g.get("plies",0),6000))
   except Exception:x=l[0]
   h=p("/move",{"game":n,"move":x})
   if "e"in h:
    for a in l:
     h=p("/move",{"game":n,"move":a})
     if "e"not in h:g=h;break
    else:break
   else:g=h
