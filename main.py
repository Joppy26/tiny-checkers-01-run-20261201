import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh";DR=(1,1,-1,-1);DF=(-1,1,-1,1)
ST=[-1]*128;JU=[-1]*128;PB=[0]*32;PW=[0]*32;PK=[0]*32
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 c=2*(2<=f<=5);PB[s]=4*r+6*(r==0)+c;PW[s]=4*(7-r)+6*(r==7)+c;PK[s]=3*(2<=r<=5 and 2<=f<=5)
 for d in range(4):
  r2=r+DR[d];f2=f+DF[d]
  if 0<=r2<8 and 0<=f2<8:ST[s*4+d]=r2*4+(f2>>1)
  r3=r2+DR[d];f3=f2+DF[d]
  if 0<=r3<8 and 0<=f3<8:JU[s*4+d]=r3*4+(f3>>1)
Z=[((i+1)*0x9E3779B9)&((1<<64)-1) for i in range(161)]
NM={".":0,"b":1,"B":2,"w":-1,"W":-2}
MATE=100000;BUD=15000;TT={};KL={};N=[0];H=[0]
A=Exception
def nm(s):
 r=s>>2;return F[(s&3)*2+(r&1)]+str(r+1)
def cr(p,t):return abs(p)==1 and ((p>0 and t>=28) or (p<0 and t<4))
def dr(p):return (0,3) if abs(p)==2 else ((0,1) if p>0 else (2,3))
def nd(q,pl):return q>=35 or pl>=395
def cv(b,m):return sum(100 if abs(b[c])==1 else 200 for c in m[1])
def jmp(b,s,p,pa,ca,out):
 n=False;lo,hi=dr(p)
 for d in range(lo,hi+1):
  l=JU[s*4+d]
  if l<0 or b[l]:continue
  m=ST[s*4+d];q=b[m]
  if q==0 or q*p>0:continue
  n=True;b[m]=0;pa.append(l);ca.append(m)
  if cr(p,l):out.append((tuple(pa),tuple(ca),True))
  else:jmp(b,l,p,pa,ca,out)
  ca.pop();pa.pop();b[m]=q
 if not n and ca:out.append((tuple(pa),tuple(ca),False))
def gen(b,side):
 out=[]
 for s in range(32):
  p=b[s]
  if p==0 or p*side<=0:continue
  b[s]=0;jmp(b,s,p,[s],[],out);b[s]=p
 if out:return out
 for s in range(32):
  p=b[s]
  if p==0 or p*side<=0:continue
  lo,hi=dr(p)
  for d in range(lo,hi+1):
   t=ST[s*4+d]
   if t>=0 and not b[t]:out.append(((s,t),(),cr(p,t)))
 return out
def make(b,m):
 pa,ca,c=m;f=pa[0];t=pa[-1];p=b[f];H[0]^=Z[(p+2)*32+f];b[f]=0;tk=[]
 for x in ca:q=b[x];H[0]^=Z[(q+2)*32+x];tk.append(q);b[x]=0
 np=(2 if p>0 else -2) if c else p
 H[0]^=Z[(np+2)*32+t];b[t]=np;H[0]^=Z[160]
 return (f,t,p,tk)
def unmake(b,m,u):
 f,t,p,tk=u;pa,ca,c=m;np=b[t]
 H[0]^=Z[(np+2)*32+t];b[t]=0;b[f]=p;H[0]^=Z[(p+2)*32+f]
 for x,v in zip(ca,tk):b[x]=v;H[0]^=Z[(v+2)*32+x]
 H[0]^=Z[160]
def ev(b):
 s=0;n=0
 for i,p in enumerate(b):
  if p==1:s+=100+PB[i];n+=1
  elif p==2:s+=200+PK[i];n+=1
  elif p==-1:s-=100+PW[i];n+=1
  elif p==-2:s-=200+PK[i];n+=1
 return s+(s*(24-n)>>5)
def qs(b,side,al,be,ply,q,pl):
 N[0]+=1
 if N[0]>BUD:raise A
 st=ev(b)*side
 if st>=be:return be
 if st>al:al=st
 if ply>24:return al
 ms=[m for m in gen(b,side) if m[1]]
 ms.sort(key=lambda m:-cv(b,m))
 for m in ms:
  u=make(b,m);v=-qs(b,-side,-be,-al,ply+1,0,pl+1);unmake(b,m,u)
  if v>=be:return be
  if v>al:al=v
 return al
def search(b,side,dep,al,be,ply,q,pl):
 N[0]+=1
 if N[0]>BUD:raise A
 if q>=40 or pl>=400:return 0
 ms=gen(b,side)
 if not ms:return -MATE+ply
 if dep<=0:return qs(b,side,al,be,ply,q,pl)
 k=(H[0],nd(q,pl));e=TT.get(k);a0=al;bm=0
 if e and e[0]>=dep:
  if e[1]==0 or e[1]==1 and e[2]<=al or e[1]==2 and e[2]>=be:return e[2]
  bm=e[3]
 kl=KL.get(ply,(0,0))
 ms.sort(key=lambda m:-(cv(b,m)+50*m[2]+5000*(m[0] in kl)+10000*(bm and m[0]==bm[0])))
 bv=-MATE;best=ms[0]
 for m in ms:
  u=make(b,m);v=-search(b,-side,dep-1,-be,-al,ply+1,0 if m[1] else q+1,pl+1);unmake(b,m,u)
  if v>bv:bv=v;best=m
  if bv>al:al=bv
  if al>=be:
   if not m[1] and m[0]!=kl[0]:KL[ply]=(m[0],kl[0])
   break
 TT[k]=(dep,1 if bv<=a0 else 2 if bv>=be else 0,bv,best)
 return bv
def choose(b,side,q,pl):
 H[0]=0
 for i,p in enumerate(b):
  if p:H[0]^=Z[(p+2)*32+i]
 if side<0:H[0]^=Z[160]
 ms=gen(b,side)
 if len(ms)==1:return ms[0]
 N[0]=0;best=ms[0]
 for dep in range(1,13):
  try:search(b,side,dep,-MATE,MATE,0,q,pl)
  except A:break
  e=TT.get((H[0],nd(q,pl)))
  if e:best=e[3]
 return best
def post(p,b):
 with u.urlopen(U+p,json.dumps(b).encode()) as x:return json.load(x)
def main():
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  TT.clear()
  while g["status"]=="your_move":
   ps=g["position"].split();b=[NM[c] for c in ps[0]];side=2*(ps[1]=="b")-1
   m=choose(b,side,int(ps[2]),g["plies"]);mt="".join(nm(s) for s in m[0])
   if mt not in g["legal_moves"]:mt=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":mt})
if __name__=="__main__":main()
