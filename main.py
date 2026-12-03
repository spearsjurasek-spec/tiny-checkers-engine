import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
N=20000
M=100000
W=10**9
O=(15<<28,15)
S=[[-1]*4 for _ in range(32)]
P=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
K=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
V=[0,100,100,0,0,130,130]
def Q(a,b):return a*4+(b-(a&1))//2
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[s][d]=Q(x,y)
J=[[S[S[s][d]][d] if S[s][d]>=0 else-1 for d in range(4)]for s in range(32)]
C={"b":1,"w":2,"B":5,"W":6}
def E(b,side):
 m=p=c=0
 for s,q in enumerate(b):
  if q:
   c+=1
   if q&1:m+=V[q];p+=K[s] if q&4 else P[s]
   else:m-=V[q];p-=K[31-s] if q&4 else P[31-s]
 t=m+p+int(m*(24-c)/96)
 return t if side==0 else -t
def j(b,side,ob,fr,sq,pc,kg,cp,cv,pa,out):
 a=False
 for d in((0,1,2,3) if kg else(0,1) if side==0 else(2,3)):
  l=J[sq][d]
  if l<0 or b[l]:continue
  z=S[sq][d]
  if not b[z]&ob:continue
  a=True
  c=b[z];b[z]=0;b[sq]=0;b[l]=pc
  w=not kg and O[side]>>l&1
  if w:out.append((fr,l,cp|1<<z,1,pa+(l,),cv+V[c]))
  else:j(b,side,ob,fr,l,pc,kg,cp|1<<z,cv+V[c],pa+(l,),out)
  b[l]=0;b[z]=c;b[sq]=pc
 if not a and cp:out.append((fr,sq,cp,0,pa,cv))
def G(b,side):
 o=1 if side==0 else 2;v=3-o;c=[];z=[]
 for s in range(32):
  q=b[s]
  if q and q&o:
   j(b,side,v,s,s,q,bool(q&4),0,0,(s,),c)
   g=q&4
   for d in((0,1,2,3) if g else(0,1) if side==0 else(2,3)):
    t=S[s][d]
    if t>=0 and not b[t]:z.append((s,t,0,1 if not g and O[side]>>t&1 else 0,(s,t),0))
 return c or z
def A(b,m):
 f,t,c,w,_,_=m;pc=b[f];d=b[:];d[f]=0
 while c:
  x=c&-c;s=x.bit_length()-1;d[s]=0;c^=x
 d[t]=pc|4 if w else pc
 return d
n=0;L=0;T={};Y=[[0,0] for _ in range(130)];H={}
def X(b,side,d,al,be,pl,q):
 global n
 n+=1
 if n>=L>0:raise ValueError
 if q>=40:return 0
 v=G(b,side)
 if not v:return -M+pl
 if d<=0 and not v[0][2]:return E(b,side)
 if d<0:d=0
 k=(bytes(b),side,q);e=T.get(k);t=None
 if e:
  t=e[3]
  if e[0]>=d:
   s=e[1]
   if s>M-128:s-=pl
   elif s<-M+128:s+=pl
   if e[2]==1 or(e[2]==2 and s>=be)or(e[2]==3 and s<=al):return s
 y0,y1=Y[pl]
 v.sort(key=lambda m:-10**9 if t and(m[0],m[1],m[2])==t else-m[5]*100-(10 if m[3] else 0) if m[2] else-500 if m[3] else-300 if(m[0],m[1])==y0 else-200 if(m[0],m[1])==y1 else-min(H.get((side,m[0],m[1]),0),100))
 a0=al;bs=-W;bm=v[0]
 for m in v:
  s=-X(A(b,m),1-side,d-1,-be,-al,pl+1,0 if m[2] else q+1)
  if s>bs:bs=s;bm=m
  if s>al:al=s
  if al>=be:
   if not m[2] and not m[3]:
    z=(m[0],m[1])
    if Y[pl][0]!=z:Y[pl][1]=Y[pl][0];Y[pl][0]=z
    H[(side,m[0],m[1])]=H.get((side,m[0],m[1]),0)+d*d+1
   break
 s=bs
 if s>M-128:s+=pl
 elif s<-M+128:s-=pl
 if len(T)>200000:T.clear()
 T[k]=(d,s,3 if bs<=a0 else 2 if bs>=be else 1,(bm[0],bm[1],bm[2]))
 return bs
def R(b,side,q,ms):
 global n,L
 if len(ms)==1:return ms[0]
 o=[(0,m) for m in ms];be=ms[0];n=0
 for d in range(1,33):
  L=0 if d==1 else N;al=-W;ab=False;ns=[]
  for _,m in o:
   try:s=-X(A(b,m),1-side,d-1,-W,-al,1,0 if m[2] else q+1)
   except ValueError:ab=True;break
   ns.append((s,m))
   if s>al:al=s
  if ab:break
  o=sorted(ns,key=lambda p:-p[0]);be=o[0][1]
  if o[0][0]>=M-128:break
 return be
def P_(p,body):
 q=Request(U+p,data=json.dumps(body).encode())
 with urlopen(q) as r:return json.load(r)
def D(p):
 z=p.split()
 return [C.get(c,0) for c in z[0]],0 if z[1]=="b" else 1,int(z[2])
def S_(m):
 return "".join(F[(s&3)*2+((s>>2)&1)]+str((s>>2)+1) for s in m[4])
def C_(s,b,side):
 p=[Q(int(s[i+1])-1,F.index(s[i]))for i in range(0,len(s),2)]
 f2,t=p[0],p[-1];c=0;v=0
 for a,z in zip(p,p[1:]):
  if abs((a>>2)-(z>>2))==2:
   y=(a+z)//2;c|=1<<y;v+=V[b[y]]
 pc=b[f2];w=not(pc&4)and O[side]>>t&1
 return(f2,t,c,w,tuple(p),v)
while True:
 g=P_("/game",{})
 if g["status"]=="done":break
 T.clear();H.clear()
 while g["status"]=="your_move":
  b,side,q=D(g["position"])
  lg=g["legal_moves"]
  mv=lg[0] if len(lg)==1 else S_(R(b,side,q,[C_(s,b,side) for s in lg]))
  g=P_("/move",{"game":g["game"],"move":mv})
