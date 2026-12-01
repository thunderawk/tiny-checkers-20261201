from json import*;import os;import http.client as C
Z=[(i+1)*0x9E3779B9 for i in range(170)]
S=[];J=[];MP=[0]*32;KP=[0]*32;R=(0xF0000000,15)
for q in range(32):
 r=q//4;f=q%4*2+r%2;MP[q]=(0,2,4,7,11,16,24,0)[r]+(3 if 1<r<6 and 1<f<6 else 0)-(2 if not f%7 else 0)+(6 if r==0 and f in(2,6)else 3 if r==0 and f==4 else 0);KP[q]=2*(min(f,7-f)+min(r,7-r))-8
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x,y=r+a,f+b;S+=[x*4+(y>>1)if 0<=x<8 and 0<=y<8 and y&1==x&1 else -1]
  x,y=r+2*a,f+2*b;J+=[x*4+(y>>1)if 0<=x<8 and 0<=y<8 and y&1==x&1 else -1]
P=[0]*7;D=[];T={};KL=[0]*512;HI=[0]*2048;N=[0];M=100000
BUDGET=16000
X=Exception
def ld(s,p):
 B=W=K=0;t=s.split();sd=t[1]=="w";q=int(t[2]);h=(Z[128]if sd else 0)^Z[129+q]
 for i,c in enumerate(t[0]):
  if c==".":continue
  if c in"wW":W|=1<<i
  else:B|=1<<i
  if c in"BW":K|=1<<i
  h^=Z[(2*(c in"wW")+c.isupper())*32+i]
 P[:]=[B,W,K,sd,q,p,h];D.clear()
def jp(sq,kg,ph,oc,th,tk,o):
 sd=P[3];f,l=(0,3)if kg else(sd*2,sd*2+1);a=0
 for d in range(f,l+1):
  ln=J[sq*4+d]
  if ln<0 or oc>>ln&1:continue
  md=S[sq*4+d]
  if not th>>md&1:continue
  a=1;t=tk|1<<md
  if not kg and R[sd]>>ln&1:o.append((tuple(ph)+(ln,),t,1))
  else:jp(ln,kg,ph+[ln],oc&~(1<<md),th&~(1<<md),t,o)
 if not a and tk:o.append((tuple(ph),tk,0))
def gn():
 B,W,K,sd,q,g,h=P;us=(B,W)[sd];th=(W,B)[sd];oc=B|W;o=[];m=us
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;jp(sq,K>>sq&1,[sq],oc&~b,th,0,o)
 if o:return o
 m=us
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;kg=K>>sq&1;f,l=(0,3)if kg else(sd*2,sd*2+1)
  for d in range(f,l+1):
   t=S[sq*4+d]
   if t>=0 and not oc>>t&1:o.append(((sq,t),0,not kg and R[sd]>>t&1))
 return o
def mk(mv):
 ph,cp,cr=mv;fr,to=ph[0],ph[-1];B,W,K,sd,q,g,h=P;D.append((B,W,K,sd,q,g,h));fb,tb=1<<fr,1<<to;wk=K>>fr&1;nk=wk or cr
 h^=Z[(sd*2+wk)*32+fr]^Z[(sd*2+nk)*32+to]^Z[128];c=cp
 while c:
  b=c&-c;sq=b.bit_length()-1;c^=b;h^=Z[((sd^1)*2+(1 if K>>sq&1 else 0))*32+sq]
 q2=0 if cp else q+1;h^=Z[129+q]^Z[129+q2]
 if sd==0:B=B&~fb|tb;W&=~cp
 else:W=W&~fb|tb;B&=~cp
 K=K&~cp&~fb|(tb if nk else 0)
 P[:]=[B,W,K,sd^1,q2,g+1,h]
def um():P[:]=D.pop()
def ev():
 B,W,K,sd,q,g,h=P;mt=0;ps=0;m=B
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b
  if K>>sq&1:mt+=175;ps+=KP[sq]
  else:mt+=100;ps+=MP[sq]
 m=W
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b
  if K>>sq&1:mt-=175;ps-=KP[31-sq]
  else:mt-=100;ps-=MP[31-sq]
 pc=(B|W).bit_count();s=mt+ps+mt*(24-pc)//96
 return s if sd==0 else -s
def sr(d,a,b,ply):
 if N[0]>=BUDGET:raise X
 N[0]+=1;B,W,K,sd,q,g,h=P
 if q>=40 or g>=400:return 0
 e=T.get(h)
 if e and e[0]>=d:
  if e[1]==1:return e[2]
  if e[1]==2 and e[2]>a:a=e[2]
  elif e[1]==3 and e[2]<b:b=e[2]
  if a>=b:return e[2]
 mv=gn()
 if not mv:return -M+ply
 if d<=0:
  mv=[m for m in mv if m[1]]
  if not mv:return ev()
 mv.sort(key=lambda m:-(1000000*(e and m==e[3]or 0)+1000*m[1].bit_count()+50*(m[1]>0)+50*m[2]+500*(m==KL[ply*2]or m==KL[ply*2+1])+HI[sd*1024+m[0][0]*32+m[0][-1]]))
 bt=-M;bm=mv[0];a0=a
 for m in mv:
  mk(m);v=-sr(d-1,-b,-a,ply+1);um()
  if v>bt:bt=v;bm=m
  if v>a:a=v
  if a>=b:
   if not m[1]:
    if KL[ply*2]!=m:KL[ply*2+1]=KL[ply*2];KL[ply*2]=m
    HI[sd*1024+m[0][0]*32+m[0][-1]]+=d*d
   break
 T[h]=(d,(bt<=a0)*3+(bt>=b)*2 or 1,bt,bm)
 if len(T)>4e5:T.clear()
 return bt
def rt(d,fi):
 mv=gn();mv.remove(fi);mv.insert(0,fi);bt=-M;bm=fi
 for m in mv:
  mk(m);v=-sr(d-1,-M,M,1);um()
  if v>bt:bt=v;bm=m
 return bm
def ch(lg):
 if len(lg)==1:return lg[0]
 mv=gn()
 if not mv:return lg[0]
 N[0]=0;bt=mv[0]
 for d in range(1,41):
  try:bt=rt(d,bt)
  except X:break
 s="".join("abcdefgh"[(x%4)*2+x//4%2]+str(x//4+1)for x in bt[0])
 return s if s in lg else lg[0]
E=os.environ["MAKEFUN_ENV_URL"]
h,p=E[7:].split(":");p=int(p)
Y=C.HTTPConnection(h,p)
def pt(ph,bd):
 Y.request("POST",ph,body=dumps(bd));r=Y.getresponse();t=r.read()
 if r.status>399:raise X(r.status)
 return loads(t)
while True:
 g=pt("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  ld(g["position"],g["plies"])
  try:mv=ch(g["legal_moves"])
  except Exception:mv=g["legal_moves"][0]
  g=pt("/move",{"game":g["game"],"move":mv})
