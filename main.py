import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
R=[q//4 for q in range(32)]
F=[(q%4)*2+R[q]%2 for q in range(32)]
D=((1,-1),(1,1),(-1,-1),(-1,1))
S=[];J=[]
for q in range(32):
 s=[];j=[]
 for a,b in D:
  r=R[q]+a;f=F[q]+b
  s.append(r*4+f//2 if 0<=r<8 and 0<=f<8 else -1)
  r+=a;f+=b
  j.append(r*4+f//2 if 0<=r<8 and 0<=f<8 else -1)
 S.append(tuple(s));J.append(tuple(j))
MP=[0]*32;KP=[0]*32
for q in range(32):
 r=R[q];f=F[q]
 MP[q]=[0,0,2,4,7,11,16,0][r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(f in(0,7))+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0)
 KP[q]=3*(min(f,7-f)+min(r,7-r))-6
K=130;BUD=8000;M=100000;N=0;AB=0;GP=0;T={};KL=[0]*256;H=[0]*1024
def post(p,b):
 q=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(f"{p}: {e}")
def ev(b,sd):
 s=0;m=0;p=0
 for q,v in enumerate(b):
  if v==1:s+=100+MP[q];m+=100;p+=1
  elif v==2:s+=K+KP[q];m+=K;p+=1
  elif v==3:s-=100+MP[31-q];m-=100;p+=1
  elif v==4:s-=K+KP[31-q];m-=K;p+=1
 s+=int(m*(24-p)/96)
 return s if sd==0 else -s
def jps(b,q,pa,ca,sd,kg):
 r=[]
 for d in ((0,1,2,3) if kg else (0,1) if sd==0 else (2,3)):
  t=J[q][d];m=S[q][d]
  if t>=0 and b[t]==0:
   v=b[m]
   if v and (v<3)!=(sd==0):
    pc=b[q];b[q]=0;b[m]=0;b[t]=pc
    if not kg and ((sd==0 and R[t]==7) or (sd==1 and R[t]==0)):r.append((pa+(t,),ca+(m,),1))
    else:
     s=jps(b,t,pa+(t,),ca+(m,),sd,kg)
     r+=s if s else [(pa+(t,),ca+(m,),0)]
    b[q]=pc;b[m]=v;b[t]=0
 return r
def gen(b,sd):
 c=[]
 for q,v in enumerate(b):
  if v and (v<3)==(sd==0):c+=jps(bytearray(b),q,(q,),(),sd,v%2==0)
 if c:return c
 o=[]
 for q,v in enumerate(b):
  if v and (v<3)==(sd==0):
   for d in ((0,1,2,3) if v%2==0 else (0,1) if sd==0 else (2,3)):
    t=S[q][d]
    if t>=0 and b[t]==0:o.append(((q,t),(),1 if (v==1 and R[t]==7) or (v==3 and R[t]==0) else 0))
 return o
def ap(b,mv):
 pa,ca,cr=mv;a=bytearray(b);v=a[pa[0]];a[pa[0]]=0
 for c in ca:a[c]=0
 a[pa[-1]]=2+(v>2)*2 if cr else v
 return bytes(a)
def sr(b,sd,d,al,be,pl,qp):
 global N,AB
 N+=1
 if N>BUD:AB=1;return 0
 if qp>=40:return 0
 ms=gen(b,sd)
 if not ms:return -M+pl
 if pl+GP>=400:return 0
 if d<=0 and not ms[0][1]:return ev(b,sd)
 k=b+bytes((sd,qp));e=T.get(k);tm=None
 if e and e[0]>=d:
  s=e[1];f=e[2]
  if f==0 or (f==1 and s>=be) or (f==2 and s<=al):return s
  tm=e[3]
 kk=(KL[pl*2],KL[pl*2+1])
 ms.sort(key=lambda mv:(0 if mv==tm else 1,-sum((K if b[c]%2==0 else 100) for c in mv[1]),-mv[2],-(mv[0][0]*32+mv[0][-1] in kk),-H[mv[0][0]*32+mv[0][-1]]))
 a0=al;bs=-M-1;bm=ms[0]
 for i,mv in enumerate(ms):
  c=ap(b,mv);s=-sr(c,1-sd,d-1,-al-1 if i else -be,-al,pl+1,0 if mv[1] else qp+1)
  if i and al<s<be:s=-sr(c,1-sd,d-1,-be,-al,pl+1,0 if mv[1] else qp+1)
  if AB:return 0
  if s>bs:bs=s;bm=mv
  if s>al:al=s
  if al>=be:
   if not mv[1] and not mv[2]:
    c=mv[0][0]*32+mv[0][-1];KL[pl*2+1]=KL[pl*2];KL[pl*2]=c;H[c]+=d*d
   break
 T[k]=(d,bs,2 if bs<=a0 else 1 if bs>=be else 0,bm)
 return bs
def choose(pos,legal,plies):
 global GP,N,AB,T,BUD
 GP=plies;p=pos.split();bd=bytes('.bBwW'.index(c) for c in p[0]);sd=0 if p[1]=='b' else 1;qp=int(p[2])
 BUD=12000 if sum(1 for v in bd if v)<13 else 8000
 if len(legal)==1:return legal[0]
 rm=[]
 for mv in gen(bd,sd):
  s=''.join(chr(97+F[q])+str(R[q]+1) for q in mv[0])
  if s in legal:rm.append([s,mv,0])
 T={};best=rm[0]
 for d in range(1,13):
  N=0;AB=0;al=-M-1;cb=-M-1;cur=None
  for it in rm:
   s=-sr(ap(bd,it[1]),1-sd,d-1,-M-1,-al,1,0 if it[1][1] else qp+1)
   it[2]=s
   if AB:break
   if s>cb:cb=s;cur=it
   if s>al:al=s
  if AB or cur is None:break
  best=cur
  rm.sort(key=lambda x:-x[2])
  if cb>=M-100 or N*3>BUD:break
 return best[0]
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"],g["plies"])})
