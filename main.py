import json,os
from urllib.request import*
E=os.getenv("MAKEFUN_ENV_URL");S=[-1]*128;NM=[""]*32
for q in range(32):
 r=q//4;f=q%4*2+r%2;NM[q]=chr(97+f)+str(r+1)
 for d in range(4):
  x,y=r+(1,1,-1,-1)[d],f+(-1,1,-1,1)[d]
  if 0<=x<8 and 0<=y<8:S[q*4+d]=x*4+y//2
MP=[ord(c)-48 for c in "46665553:??<DGGBLQQNZ]]Xhjjj000."]
KP=[ord(c)-48 for c in "'/3+/73+/7;37?;33;?73;7/+37/+3/'"]
G=12000;N=0;L=0;A=False;T={};KL=[[0,0]for _ in range(128)];H=[0]*2048;DR=((0,1),(2,3))
def ev(b,w,k,s):
 o=b|w;m=p=0
 for msk,sg in((b,1),(w,-1)):
  x=msk
  while x:
   l=x&-x;q=l.bit_length()-1;x^=l;g=k>>q&1;z=(q,31-q)[sg<0]
   m+=sg*(220+KP[z]if g else 100+MP[z])
   for d in((0,1,2,3)if g else DR[sg<0]):
    t=S[q*4+d]
    if t>=0 and not o>>t&1:p+=sg*(3+18*(t//4==7*(sg>0)))
 n=(b|w).bit_count();v=m+p+m*(24-n)//80
 return v*(1,-1)[s]
def gen(b,w,k,s):
 u=(b,w)[s];t=(w,b)[s];o=u|t;C=[]
 def jp(c,o2,t2,tk,ph,kg):
  fd=0
  for d in(range(4) if kg else DR[s]):
   md=S[c*4+d]
   if md<0:continue
   l=S[md*4+d]
   if l<0 or o2>>l&1:continue
   if not t2>>md&1:continue
   fd=1;nt=tk|1<<md
   if not kg and l//4==7-7*s:C.append((ph+(l,),nt,1))
   else:jp(l,o2&~(1<<md),t2&~(1<<md),nt,ph+(l,),kg)
  if not fd and tk:C.append((ph,tk,0))
 x=u;O=[]
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;kg=k>>q&1;jp(q,o&~(1<<q),t,0,(q,),kg)
  for d in(range(4) if kg else DR[s]):
   t2=S[q*4+d]
   if t2>=0 and not o>>t2&1:O.append(((q,t2),0,1 if not kg and t2//4==7-7*s else 0))
 return C if C else O
def ap(b,w,k,s,mv):
 ph,tk,cr=mv;f=ph[0];t=ph[-1];u=1<<f;v=1<<t
 if s==0:nb=b&~u|v;nw=w&~tk
 else:nw=w&~u|v;nb=b&~tk
 nk=k&~tk
 if k>>f&1:nk=nk&~u|v
 elif cr:nk|=v
 return nb,nw,nk
def srch(b,w,k,s,q,d,a,be,pl):
 global N,A
 N+=1
 if L and N>=L:A=True;return 0
 if q>=40 or pl+RP>=400:return 0
 M=gen(b,w,k,s)
 if not M:return -100000+pl
 if d<=0 and not M[0][1]:return ev(b,w,k,s)
 ky=(b,w,k,s,q,pl);e=T.get(ky);tt=None
 if e and e[0]>=d:
  sc,fl=e[1:3]
  if fl==1 or(fl==2 and sc>=be)or(fl==3 and sc<=a):return sc
  tt=e[3]
 def kf(mv):
  ph,tk,cr=mv
  if mv==tt:return 1<<31
  if tk:return 1000000+100*tk.bit_count()+120*(tk&k).bit_count()+30*cr
  if cr:return 500000
  kl=KL[pl]
  if mv in kl:return 400000-100000*kl.index(mv)
  return min(H[s*1024+ph[0]*32+ph[-1]],99999)
 M.sort(key=kf,reverse=True);a0=a;best=-100001;bm=M[0]
 for i,mv in enumerate(M):
  nb,nw,nk=ap(b,w,k,s,mv);nq=0 if mv[1] else q+1
  if i==0:sc=-srch(nb,nw,nk,s^1,nq,d-1,-be,-a,pl+1)
  else:
   sc=-srch(nb,nw,nk,s^1,nq,d-1,-a-1,-a,pl+1)
   if a<sc<be and not A:sc=-srch(nb,nw,nk,s^1,nq,d-1,-be,-a,pl+1)
  if A:return 0
  if sc>best:best=sc;bm=mv
  if sc>a:a=sc
  if a>=be:
   if not mv[1] and not mv[2]:
    kl=KL[pl]
    if kl[0]!=mv:kl[1]=kl[0];kl[0]=mv
    H[s*1024+mv[0][0]*32+mv[0][-1]]+=d*d+1
   break
 if abs(best)<99000:T[ky]=(d,best,3 if best<=a0 else 2 if best>=be else 1,bm)
 return best
def txt(mv):return "".join(NM[x] for x in mv[0])
def choose(pt,pl):
 global RP,N,L,A,KL,H
 RP=pl;sq,sd,q=pt.split();s=sd!="b";q=int(q);b=w=k=0
 for i,ch in enumerate(sq):
  v=1<<i
  if ch in"bB":b|=v
  elif ch in"wW":w|=v
  if ch in"BW":k|=v
 M=gen(b,w,k,s)
 if len(M)==1:return txt(M[0])
 ord=sorted(M,key=lambda m:-m[1].bit_count());best=ord[0];N=0;KL=[[0,0]for _ in range(128)];H=[0]*2048;T.clear()
 for d in range(12):
  L=G*(d>0);A=False;a=-100001;scs=[]
  for mv in ord:
   nb,nw,nk=ap(b,w,k,s,mv);sc=-srch(nb,nw,nk,s^1,0 if mv[1] else q+1,d,-100001,-a,1)
   if A:break
   scs.append((sc,mv))
   if sc>a:a=sc
  if A:break
  scs.sort(key=lambda z:-z[0]);ord=[m for _,m in scs];best=ord[0]
  if scs[0][0]>=99800:break
 return txt(best)
def post(p,dy):
 try:
  with urlopen(Request(E+p,json.dumps(dy).encode()))as z:return json.load(z)
 except Exception:return None
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   mv=choose(g["position"],g["plies"])
   h=post("/move",{"game":g["game"],"move":mv})
   if h is None:
    al=[x for x in g["legal_moves"]if x!=mv]
    h=post("/move",{"game":g["game"],"move":al[0]}) if al else post("/game",{})
   g=h
   if not g:break
