import json,os,sys,urllib.request as U
E=os.environ["MAKEFUN_ENV_URL"]
V=(1<<64)-1
D=(7,9,-9,-7)
FS=(0xfefefefefefefefe,0x7f7f7f7f7f7f7f7f)
M=100000
I=2*M
DD=((1,-1),(1,1),(-1,-1),(-1,1))
S=[q+a*8+b if 0<=(q>>3)+a<8>(q&7)+b>=0 else-1 for q in range(64) for a,b in DD]
BM=[100+(0,0,2,4,7,11,16,0)[q>>3]+3*(2<=q&7<=5 and 2<=q>>3<=5)+(q<8)*8 for q in range(64)]
BK=[130]*64
VS=(BM,BK,[BM[q^56] for q in range(64)],BK)
TT={}
nodes=0
LIM=9000
Stop=Exception
def h(x,k):d,m=FS[k&1],D[k];return(x&d)<<m&V if m>0 else(x&d)>>-m
def pl(m):return(m.bit_length()-1)//6
def cap(a,b,c,d,sd):
 emp=~(a|b|c|d);vc=c|d;se=0
 for p,ks in((a,(2*sd,2*sd+1)),(b,(0,1,2,3))):
  for k in ks:
   m=h(p,k)&vc
   if h(m,k)&emp:se|=m
 return se
def g(a,b,c,d,sd):
 occ=a|b|c|d
 em=c|d
 md=(2*sd,2*sd+1)
 out=[]
 us=a|b
 if cap(a,b,c,d,sd):
  def jp(q,kg,oc,em,v,n):
   z=0
   i=q<<2
   for k in((0,1,2,3) if kg else md):
    st=S[i+k]
    ld=S[st*4+k] if st>=0 else-1
    if ld<0 or not(em>>st)&1 or(oc>>ld)&1:continue
    z=1
    v|=ld<<6*n
    if not kg and(ld>>3)==7-7*sd:out.append(v|1<<(6*n+6))
    else:jp(ld,kg,oc,em&~(1<<st),v,n+1)
   if not z and n>1:out.append(v|1<<(6*n))
  while us:x=us&-us;q=x.bit_length()-1;us^=x;jp(q,(b>>q)&1,occ,em,q,1)
  return out
 while us:
  x=us&-us;q=x.bit_length()-1;us^=x;i=q<<2
  for k in((0,1,2,3) if b&x else md):
   st=S[i+k]
   if st>=0 and not(occ>>st)&1:out.append(q|st<<6|4096)
 return out
def mk(m,a,b,c,d,sd):
 P,Q,R,T=VS[2*sd:2*sd+2]+VS[2-2*sd:4-2*sd]
 f=m&63;x=1<<f
 n=pl(m)
 t=m>>(6*n-6)&63
 mn=not b>>f&1
 u2,k2=a&~x,b&~x
 cr=mn and(t>>3)==7-7*sd
 ds=(Q[t] if cr or not mn else P[t])-(P[f] if mn else Q[f])
 for i in range(1,n):
  p=m>>(6*i-6)&63
  q=m>>(6*i)&63
  if abs(q-p)>10:
   w=(p+q)>>1
   ds+=(T if d>>w&1 else R)[w]
   c&=~(1<<w)
   d&=~(1<<w)
 if cr or not mn:k2|=1<<t
 else:u2|=1<<t
 return u2,k2,c,d,ds,abs(t-f)>10
def ex(a,b,c,d,sd):
 u=a|b|c|d
 v=(100*((a|b).bit_count()-(c|d).bit_count())+30*(b.bit_count()-d.bit_count()))*(24-u.bit_count())//96
 v-=4*cap(c,d,a,b,sd^1).bit_count()
 v+=4*cap(a,b,c,d,sd).bit_count()*3//5
 for p,ks,w in((a,(2*sd,2*sd+1),3),(c,(2-2*sd,3-2*sd),-3)):
  v+=w*sum((h(p,k)&~u).bit_count() for k in ks)
 return v
def ne(a,b,c,d,sd,s,dp,al,be,ply,q):
 global nodes
 nodes+=1
 if nodes>=LIM:raise Stop
 if q>=40:return-20
 k=(a,b,c,d,sd,q);e=TT.get(k);t=0
 if e:
  t=e[3]
  if e[0]>=dp and(e[1]==1 or e[1]==2 and e[2]>=be or e[1]==3 and e[2]<=al):return e[2]
 if dp<=0 and not cap(a,b,c,d,sd):
  if not(h(a,2*sd)|h(a,2*sd+1)|h(b,0)|h(b,1)|h(b,2)|h(b,3))&~(a|b|c|d):return-M+ply
  return s+ex(a,b,c,d,sd)
 ms=g(a,b,c,d,sd)
 if not ms:return-M+ply
 if dp<0:dp=0
 if t in ms:ms.remove(t);ms.insert(0,t)
 ms.sort(key=pl,reverse=True)
 a0=al
 best=-M-1
 bm=ms[0]
 for m in ms:
  u2,k2,t2,s2,ds,cf=mk(m,a,b,c,d,sd)
  v=-ne(t2,s2,u2,k2,sd^1,-(s+ds),dp-1,-be,-al,ply+1,0 if cf else q+1)
  if v>best:
   best=v;bm=m
   if v>=be:break
  al=max(al,v)
 TT[k]=(dp,3 if best<=a0 else 2 if best>=be else 1,best,bm)
 return best
def tx(m):
 return"".join(chr(97+(m>>(6*i)&7))+str((m>>(6*i)&63)//8+1)for i in range(pl(m)))
def c(pos,lg):
 global nodes,LIM
 w=pos.split()
 P=[sum(1<<((i>>2)*8+((i&3)<<1|i>>2&1))for i,s in enumerate(w[0])if s==x)for x in"bBwW"]
 a,b,c,d=P
 sd=w[1]>"b"
 if sd:a,b,c,d=c,d,a,b
 q=int(w[2])
 s=sum((1 if t<2 else-1)*sum(VS[2*sd+t if t<2 else t-2*sd][j] for j in range(64) if p>>j&1) for t,p in enumerate((a,b,c,d)))
 ms=g(a,b,c,d,sd)
 if len(ms)<2:return tx(ms[0]) if ms else lg[0]
 if len(TT)>3e5:TT.clear()
 LIM=1200 if not(a or c) else 9000
 ms.sort(key=pl,reverse=True)
 bm=ms[0]
 for dp in range(1,29):
  nodes=0;al=-I;best=0
  try:
   for m in ms:
    u2,k2,t2,s2,ds,cf=mk(m,a,b,c,d,sd)
    v=-ne(t2,s2,u2,k2,sd^1,-(s+ds),dp-1,-I,-al,1,0 if cf else q+1)
    if v>al:al=v;best=m
  except Stop:break
  if best:bm=best;ms.remove(best);ms.insert(0,best)
 return tx(bm)if tx(bm)in lg else lg[0]
R=lambda p,b:json.load(U.urlopen(U.Request(E+p,json.dumps(b).encode())))
while 1:
 r=R("/game",{})
 if r["status"]!="your_move":break
 r=R("/move",{"game":r["game"],"move":c(r["position"],r["legal_moves"])})
