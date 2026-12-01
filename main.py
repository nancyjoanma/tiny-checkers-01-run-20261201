import json,os
from urllib.request import Request,urlopen
U=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
D=((1,-1),(1,1),(-1,-1),(-1,1));S=[];J=[]
def ix(r,f):return r*4+(f>>1)if 0<=r<8 and 0<=f<8 else -1
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 S.append([ix(r+a,f+b)for a,b in D]);J.append([ix(r+2*a,f+2*b)for a,b in D])
M=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
P=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
T={};N=0;L=0;Y=[0]*2048;Z={}
Q=M[::-1];R=P[::-1]
class E(Exception):pass
def ss(g,t):
 p=0
 while g:
  l=g&-g;p+=t[l.bit_length()-1];g^=l
 return p
def ev(B,W,C,d):
 a=B&~C;b=B&C;c=W&~C;e=W&C
 m=100*(a.bit_count()-c.bit_count())+160*(b.bit_count()-e.bit_count())
 p=ss(a,M)+ss(b,P)-ss(c,Q)-ss(e,R)
 n=(B|W).bit_count();s=m+p+m*(24-n)//96
 return s if d==0 else -s
def cp(B,W,C,d,f,pa,ca,o,kg):
 v=B|W;ds=(0,1,2,3)if kg else((0,1)if d==0 else(2,3));an=False
 for i in ds:
  t=S[f][i];u=J[f][i]
  if u<0 or v>>u&1:continue
  op=W if d==0 else B
  if not op>>t&1:continue
  an=True
  D,X=(B,W&~(1<<t))if d==0 else(B&~(1<<t),W)
  if not kg and((d==0 and u>=28)or(d==1 and u<4)):o.append((pa+(u,),ca|(1<<t),1))
  else:cp(D,X,C&~(1<<t),d,u,pa+(u,),ca|(1<<t),o,kg)
 if not an and ca:o.append((pa,ca,0))
def gn(B,W,C,d):
 o=[];g=B if d==0 else W
 while g:
  l=g&-g;q=l.bit_length()-1;g^=l
  cp(B&~(1<<q)if d==0 else B,W if d==0 else W&~(1<<q),C&~(1<<q),d,q,(q,),0,o,C>>q&1)
 if o:return o
 v=B|W;g=B if d==0 else W
 while g:
  l=g&-g;q=l.bit_length()-1;g^=l;kg=C>>q&1;ds=(0,1,2,3)if kg else((0,1)if d==0 else(2,3))
  for i in ds:
   t=S[q][i]
   if t>=0 and not(v>>t)&1:o.append(((q,t),0,1 if not kg and((d==0 and t>=28)or(d==1 and t<4))else 0))
 return o
def ap(B,W,C,d,m):
 pa,ca,cr=m;f=pa[0];t=pa[-1]
 if d==0:D=(B&~(1<<f))|(1<<t);X=W&~ca
 else:X=(W&~(1<<f))|(1<<t);D=B&~ca
 G=(C&~(1<<f))&~ca
 if cr or C>>f&1:G|=(1<<t)
 return D,X,G
def qs(B,W,C,d,a,b,p):
 s=ev(B,W,C,d)
 if s>=b:return b
 if s>a:a=s
 ms=gn(B,W,C,d)
 if not ms:return -100000+p
 if not ms[0][1]:return a
 for m in ms:
  D,X,G=ap(B,W,C,d,m);s=-qs(D,X,G,1-d,-b,-a,p+1)
  if s>=b:return b
  if s>a:a=s
 return a
def ng(B,W,C,d,e,a,b,p,q):
 global N
 N+=1
 if N>L:raise E
 if q>=40:return 0
 k=B|(W<<32)|(C<<64)|(d<<96);t=T.get(k)
 if t and t[0]>=e:
  _,f,s,_=t
  if f==1:return s
  if f==2 and s>a:a=s
  elif f==3 and s<b:b=s
  if a>=b:return s
 ms=gn(B,W,C,d)
 if not ms:return -100000+p
 if e<=0:return qs(B,W,C,d,a,b,p)
 bm=t[3]if t else None;kl=Z.get(p,())
 def ok(m):
  pa,ca,cr=m;s=0
  if bm is not None and pa==bm[0]:s-=100000
  s-=ca.bit_count()*1000+cr*300
  if not ca:
   if(pa[0],pa[-1])in kl:s-=500
   s-=Y[d*1024+pa[0]*32+pa[-1]]
  return s
 ms.sort(key=ok);a0=a;be=None
 for m in ms:
  D,X,G=ap(B,W,C,d,m);s=-ng(D,X,G,1-d,e-1,-b,-a,p+1,0 if m[1]else q+1)
  if s>a:a=s;be=m
  if a>=b:break
 if a>=b and be is not None and not be[1]:
  Y[d*1024+be[0][0]*32+be[0][-1]]+=e*e
  Z[p]=[(be[0][0],be[0][-1])]+[x for x in kl if x!=(be[0][0],be[0][-1])][:1]
 f=2 if a>=b else(3 if a<=a0 else 1)
 if abs(a)<99000:T[k]=(e,f,a,be)
 return a
def sr(B,W,C,d,q):
 global N,L
 ms=gn(B,W,C,d)
 if len(ms)==1:return ms[0]
 be=ms[0];L=8000;rs={}
 for e in range(1,13):
  N=0
  try:
   a=-100001;b=100001;bb=None;bs=-100001
   ms.sort(key=lambda m:rs.get(m,0),reverse=True)
   for m in ms:
    D,X,G=ap(B,W,C,d,m);s=-ng(D,X,G,1-d,e-1,-b,-a,1,0 if m[1]else q+1);rs[m]=s
    if s>bs:bs=s;bb=m
    if s>a:a=s
   be=bb
   if bs>=99950:break
  except E:break
 return be
def nm(q):
 r=q>>2;return F[(q&3)*2+(r&1)]+str(r+1)
def ps(s):
 t=s.split();B=W=C=0
 for i,c in enumerate(t[0]):
  if c!='.':
   if c in 'bB':B|=1<<i
   else:W|=1<<i
   if c.isupper():C|=1<<i
 return B,W,C,0 if t[1]=='b' else 1,int(t[2])
def po(p,b):return json.load(urlopen(Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"})))
def ch(s):
 B,W,C,d,q=ps(s);return "".join(nm(x)for x in sr(B,W,C,d,q)[0])
def main():
 while 1:
  g=po("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=po("/move",{"game":g["game"],"move":ch(g["position"])})
main()
