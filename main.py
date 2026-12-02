import os,json,urllib.request as U
E=os.environ["MAKEFUN_ENV_URL"]
R=[(i//4,2*(i%4)+i//4%2) for i in range(32)]
def X(r,c):return r*4+c//2
N=[[]for _ in R];J=[[]for _ in R]
for i,(r,c) in enumerate(R):
 for dr in(-1,1):
  for dc in(-1,1):
   for k in(1,2):
    rr=r+dr*k;cc=c+dc*k
    if 0<=rr<8 and 0<=cc<8:
     t=X(rr,cc)
     if k==1:N[i].append(t)
     else:J[i].append((X(r+dr,c+dc),t))
B={(i,t):o for i in range(32) for o,t in J[i]}
A=['abcdefgh'[c]+str(r+1) for r,c in R]
S={a:i for i,a in enumerate(A)}
INF=10**7;MT=10**6
def G(b,s):
 c=[]
 for i,v in enumerate(b):
  if v*s<=0:continue
  k=abs(v);cr=7 if s>0 else 0
  def f(p,path):
   z=0
   for o,t in J[p]:
    if b[o]*s<0 and b[t]==0 and(k>1 or(R[t][0]-R[p][0])*s>0):
     z=1;w=b[o];b[p]=0;b[o]=0;b[t]=v
     if k==1 and t//4==cr:c.append(tuple(path+[t]))
     else:f(t,path+[t])
     b[t]=0;b[o]=w;b[p]=v
   if not z and len(path)>1:c.append(tuple(path))
  f(i,[i])
 if c:return c
 for i,v in enumerate(b):
  if v*s>0:
   k=abs(v)
   for t in N[i]:
    if b[t]==0 and(k>1 or(R[t][0]-R[i][0])*s>0):c.append((i,t))
 return c
def P(b,m):
 p=m[0];v=b[p];b[p]=0;cp=0
 for t in m[1:]:
  o=B.get((p,t))
  if o is not None:cp=1;b[o]=0
  p=t
 b[p]=v
 if abs(v)==1 and p//4 in(0,7):b[p]=2*v
 return cp
def Z(m):return (m[0],m[1])in B
def V(b,s,q):
 z=0
 for i,v in enumerate(b):
  if not v:continue
  a=abs(v);g=1 if v>0 else -1;r,c=R[i]
  if a==1:
   u=r if g>0 else 7-r
   z+=g*(100+4*u+(7-abs(2*c-7))//2)
   if q<12 and r==(0 if g>0 else 7):z+=g*8
  else:z+=g*(200+3*(7-abs(2*r-7)-abs(2*c-7))//2)
 z+=s*6
 if q>28:z=z*(44-q)//16
 return z if s>0 else -z
T={};Q=[0]*96;H={};C=0;L=0
class Stop(Exception):pass
def O(b,m,tm,p):
 z=0
 if m==tm:z+=10**12
 if Z(m):
  z+=3000;q=m[0]
  for t in m[1:]:
   o=B[q,t];z+=100 if abs(b[o])==1 else 150;q=t
 else:
  z+=H.get(m,0)
  if m==Q[p]:z+=700
 v=b[m[0]]
 if abs(v)==1 and m[-1]//4 in(0,7):z+=800
 return z
def W(b,s,q,d,a,be,pl):
 global C
 C+=1
 if C>L:raise Stop
 if q>=40:return 0
 key=(tuple(b),s,q);e=T.get(key);tm=None
 if e:
  dd,fl,val,tm=e
  if dd>=d and(fl==0 or fl==1 and val<=a or fl==2 and val>=be):return val
 ms=G(b,s)
 if not ms:return -MT+pl
 if d<=0 and not Z(ms[0]):return V(b,s,q)
 ms.sort(key=lambda m:O(b,m,tm,pl),reverse=True)
 oa=a;best=ms[0]
 for m in ms:
  nb=b[:];cp=P(nb,m)
  v=-W(nb,-s,0 if cp else q+1,d-1,-be,-a,pl+1)
  if v>a:
   a=v;best=m
   if a>=be:
    if not cp:H[m]=H.get(m,0)+d*d;Q[pl]=m
    break
 if a>=be:fl=2
 elif a>oa:fl=0
 else:fl=1
 if abs(a)<MT-1000:T[key]=(d,fl,a,best)
 return a
def M(b,s,q):
 global C,L,T
 ms=G(b,s)
 if not ms:return None
 if len(ms)==1:return ms[0]
 n=sum(v!=0 for v in b)
 L=min(24000,9000+max(0,24-n)*1350)
 T={};C=0;ans=ms[0]
 for d in range(1,40):
  try:
   W(b,s,q,d,-INF,INF,0)
   e=T.get((tuple(b),s,q))
   if e:ans=e[3]
  except Stop:break
 return ans
def NM(x):
 y=x.lower().replace('-','').replace('x','').replace('*','').replace(' ','')
 return tuple(S[y[i:i+2]] for i in range(0,len(y),2))
def FB(legal):
 cp=[]
 for x in legal:
  try:
   y=NM(x)
   if (y[0],y[1])in B:cp.append((len(y),x))
  except Exception:pass
 return max(cp)[1] if cp else legal[0] if legal else ''
def go(pos,legal):
 p=pos.split();b=[{'.':0,'b':1,'B':2,'w':-1,'W':-2}[c] for c in p[0]]
 s=1 if p[1]=='b' else -1;q=int(p[2])
 m=M(b,s,q)
 if m is None:return FB(legal)
 z=''.join(A[i] for i in m)
 if z in legal:return z
 try:
  y=NM(z)
  for x in legal:
   try:
    if NM(x)==y:return x
   except Exception:pass
 except Exception:pass
 return FB(legal)
def J2(p,d):
 r=U.Request(E+p,json.dumps(d).encode(),{'Content-Type':'application/json'})
 return json.load(U.urlopen(r))
while 1:
 g=J2('/game',{})
 while g.get('status')=='your_move':
  legal=g.get('legal_moves',[])
  try:m=go(g['position'],legal)
  except Exception:m=FB(legal)
  g=J2('/move',{'game':g['game'],'move':m})
 if g.get('status')=='done':break
