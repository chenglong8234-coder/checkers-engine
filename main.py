import json,os,sys,urllib.request as R,urllib.error as E
S=[];J=[]
for s in range(32):
 r=s//4;f=s%4*2+r%2
 for d,e in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=r+d;b=f+e;S.append(a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 else -1);a+=d;b+=e;J.append(a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 else -1)
P=[]
for s in range(32):
 r=s//4;f=s%4*2+r%2;P.append(r*3+(2 if 2<=f<=5 else 0)+(3 if r==0 else 0))
N=0;BUD=20000
class A(Exception):pass
def gen(B,W,K,t):
 me=B if t==0 else W;fo=W if t==0 else B;oc=B|W;R=[]
 def cx(b,w,k,s,kg,cn):
  f=0;f2=w if t==0 else b;o2=b|w
  for d in((0,1,2,3) if kg else (0,1) if t==0 else (2,3)):
   j=J[s*4+d]
   if j>=0 and (f2>>S[s*4+d])&1 and not (o2>>j)&1:
    f=1;o=S[s*4+d]
    if t==0:nb=(b^(1<<s))|(1<<j);nw=w^(1<<o)
    else:nw=(w^(1<<s))|(1<<j);nb=b^(1<<o)
    cr=(j>=28) if t==0 else (j<4)
    if kg:cx(nb,nw,(k^(1<<s))|(1<<j),j,1,cn+1)
    elif cr:R.append((10*cn+15,nb,nw,k|(1<<j)))
    else:cx(nb,nw,k,j,0,cn+1)
  if not f and cn:R.append((10*cn,b,w,k))
 m=me
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;cx(B,W,K,s,(K>>s)&1,0)
 if R:R.sort(reverse=True);return R,len(R)
 m=me
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;kg=(K>>s)&1
  for d in((0,1,2,3) if kg else (0,1) if t==0 else (2,3)):
   j=S[s*4+d]
   if j>=0 and not (oc>>j)&1:
    if t==0:nb=(B^(1<<s))|(1<<j);nw=W
    else:nw=(W^(1<<s))|(1<<j);nb=B
    cr=(j>=28) if t==0 else (j<4)
    nk=(K^(1<<s))|(1<<j) if kg else (K|(1<<j) if cr else K)
    R.append((5 if cr else 0,nb,nw,nk))
 R.sort(reverse=True);return R,0
def sc(b,kb,mr):
 mn=b&~kb;kg=b&kb;mt=100*mn.bit_count()+175*kg.bit_count();v=mt;m=mn
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;v+=P[31-s] if mr else P[s]
 return v,mt
def ev(B,W,K,t):
 a,x=sc(B,B&K,0);c,y=sc(W,W&K,1);d=a-c
 if t:d=-d
 m=x-y
 if t:m=-m
 return d+m*(24-(B|W).bit_count())//96
def sr(B,W,K,t,d,a,b,pl):
 global N
 N+=1
 if N>BUD:raise A
 ms,nc=gen(B,W,K,t)
 if not ms:return -10000+pl
 if d<=0 and nc==0:return ev(B,W,K,t)
 bs=-10**9
 for _,B2,W2,K2 in (ms[:nc] if d<=0 else ms):
  v=-sr(B2,W2,K2,1-t,d-1,-b,-a,pl+1)
  if v>bs:bs=v
  if bs>a:a=bs
  if a>=b:break
 return bs
def ix(n):
 r=ord(n[1])-49;f=ord(n[0])-97
 return r*4+(f-r%2)//2
MD={7:0,9:1,-9:2,-7:3}
def ap(B,W,K,t,sq):
 s=sq[0]
 if t==0:B^=1<<s
 else:W^=1<<s
 for a,b in zip(sq,sq[1:]):
  if abs(b-a)>6:
   o=S[a*4+MD[b-a]]
   if t==0:W^=1<<o
   else:B^=1<<o
 e=sq[-1];cr=(e>=28) if t==0 else (e<4);kg=(K>>s)&1
 if t==0:B|=1<<e
 else:W|=1<<e
 if kg:K=(K^(1<<s))|(1<<e)
 elif cr:K|=1<<e
 return B,W,K
def ch(g):
 p=g["position"].split();B=W=K=0
 for i,c in enumerate(p[0]):
  if c=='b':B|=1<<i
  elif c=='B':B|=1<<i;K|=1<<i
  elif c=='w':W|=1<<i
  elif c=='W':W|=1<<i;K|=1<<i
 t=0 if p[1]=='b' else 1;lg=g["legal_moves"]
 if len(lg)==1:return lg[0]
 rm=[]
 for mv in lg:
  sq=[ix(mv[i:i+2]) for i in range(0,len(mv),2)]
  B2,W2,K2=ap(B,W,K,t,sq);rm.append((mv,B2,W2,K2))
 global N
 N=0;bst=rm[0][0]
 for d in range(1,30):
  try:
   cb=-10**9;cm=None
   for mv,B2,W2,K2 in rm:
    v=-sr(B2,W2,K2,1-t,d-1,-10**9,10**9,1)
    if v>cb:cb=v;cm=mv
   bst=cm
  except A:break
 return bst
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
def post(p,b):
 q=R.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with R.urlopen(q) as r:return json.load(r)
 except E.HTTPError as e:
  if e.code==400:return None
  sys.exit(f"{p}: HTTP {e.code} {e.read().decode(errors='replace')}")
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  h=post("/move",{"game":g["game"],"move":ch(g)})
  if h is None:h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if h is None:sys.exit("refused")
  g=h
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
