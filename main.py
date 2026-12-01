import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
def post(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as s:return json.load(s)
 except Exception as e:sys.exit(f"{p}: {e}")
F="abcdefgh"
D=((1,1),(1,-1),(-1,1),(-1,-1))
A=[];L=[]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);a=[];l=[]
 for dr,df in D:
  x=r+dr;y=f+df;a.append(x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1)
  x=r+2*dr;y=f+2*df;l.append(x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1)
 A.append(a);L.append(l)
def p(t):
 z=t.split();B=[0,0,0,0]
 for i,ch in enumerate(z[0]):
  v=".bBwW".find(ch)
  if v:B[v-1]|=1<<i
 return B[0],B[1],B[2],B[3],0 if z[1]=='b' else 1
def m(v):return ''.join(F[(x&3)*2+((x>>2)&1)]+str((x>>2)+1) for x in v)
def g(bm,bk,wm,wk,sd):
 B=(bm,bk,wm,wk);oc=bm|bk|wm|wk;ow=(bm|bk) if sd==0 else (wm|wk)
 o=[]
 def J(s,B,pa,cp):
  bm,bk,wm,wk=B;oc=bm|bk|wm|wk;en=(wm|wk) if sd==0 else (bm|bk)
  k=(bk|wk)>>s&1;ds=(0,1,2,3) if k else ((0,1) if sd==0 else (2,3));h=0
  for d in ds:
   a=A[s][d];l=L[s][d]
   if a>=0 and en>>a&1 and l>=0 and not oc>>l&1:
    h=1
    if not k and ((sd==0 and l>>2==7) or (sd==1 and l>>2==0)):o.append((pa+(l,),cp+(a,)))
    else:J(l,P(B,((s,l),(a,)),sd),pa+(l,),cp+(a,))
  if not h and cp:o.append((pa,cp))
 x=ow
 while x:
  b=x&-x;s=b.bit_length()-1;x^=b;J(s,B,(s,),())
 if not o:
  x=ow
  while x:
   b=x&-x;s=b.bit_length()-1;x^=b
   k=(bk|wk)>>s&1;ds=(0,1,2,3) if k else ((0,1) if sd==0 else (2,3))
   for d in ds:
    a=A[s][d]
    if a>=0 and not oc>>a&1:o.append(((s,a),()))
 o.sort(key=lambda v:(-len(v[1]),-(v[0][-1]>>2) if sd==0 else v[0][-1]>>2))
 return o
def P(B,mv,sd):
 bm,bk,wm,wk=B;pa,cp=mv;s=pa[0];e=pa[-1]
 for c in cp:
  t=1<<c
  if sd==0:
   if wm>>c&1:wm&=~t
   else:wk&=~t
  else:
   if bm>>c&1:bm&=~t
   else:bk&=~t
 x=1<<s;y=1<<e
 if sd==0:
  if bk>>s&1:bk&=~x;bk|=y
  elif e>>2==7:bm&=~x;bk|=y
  else:bm&=~x;bm|=y
 else:
  if wk>>s&1:wk&=~x;wk|=y
  elif e>>2==0:wm&=~x;wk|=y
  else:wm&=~x;wm|=y
 return bm,bk,wm,wk
def V(B):
 bm,bk,wm,wk=B;s=(bm.bit_count()-wm.bit_count())*100+(bk.bit_count()-wk.bit_count())*130
 for r in range(8):
  s+=((bm>>4*r&15).bit_count()*r-(wm>>4*r&15).bit_count()*(7-r))*4
 s+=((bm&15).bit_count()-(wm>>28&15).bit_count())*3+((bm&0x666600).bit_count()-(wm&0x666600).bit_count())*3+((bk&0x666600).bit_count()-(wk&0x666600).bit_count())*2
 return s
N=[0];T={};LIM=20000
class X(Exception):pass
def S(B,sd,d,a,b):
 N[0]+=1
 if N[0]>LIM:raise X
 if d<=0:return Q(B,sd,a,b)
 t=T.get((B,sd))
 if t and t[0]>=d:return t[1]
 ms=g(*B,sd)
 if not ms:return-10000-d
 o=a;v=-10**9
 for mv in ms:
  x=-S(P(B,mv,sd),1-sd,d-1,-b,-a)
  if x>v:v=x
  if x>a:a=x
  if a>=b:break
 if o<v<b:T[(B,sd)]=(d,v)
 return v
def Q(B,sd,a,b):
 N[0]+=1
 if N[0]>LIM:raise X
 ms=g(*B,sd)
 if not ms:return-10000
 v=V(B) if sd==0 else -V(B)
 if v>=b:return b
 if v>a:a=v
 for mv in ms:
  if not mv[1]:break
  x=-Q(P(B,mv,sd),1-sd,-b,-a)
  if x>a:a=x
  if a>=b:break
 return a
def Y(B,sd):
 ms=g(*B,sd)
 if len(ms)==1:return ms[0]
 bs=ms[0]
 for d in range(1,40):
  N[0]=0
  ms.remove(bs);ms.insert(0,bs)
  try:
   a=-10**9;bv=-10**9;cu=bs
   for mv in ms:
    v=-S(P(B,mv,sd),1-sd,d-1,-10**9,-a)
    if v>bv:bv=v;cu=mv
    if v>a:a=v
   bs=cu
  except X:break
 return bs
while True:
 z=post("/game",{})
 if z["status"]=="done":break
 while z["status"]=="your_move":
  bm,bk,wm,wk,sd=p(z["position"])
  z=post("/move",{"game":z["game"],"move":m(Y((bm,bk,wm,wk),sd)[0])})
 print(f"game {z['game']}: {z['outcome']} by {z['reason']}",file=sys.stderr)
print(f"done: {z.get('wins')} won, {z.get('draws')} drawn, {z.get('losses')} lost",file=sys.stderr)
