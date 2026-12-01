import json,os,sys,urllib.request
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
S=[-1]*128;J=[-1]*128
for q in range(32):
 r=q//4;f=(q%4)*2+r%2
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[q*4+d]=x*4+y//2
  x,y=r+2*a,f+2*b
  if 0<=x<8 and 0<=y<8:J[q*4+d]=x*4+y//2
MP=[0]*32;KP=[0]*32;AV=[0,0,2,4,7,11,16,0]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;MP[q]=AV[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(1 if f in(0,7) else 0)+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0);KP[q]=3*(min(f,7-f)+min(r,7-r))-6
def nm(q):
 r=q//4;return chr(97+(q%4)*2+r%2)+str(r+1)
def sq(t):return (int(t[1])-1)*4+(ord(t[0])-97)//2
def tx(p):return ''.join(nm(x) for x in p)
def parse(p):
 w=p.split();b=[0]*32
 for i,c in enumerate(w[0]):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(c,0)
 return b,1 if w[1]=='b' else -1
TT={};N=0;LIM=16000
class A(Exception):pass
def jumps(b,s,cur,pc,path,out):
 any=False
 for d in range(4) if abs(pc)==2 else ((0,1) if s>0 else (2,3)):
  l=J[cur*4+d]
  if l<0 or b[l]:continue
  m=S[cur*4+d]
  if b[m]*s>=0:continue
  any=True;v=b[m];b[m]=0;path.append(l)
  if abs(pc)==1 and ((s>0 and l>=28) or (s<0 and l<4)):out.append(tuple(path))
  else:jumps(b,s,l,pc,path,out)
  path.pop();b[m]=v
 if not any and len(path)>1:out.append(tuple(path))
def gen(b,s):
 out=[]
 for i,p in enumerate(b):
  if p*s<=0:continue
  b[i]=0;jumps(b,s,i,p,[i],out);b[i]=p
 if out:return out
 for i,p in enumerate(b):
  if p*s<=0:continue
  for d in range(4) if abs(p)==2 else ((0,1) if s>0 else (2,3)):
   t=S[i*4+d]
   if t>=0 and not b[t]:out.append((i,t))
 return out
def ev(b,s):
 t=0;m=0;n=0
 for i,p in enumerate(b):
  if not p:continue
  n+=1
  if p>0:m+=100 if p==1 else 130;t+= (100 if p==1 else 130)+(MP[i] if p==1 else KP[i])
  else:m-=100 if p==-1 else 130;t-= (100 if p==-1 else 130)+(MP[31-i] if p==-1 else KP[31-i])
 return (t+int(m*(24-n)/96))*s
def apply(b,mv,s):
 f=mv[0];pc=b[f];b[f]=0;c=[]
 for a,z in zip(mv,mv[1:]):
  if abs(a//4-z//4)==2:
   for d in range(4):
    if J[a*4+d]==z:c.append((S[a*4+d],b[S[a*4+d]]));b[S[a*4+d]]=0;break
 np=pc*2 if abs(pc)==1 and ((s>0 and mv[-1]>=28) or (s<0 and mv[-1]<4)) else pc
 b[mv[-1]]=np;return (f,pc,c,mv[-1])
def undo(b,u,s):
 f,pc,c,t=u;b[t]=0;b[f]=pc
 for q,v in c:b[q]=v
def srch(b,s,d,al,be,pl):
 global N;N+=1
 if N>LIM:raise A
 k=(tuple(b),s,d);e=TT.get(k)
 if e:
  v,fl=e
  if fl==0:return v
  if fl==1 and v>=be:return v
  if fl==2 and v<=al:return v
 mv=gen(b,s)
 if not mv:return -100000+pl
 if d<=0:
  cp=[x for x in mv if abs(x[1]//4-x[0]//4)==2]
  if not cp:return ev(b,s)
  best=ev(b,s)
  if best>=be:return best
  al=max(al,best);mv=cp
 else:best=-10**9
 oa=al;mv.sort(key=lambda x:(0 if abs(x[1]//4-x[0]//4)==2 else 1,-len(x)))
 for x in mv:
  u=apply(b,x,s);v=-srch(b,-s,d-1,-be,-al,pl+1);undo(b,u,s)
  if v>best:best=v
  if v>al:al=v
  if al>=be:break
 TT[k]=(best,1 if best>=be else 2 if best<=oa else 0);return best
def choose(b,s,legal):
 mp={tx(m):m for m in gen(b,s)};ms=[]
 for t in legal:
  m=mp.get(t)
  if m is None:m=tuple(sq(t[i:i+2]) for i in range(0,len(t),2))
  ms.append((t,m))
 if len(ms)==1:return ms[0][0]
 global N;N=0;TT.clear();best=ms[0][0]
 for d in range(1,9):
  try:
   al=-10**9;cb=best;cv=-10**9
   for t,m in sorted(ms,key=lambda x:0 if x[0]==best else 1):
    u=apply(b,m,s);v=-srch(b,-s,d-1,-10**9,-al,1);undo(b,u,s)
    if v>cv:cv=v;cb=t
    if v>al:al=v
   best=cb
  except A:break
 return best
def post(p,body):
 q=urllib.request.Request(E+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(p)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,s=parse(g["position"]);g=post("/move",{"game":g["game"],"move":choose(b,s,g["legal_moves"])})
 print(g['game'],g['outcome'],file=sys.stderr)
print(g.get('wins'),g.get('draws'),g.get('losses'),file=sys.stderr)
