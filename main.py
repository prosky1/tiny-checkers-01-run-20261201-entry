import json,os,sys,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh";B=0
RC=[(i//4,(i%4)*2+i//4%2) for i in range(32)]
def sq(r,f):return r*4+f//2 if 0<=r<8 and 0<=f<8 else -1
ST=[];JU=[]
for i in range(32):
 r,f=RC[i];s=[];j=[]
 for dr in(-1,1):
  for df in(-1,1):
   a=sq(r+dr,f+df);b=sq(r+2*dr,f+2*df)
   if a>=0:s.append((a,dr))
   if a>=0 and b>=0:j.append((a,b,dr))
 ST.append(s);JU.append(j)
V=(0,100,300,100,300);D={1:(1,),3:(-1,),2:(-1,1),4:(-1,1)}
def own(p,s):return p and (p<3)==(s==0)
def far(p,i):
 r=RC[i][0];return p==1 and r==7 or p==3 and r==0
def caps(bd,i,p,s,path,out):
 f=False
 for mid,land,dr in JU[i]:
  if dr in D[p] and bd[land]==0 and bd[mid] and not own(bd[mid],s):
   f=True;v=bd[mid];bd[i]=0;bd[mid]=0;bd[land]=p;path.append(land)
   if far(p,land):out.append(tuple(path))
   elif not caps(bd,land,p,s,path,out):out.append(tuple(path))
   path.pop();bd[i]=p;bd[mid]=v;bd[land]=0
 return f
def gen(bd,s):
 o=[]
 for i in range(32):
  if own(bd[i],s):caps(bd,i,bd[i],s,[i],o)
 if o:return o,1
 for i in range(32):
  p=bd[i]
  if own(p,s):
   for a,dr in ST[i]:
    if dr in D[p] and bd[a]==0:o.append((i,a))
 return o,0
def apply(bd,m):
 b=bd[:];p=b[m[0]];b[m[0]]=0;c=0
 for k in range(len(m)-1):
  a,z=m[k],m[k+1]
  if abs(RC[z][0]-RC[a][0])==2:b[sq((RC[a][0]+RC[z][0])//2,(RC[a][1]+RC[z][1])//2)]=0;c=1
 if far(p,m[-1]):p=2 if p==1 else 4
 b[m[-1]]=p;return b,c
def ev(bd):
 s=0;t=0
 for i in range(32):
  p=bd[i]
  if not p:continue
  t+=1;r,f=RC[i];cn=6-abs(3.5-f);mb=0
  for a,dr in ST[i]:
   if dr in D[p] and bd[a]==0:mb+=1
  if p==1:v=100+r*7+cn+mb*2+(9 if r==0 else 0)
  elif p==3:v=100+(7-r)*7+cn+mb*2+(9 if r==7 else 0)
  else:v=300+cn*2+mb*2
  s+=v if p<3 else -v
 return s+(s//100)*((24-t)//6) if t<24 else s
class Ab(Exception):pass
TT={};KI={};HI={};ND=[0]
def order(bd,ms,ply,tm):
 def sc(m):
  v=1000000 if m==tm else 0;p=bd[m[0]]
  for k in range(len(m)-1):
   a,z=m[k],m[k+1]
   if abs(RC[z][0]-RC[a][0])==2:v+=V[bd[sq((RC[a][0]+RC[z][0])//2,(RC[a][1]+RC[z][1])//2)]]*8
  if far(p,m[-1]):v+=450
  if KI.get(ply)==m:v+=400
  return -(v+HI.get((m[0],m[-1]),0))
 return sorted(ms,key=sc)
def srch(bd,s,nc,pl,d,al,be,ply):
 ND[0]+=1
 if ND[0]>B:raise Ab()
 if nc>=40:return 0
 ms,isc=gen(bd,s)
 if not ms:return -100000+ply
 if pl+ply>=400:return 0
 if d<=0 and not isc:
  e=ev(bd);return e if s==0 else -e
 key=(bytes(bd),s,nc);tm=None;e=TT.get(key)
 if e and e[0]>=d and ply>0:
  _,val,fl,tm=e
  if fl==0:return val
  if fl==1:al=max(al,val)
  else:be=min(be,val)
  if al>=be:return val
 elif e:tm=e[3]
 best=-10**9;bm=ms[0];a0=al
 for m in order(bd,ms,ply,tm):
  nb,c=apply(bd,m);v=-srch(nb,1-s,0 if c else nc+1,pl,d-1,-be,-al,ply+1)
  if v>best:best,bm=v,m
  if v>al:al=v
  if al>=be:
   KI[ply]=m;HI[(m[0],m[-1])]=HI.get((m[0],m[-1]),0)+d*d;break
 TT[key]=(d,best,2 if best<=a0 else 1 if best>=be else 0,bm)
 return best
def nm(m):return "".join(F[RC[i][1]]+str(RC[i][0]+1) for i in m)
def choose(pos,legal,plies):
 if len(legal)==1:return legal[0]
 q=pos.split();s=0 if q[1]=="b" else 1;nc=int(q[2]) if len(q)>2 else 0
 mp={".":0,"b":1,"B":2,"w":3,"W":4};bd=[mp[c] for c in q[0]]
 global B;B=10000+(24-sum(map(bool,bd)))*400
 ms,_=gen(bd,s);ls=set(legal);cand=[m for m in ms if nm(m) in ls]
 if not cand:return legal[0]
 if len(cand)==1:return nm(cand[0])
 TT.clear();KI.clear();HI.clear();ND[0]=0;best=cand[0]
 for d in range(1,16):
  try:
   al=-10**9;bm=cand[0]
   for m in order(bd,cand,0,best):
    nb,c=apply(bd,m);v=-srch(nb,1-s,0 if c else nc+1,plies,d-1,-10**9,-al,1)
    if v>al:al,bm=v,m
   best=bm
   if ND[0]>B//2:break
  except Ab:break
 return nm(best)
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(r) as x:return json.load(x)
 except Exception:sys.exit(1)
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:mv=choose(g["position"],g["legal_moves"],g.get("plies",0))
  except Exception:mv=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":mv})
