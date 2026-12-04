import json,os,sys,urllib.request as R
Z=range(32);RC=[(i//4,(i%4)*2+i//4%2) for i in Z]
def sq(r,f):return r*4+f//2 if 0<=r<8>0<=f<8 else -1
D=[0,(1,),(-1,1),(-1,),(-1,1)]
MD=[-1]*1024;PS=[0]*5;NB=[0]*5;JU=[0]*5;P4=(1,2,3,4);I=10**9
for p in P4:NB[p]=[[]for i in Z];JU[p]=[[]for i in Z]
for i in Z:
 r,f=RC[i]
 for dr in-1,1:
  for df in-1,1:
   a=sq(r+dr,f+df);b=sq(r+2*dr,f+2*df)
   if a>=0:
    for p in P4:
     if dr in D[p]:
      NB[p][i].append(a)
      if b>=0:JU[p][i].append((a,b))
   if a>=0<=b:MD[i*32+b]=a
for p in P4:
 PS[p]=t=[]
 for r,f in RC:
  cn=6-abs(3.5-f);a=r if p==1 else 7-r
  t.append(100+a*7+cn+9*(a==0) if p%2 else 170+cn*2)
def far(p,i):return p%2 and RC[i][0]==7*(p==1)
def caps(bd,i,p,s,path,out):
 f=0
 for mid,land in JU[p][i]:
  if not bd[land] and bd[mid] and (bd[mid]<3)==s:
   f=1;v=bd[mid];bd[i]=0;bd[mid]=0;bd[land]=p;path.append(land)
   if far(p,land):out.append(tuple(path))
   elif not caps(bd,land,p,s,path,out):out.append(tuple(path))
   path.pop();bd[i]=p;bd[mid]=v;bd[land]=0
 return f
def gen(bd,s):
 o=[];q=[]
 for i in Z:
  p=bd[i]
  if p and (p<3)!=s:
   for mid,land in JU[p][i]:
    if not bd[land] and bd[mid] and (bd[mid]<3)==s:caps(bd,i,p,s,[i],o);break
   for a in NB[p][i]:
    if not bd[a]:q.append((i,a))
 return o and (o,1) or (q,0)
def apply(bd,m):
 b=bd[:];p=b[m[0]];b[m[0]]=0;c=0
 for k in range(len(m)-1):
  md=MD[m[k]*32+m[k+1]]
  if md>=0:b[md]=0;c=1
 if far(p,m[-1]):p+=1
 b[m[-1]]=p;return b,c
def ev(bd):
 s=0;t=0
 for i in Z:
  p=bd[i]
  if not p:continue
  mb=0
  for a in NB[p][i]:mb+=not bd[a]
  t+=1;v=PS[p][i]+mb*(4+2*(p%2==0))
  s+=v if p<3 else -v
 return s+(s//100)*((24-t)//6)
Ab=Exception;TT={};KI={};HI={};ND=[0]
def order(bd,ms,ply,tm):
 def sc(m):
  v=10**6*(m==tm);p=bd[m[0]]
  for k in range(len(m)-1):
   md=MD[m[k]*32+m[k+1]]
   if md>=0:v+=PS[bd[md]][md]*8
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
  e=ev(bd);return e if not s else -e
 key=(bytes(bd),s);tm=None;e=TT.get(key)
 if e and e[0]>=d and ply:
  _,val,fl,tm=e
  if fl==0:return val
  if fl==1:al=max(al,val)
  else:be=min(be,val)
  if al>=be:return val
 elif e:tm=e[3]
 best=-I;bm=ms[0];a0=al;f=1;i=0
 for m in order(bd,ms,ply,tm):
  nb,c=apply(bd,m);nn=0 if c else nc+1;i+=1
  if f:v=-srch(nb,1-s,nn,pl,d-1,-be,-al,ply+1);f=0
  else:
   r=1 if i>3 and d>2 and not c else 0
   v=-srch(nb,1-s,nn,pl,d-1-r,-al-1,-al,ply+1)
   if al<v<be:v=-srch(nb,1-s,nn,pl,d-1,-be,-al,ply+1)
  if v>best:best,bm=v,m
  if v>al:al=v
  if al>=be:
   KI[ply]=m;HI[(m[0],m[-1])]=HI.get((m[0],m[-1]),0)+d*d;break
 TT[key]=(d,best,2 if best<=a0 else 1 if best>=be else 0,bm)
 return best
def nm(m):return "".join("abcdefgh"[RC[i][1]]+str(RC[i][0]+1) for i in m)
def choose(pos,legal,plies):
 if len(legal)==1:return legal[0]
 q=pos.split();s=q[1]!="b";nc=int(q[2])
 bd=list(map(".bBwW".index,q[0]))
 global B;B=16000+(24-sum(map(bool,bd)))*640
 cand=[m for m in gen(bd,s)[0] if nm(m) in legal]
 if not cand:return legal[0]
 if len(cand)==1:return nm(cand[0])
 TT.clear();KI.clear();HI.clear();ND[0]=0;best=cand[0]
 for d in range(1,16):
  try:
   al=-I;bm=cand[0];f=1
   for m in order(bd,cand,0,best):
    nb,c=apply(bd,m);nn=0 if c else nc+1
    if f:v=-srch(nb,1-s,nn,plies,d-1,-I,-al,1);f=0
    else:
     v=-srch(nb,1-s,nn,plies,d-1,-al-1,-al,1)
     if v>al:v=-srch(nb,1-s,nn,plies,d-1,-I,-al,1)
    if v>al:al,bm=v,m
   best=bm
   if ND[0]>B//2:break
  except Ab:break
 return nm(best)
def post(p,b):
 try:return json.load(R.urlopen(R.Request(os.environ["MAKEFUN_ENV_URL"]+p,json.dumps(b).encode(),{"content-type":"application/json"})))
 except:sys.exit(1)
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  L=g["legal_moves"]
  try:mv=choose(g["position"],L,g.get("plies",0))
  except:mv=L[0]
  g=post("/move",{"game":g["game"],"move":mv})
