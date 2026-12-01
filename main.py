import json,os,sys,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
NB=[]
for i in range(32):
 r,k=i>>2,i&3;f=2*k+(r&1);e=[]
 for df,dr in((-1,1),(1,1),(-1,-1),(1,-1)):
  nf,nr=f+df,r+dr
  e.append(nr*4+(nf-(nr&1))//2 if 0<=nf<8 and 0<=nr<8 else -1)
 NB.append(e)
MP=[5,7,7,5,2,4,4,2,3,6,6,3,5,9,9,5,8,13,13,8,13,20,20,13,20,28,28,20,0,0,0,0]
KP=[0,2,2,0,2,5,5,2,2,6,6,2,3,8,8,3,3,8,8,3,2,6,6,2,2,5,5,2,0,2,2,0]
EV=[[0]*32,[100+x for x in MP],[155+x for x in KP],[-100-MP[31-i]for i in range(32)],[-155-KP[31-i]for i in range(32)]]
TR={'.':0,'b':1,'B':2,'w':3,'W':4}
def ds(p):return(0,1)if p==1 else(2,3)if p==3 else(0,1,2,3)
def crown(p,e):return 2 if p==1 and e>27 else 4 if p==3 and e<4 else p
def caps(b,s,p,sd,path,tk,out):
 f=0
 for d in ds(p):
  m=NB[s][d]
  if m<0:continue
  l=NB[m][d]
  if l<0 or b[l]:continue
  q=b[m]
  if not q or(q>2)!=(sd==0):continue
  b[m]=0;b[s]=0
  np=crown(p,l)
  b[l]=np;path.append(l);tk.append(m)
  if np!=p or not caps(b,l,np,sd,path,tk,out):out.append((tuple(path),tuple(tk)))
  path.pop();tk.pop();b[l]=0;b[s]=p;b[m]=q;f=1
 return f
def legal(b,sd):
 out=[]
 for s in range(32):
  p=b[s]
  if p and(p<3)==(sd==0):caps(b,s,p,sd,[s],[],out)
 if out:return out
 for s in range(32):
  p=b[s]
  if not p or(p<3)!=(sd==0):continue
  for d in ds(p):
   t=NB[s][d]
   if t>=0 and not b[t]:out.append(((s,t),()))
 return out
CE=0;CD=0;CT=0
def do(b,mv):
 global CE,CD,CT
 path,tk=mv;p=b[path[0]];b[path[0]]=0
 CE-=EV[p][path[0]]
 sv=[b[t]for t in tk]
 for t in tk:
  q=b[t];CE-=EV[q][t];CT-=1;CD+=1 if q>2 else -1;b[t]=0
 e=path[-1];np=crown(p,e)
 b[e]=np;CE+=EV[np][e]
 return p,sv
def undo(b,mv,u):
 global CE,CD,CT
 path,tk=mv;p,sv=u;e=path[-1];np=crown(p,e)
 CE-=EV[np][e];b[e]=0;b[path[0]]=p;CE+=EV[p][path[0]]
 for t,ch in zip(tk,sv):
  b[t]=ch;CE+=EV[ch][t];CT+=1;CD-=1 if ch>2 else -1
def iev(b):
 s=0;d=0;t=0
 for i,p in enumerate(b):
  s+=EV[p][i]
  if p:t+=1;d+=1 if p<3 else -1
 return s,d,t
ND=0;BUD=12000;TT={}
class TO(Exception):pass
def okey(m):
 return(-len(m[1]),-(m[0][-1]>27 or m[0][-1]<4))
def sr(b,sd,dep,a,be,nc,ply):
 global ND;ND+=1
 if ND>BUD:raise TO
 if nc>=40:return 0
 mv=legal(b,sd)
 if not mv:return -99999+ply
 ic=bool(mv[0][1])
 if dep<=0 and not ic:
  v=CE+CD*(24-CT);return v if sd==0 else -v
 key=None;ent=None
 if dep>=3:
  key=(bytes(b),sd,nc)
  ent=TT.get(key)
  if ent and ent[0]>=dep:
   if ent[1]==0:return ent[2]
   if ent[1]==1:a=max(a,ent[2])
   else:be=min(be,ent[2])
   if a>=be:return ent[2]
 mv.sort(key=okey)
 if ent and ent[3]in mv:
  mv.remove(ent[3]);mv.insert(0,ent[3])
 a0=a;bs=-10**9;bm=mv[0]
 for m in mv:
  u=do(b,m)
  s=-sr(b,1-sd,dep if ic else dep-1,-be,-a,0 if ic else nc+1,ply+1)
  undo(b,m,u)
  if s>bs:bs=s;bm=m
  if s>a:a=s
  if a>=be:break
 if key:TT[key]=(dep,2 if bs<=a0 else 1 if bs>=be else 0,bs,bm)
 return bs
def choose(b,sd,nc):
 global ND,CE,CD,CT
 mv=legal(b,sd)
 if len(mv)==1:return mv[0]
 if len(TT)>150000:TT.clear()
 CE,CD,CT=iev(b)
 mv.sort(key=okey);best=mv[0]
 for dep in(2,4,6,8,10,12):
  ND=0;bs=-10**9;a=-10**9;bm=best
  try:
   for m in mv:
    u=do(b,m)
    s=-sr(b,1-sd,dep-1,-10**9,-a,0 if m[1]else nc+1,1)
    undo(b,m,u)
    if s>bs:bs=s;bm=m
    if s>a:a=s
   best=bm;mv.sort(key=lambda m:m!=best)
  except TO:break
 return best
def nm(i):
 r=i>>2;return"abcdefgh"[2*(i&3)+(r&1)]+str(r+1)
def mstr(mv):return''.join(nm(i)for i in mv[0])
while True:
 g=post('/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':
  pos=g['position'].split()
  b=[TR[c]for c in pos[0]];sd=0 if pos[1]=='b'else 1;nc=int(pos[2])
  mv=choose(b,sd,nc);s=mstr(mv)
  if s not in g['legal_moves']:
   mp={mstr(m):m for m in legal(b,sd)}
   cd=[x for x in g['legal_moves']if x in mp]
   s=max(cd,key=lambda x:len(mp[x][1]))if cd else g['legal_moves'][0]
  g=post('/move',{'game':g['game'],'move':s})
 print(g['game'],g['outcome'],file=sys.stderr)
