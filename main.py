import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"Content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
ADJ=[]
for sq in range(32):
 rk,sl=divmod(sq,4);fl=2*sl+(rk&1);row=[]
 for df,dr in((-1,1),(1,1),(-1,-1),(1,-1)):
  f2,r2=fl+df,rk+dr
  row.append(r2*4+(f2-(r2&1))//2 if 0<=f2<8 and 0<=r2<8 else -1)
 ADJ.append(row)
MAN=[5,7,7,5,2,4,4,2,3,6,6,3,5,9,9,5,8,13,13,8,13,20,20,13,20,28,28,20,0,0,0,0]
KNG=[0,2,2,0,2,5,5,2,2,6,6,2,3,8,8,3,3,8,8,3,2,6,6,2,2,5,5,2,0,2,2,0]
VAL=[[0]*32,[100+x for x in MAN],[155+x for x in KNG],[-100-MAN[31-i] for i in range(32)],[-155-KNG[31-i] for i in range(32)]]
CODE={'.':0,'b':1,'B':2,'w':3,'W':4}
def ds(pc):return(0,1)if pc==1 else(2,3)if pc==3 else(0,1,2,3)
def crown(pc,sq):return 2 if pc==1 and sq>27 else 4 if pc==3 and sq<4 else pc
def jmp(bd,sq,pc,side,path,tk,out):
 f=0
 for d in ds(pc):
  mid=ADJ[sq][d]
  if mid<0:continue
  land=ADJ[mid][d]
  if land<0 or bd[land]:continue
  vic=bd[mid]
  if not vic or(vic>2)!=(side==0):continue
  bd[mid]=0;bd[sq]=0;npc=crown(pc,land);bd[land]=npc
  path+=[land];tk+=[mid]
  if npc!=pc or not jmp(bd,land,npc,side,path,tk,out):out.append((tuple(path),tuple(tk)))
  path.pop();tk.pop();bd[land]=0;bd[sq]=pc;bd[mid]=vic;f=1
 return f
def gen(bd,side):
 caps=[];quiet=[]
 for sq in range(32):
  pc=bd[sq]
  if not pc or(pc<3)!=(side==0):continue
  jmp(bd,sq,pc,side,[sq],[],caps)
  for d in ds(pc):
   t=ADJ[sq][d]
   if t>=0 and not bd[t]:quiet.append(((sq,t),()))
 return caps or quiet
SC=BL=CT=0
def do(bd,mv):
 global SC,BL,CT
 path,tk=mv;pc=bd[path[0]];bd[path[0]]=0;SC-=VAL[pc][path[0]]
 gone=[bd[t] for t in tk]
 for t in tk:
  q=bd[t];SC-=VAL[q][t];CT-=1;BL+=1 if q>2 else -1;bd[t]=0
 npc=crown(pc,path[-1]);bd[path[-1]]=npc;SC+=VAL[npc][path[-1]]
 return pc,gone
def undo(bd,mv,sv):
 global SC,BL,CT
 path,tk=mv;pc,gone=sv;npc=crown(pc,path[-1])
 SC-=VAL[npc][path[-1]];bd[path[-1]]=0;bd[path[0]]=pc;SC+=VAL[pc][path[0]]
 for t,q in zip(tk,gone):
  bd[t]=q;SC+=VAL[q][t];CT+=1;BL-=1 if q>2 else -1
def iev(bd):
 s=d=t=0
 for i,pc in enumerate(bd):
  s+=VAL[pc][i]
  if pc:t+=1;d+=1 if pc<3 else -1
 return s,d,t
ND=0;LIM=13000;TT={}
class TO(Exception):pass
def okey(mv):return(-len(mv[1]),-(mv[0][-1]>27 or mv[0][-1]<4))
def sr(bd,side,dep,a,be,nc,ply):
 global ND;ND+=1
 if ND>LIM:raise TO
 if nc>=40:return 0
 mvs=gen(bd,side)
 if not mvs:return -99999+ply
 ic=bool(mvs[0][1])
 if dep<=0 and not ic:return(SC+BL*(24-CT))*(1-side*2)
 key=(bytes(bd),side,nc);hit=TT.get(key)
 if hit and hit[0]>=dep:
  if hit[1]==0:return hit[2]
  if hit[1]==1:a=max(a,hit[2])
  else:be=min(be,hit[2])
  if a>=be:return hit[2]
 mvs.sort(key=okey)
 if hit and hit[3] in mvs:
  mvs.remove(hit[3]);mvs.insert(0,hit[3])
 a0=a;bs=-10**9;bm=mvs[0]
 for mv in mvs:
  sv=do(bd,mv)
  sc=-sr(bd,1-side,dep if ic else dep-1,-be,-a,0 if ic else nc+1,ply+1)
  undo(bd,mv,sv)
  if sc>bs:bs=sc;bm=mv
  if sc>a:a=sc
  if a>=be:break
 TT[key]=(dep,2 if bs<=a0 else 1 if bs>=be else 0,bs,bm)
 return bs
def pick(bd,side,nc):
 global ND,SC,BL,CT
 mvs=gen(bd,side)
 if len(mvs)==1:return mvs[0]
 if len(TT)>500000:TT.clear()
 SC,BL,CT=iev(bd);mvs.sort(key=okey);best=mvs[0]
 for dep in range(2,15,2):
  ND=0;top=-10**9;a=-10**9;ch=best
  try:
   for mv in mvs:
    sv=do(bd,mv)
    sc=-sr(bd,1-side,dep-1,-10**9,-a,0 if mv[1] else nc+1,1)
    undo(bd,mv,sv)
    if sc>top:top=sc;ch=mv
    if sc>a:a=sc
   best=ch;mvs.sort(key=lambda m:m!=best)
  except TO:break
 return best
def mstr(mv):return"".join("abcdefgh"[2*(i&3)+(i>>2&1)]+str(i//4+1) for i in mv[0])
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  f=g["position"].split()
  bd=[CODE[c] for c in f[0]];side=0 if f[1]=="b" else 1;nc=int(f[2])
  mv=pick(bd,side,nc);s=mstr(mv)
  if s not in g["legal_moves"]:
   mp={mstr(m):m for m in gen(bd,side)}
   s=max((x for x in g["legal_moves"] if x in mp),key=lambda x:len(mp[x][1]),default=g["legal_moves"][0])
  g=post("/move",{"game":g["game"],"move":s})
