import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
RF=[];NM=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;RF.append((r,f));NM.append(chr(97+f)+str(r+1))
def q(r,f):return r*4+(f-(r&1))//2 if 0<=r<8 and 0<=f<8 and not(r+f)%2 else -1
JA,JB,JW,SA,SB,SW=[[[] for _ in range(32)] for _ in range(6)]
for s in range(32):
 r,f=RF[s]
 for dr,df in((-1,-1),(-1,1),(1,-1),(1,1)):
  m=q(r+dr,f+df);l=q(r+2*dr,f+2*df)
  if m>=0:
   B=1<<m;SA[s].append((m,B));(SB if dr>0 else SW)[s].append((m,B))
   if l>=0:L=1<<l;JA[s].append((m,l,B,L));(JB if dr>0 else JW)[s].append((m,l,B,L))
MA=[8,9,12,18,24,30,36,42];KA=[0,3,6,9,6,3,0,0];CF=[0,2,4,6,6,4,2,0]
def evl(bm,bk,wm,wk):
 e=m=c=0
 for b,v,g,k in((bm,100,1,0),(bk,170,1,1),(wm,100,-1,0),(wk,170,-1,1)):
  P=KA if k else MA
  while b:
   x=b&-b;s=x.bit_length()-1;b^=x;r,f=RF[s];e+=g*(v+P[r if g>0 else 7-r]+CF[f]);m+=g*v;c+=1
 return e+(m*(12-c)//8 if c<=12 else 0)
def gen(bm,bk,wm,wk,sd):
 if sd:um,uk,tm,tk=wm,wk,bm,bk;JF=JW;SF=SW;br=0
 else:um,uk,tm,tk=bm,bk,wm,wk;JF=JB;SF=SB;br=7
 oc=bm|bk|wm|wk;en=tm|tk;cp=[]
 def jp(s,kg,oc,e2,pa,cc):
  J=JA[s] if kg else JF[s];f=0
  for m,l,mb,lb in J:
   if mb&e2 and not lb&oc:
    f=1
    if not kg and RF[l][0]==br:cp.append((pa+(l,),cc|mb,1))
    else:jp(l,kg,oc^mb^(1<<s)^lb,e2^mb,pa+(l,),cc|mb)
  if not f and len(pa)>1:cp.append((pa,cc,0))
 for b,kg in((um,0),(uk,1)):
  while b:
   x=b&-b;s=x.bit_length()-1;b^=x;jp(s,kg,oc,en,(s,),0)
 if cp:return cp
 mv=[]
 for b,S,kg in((um,SF,0),(uk,SA,1)):
  while b:
   x=b&-b;s=x.bit_length()-1;b^=x
   for n,nb in S[s]:
    if not nb&oc:mv.append(((s,n),0,RF[n][0]==br and not kg))
 return mv
def ap(bm,bk,wm,wk,sd,m,nc):
 pa,cp,cr=m;s0=pa[0];s1=pa[-1];B=[bm,bk,wm,wk];i=sd*2
 if B[i]>>s0&1:
  B[i]^=1<<s0
  if cr:B[i+1]|=1<<s1
  else:B[i]|=1<<s1
 else:B[i+1]^=1<<s0;B[i+1]|=1<<s1
 j=2-i;B[j]&=~cp;B[j+1]&=~cp
 return B[0],B[1],B[2],B[3],0 if cp else nc+1
TT={};KL=[0]*128;ND=[0];BD=16000
class Ab(Exception):pass
def sr(bm,bk,wm,wk,sd,d,a,be,nc,pl):
 if nc>=40:return 0
 k=bm|bk<<32|wm<<64|wk<<96|sd<<128|nc<<129;t=0
 if d>0:
  e=TT.get(k)
  if e and e[0]>=d and(e[1]==0 or e[1]==1 and e[2]>=be or e[1]==2 and e[2]<=a):return e[2]
  if e:t=e[3]
 ND[0]+=1
 if ND[0]&1023==0 and ND[0]>BD:raise Ab
 mv=gen(bm,bk,wm,wk,sd)
 if not mv:return -100000+pl
 if d<=0:
  v=evl(bm,bk,wm,wk);v=v if sd==0 else -v
  if v>=be or pl>48:return v
  if v>a:a=v
  mv=[m for m in mv if m[1] or m[2]]
  if not mv:return v
 mv.sort(key=lambda m:(m==t)*9+(m==KL[pl])*4+m[1].bit_count()*2+m[2],reverse=True)
 bt=-1000000;bv=mv[0];ao=a
 for m in mv:
  nb,nk,nw,nx,nn=ap(bm,bk,wm,wk,sd,m,nc)
  v=-sr(nb,nk,nw,nx,1-sd,d-1,-be,-a,nn,pl+1)
  if v>bt:bt=v;bv=m
  if v>a:a=v
  if a>=be:
   if not m[1] and pl<128:KL[pl]=m
   break
 if d>0:
  TT[k]=(d,1 if bt>=be else 2 if bt<=ao else 0,bt,bv)
  if len(TT)>300000:TT.clear()
 return bt
def choose(pos,legal):
 p=pos.split();s=p[0];sd=p[1]=='w';nc=int(p[2])
 B=[0]*4
 for i,ch in enumerate(s):
  j="bBwW".find(ch)
  if j>=0:B[j]|=1<<i
 bm,bk,wm,wk=B
 mv=gen(bm,bk,wm,wk,sd);ls=set(legal)
 mv=[m for m in mv if "".join(NM[x] for x in m[0]) in ls]
 if not mv:return legal[0]
 if len(mv)==1:return "".join(NM[x] for x in mv[0][0])
 mv.sort(key=lambda m:(m[1].bit_count(),m[2]),reverse=True)
 ND[0]=0;best=mv[0]
 try:
  for d in range(1,13):
   sc=[0]*len(mv);a=-1000000
   for i,m in enumerate(mv):
    nb,nk,nw,nx,nn=ap(bm,bk,wm,wk,sd,m,nc)
    v=-sr(nb,nk,nw,nx,1-sd,d-1,-1000000,-a,nn,1)
    sc[i]=v
    if v>a:a=v
   o=sorted(range(len(mv)),key=lambda i:-sc[i]);mv=[mv[i] for i in o];best=mv[0]
   if sc[o[0]]>90000:break
 except Ab:pass
 return "".join(NM[x] for x in best[0])
def post(p,b):
 r=u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with u.urlopen(r) as x:return json.load(x)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print("game",g["game"],g["outcome"],g["reason"])
print("done",g.get("wins"),g.get("draws"),g.get("losses"))
