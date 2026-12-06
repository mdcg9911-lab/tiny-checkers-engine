import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
def P(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return json.load(x)
 except:raise
ST=[[] for _ in range(32)];FB=[[] for _ in range(32)];FW=[[] for _ in range(32)];JT=[[] for _ in range(32)];JB=[[] for _ in range(32)];JW=[[] for _ in range(32)]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2,f2=r+dr,f+df
  if 0<=r2<8 and 0<=f2<8 and (r2+f2)%2==0:
   j=r2*4+(f2-r2%2)//2;ST[i].append(j)
   if dr>0:FB[i].append(j)
   else:FW[i].append(j)
   r3,f3=r+2*dr,f+2*df
   if 0<=r3<8 and 0<=f3<8:
    l=r3*4+(f3-r3%2)//2;JT[i].append((l,j))
    if dr>0:JB[i].append((l,j))
    else:JW[i].append((l,j))
MR=[(7-i//4)*4+3-i%4 for i in range(32)]
PM=[];PK=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;PM.append(r*(r-1)//2+(r>1)+3*(2<=r<=5 and 2<=f<=5)-(f in(0,7))+8*(r==0 and f in(2,6)));PK.append(3*(min(f,7-f)+min(r,7-r))-6)
VL=[130,100,0,100,130]
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:
   jm=JT[i] if abs(p)==2 else (JB[i] if s>0 else JW[i]);jmp(b,i,p,s,jm,[i],[],c)
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p*s>0:
   ds=ST[i] if abs(p)==2 else (FB[i] if s>0 else FW[i])
   for j in ds:
    if not b[j]:m.append(((i,j),()))
 return m
def jmp(b,i,p,s,jm,pa,ca,ou):
 f=0
 for l,j in jm:
  if b[j]*s<0 and not b[l]:
   v=b[j];b[j]=0;b[i]=0;b[l]=p
   if (p==1 and l>27) or (p==-1 and l<4):ou.append((tuple(pa+[l]),tuple(ca+[j])))
   else:jmp(b,l,p,s,JT[l] if abs(p)==2 else (JB[l] if s>0 else JW[l]),pa+[l],ca+[j],ou)
   b[j]=v;b[i]=p;b[l]=0;f=1
 if not f and ca:ou.append((tuple(pa),tuple(ca)))
def app(b,m):
 pa,ca=m;nb=b[:];p=nb[pa[0]];nb[pa[0]]=0
 for j in ca:nb[j]=0
 if p==1 and pa[-1]>27:p=2
 elif p==-1 and pa[-1]<4:p=-2
 nb[pa[-1]]=p;return nb
def evl(b):
 s=0;n=0;m=0
 for i,p in enumerate(b):
  if p:
   n+=1;a=abs(p);t=(PM[i] if a==1 else PK[i]) if p>0 else (PM[MR[i]] if a==1 else PK[MR[i]]);v=VL[p+2]+t;s+=v if p>0 else -v;m+=v-t if p>0 else t-v
 if n<24:s+=m*(24-n)//96
 return s
class X(Exception):pass
TT={};ND=[0];TOT=[0]
def srch(b,s,d,al,be,pl,q):
 ND[0]+=1;TOT[0]+=1
 if ND[0]>CAP[0]:raise X
 if q>=40:return 0
 k=(tuple(b),s,q);t=TT.get(k);tm=None
 if t and t[0]>=d:
  if t[2]==0 or(t[2]==1 and t[1]>=be)or(t[2]==2 and t[1]<=al):return t[1]
  tm=t[3]
 mv=gen(b,s)
 if not mv:return -10000+pl
 if d==0:return qui(b,s,al,be,pl,mv,q)
 mv=ordr(b,mv,tm)
 bs=-10**9;bm=mv[0];ao=al
 for m in mv:
  sc=-srch(app(b,m),-s,d-1,-be,-al,pl+1,0 if m[1] else q+1)
  if sc>bs:bs=sc;bm=m
  if sc>al:al=sc
  if al>=be:break
 TT[k]=(d,bs,2 if bs<=ao else (1 if bs>=be else 0),bm)
 if len(TT)>99999:TT.clear()
 return bs
def qui(b,s,al,be,pl,mv,q):
 ND[0]+=1;TOT[0]+=1
 if ND[0]>CAP[0]:raise X
 if q>=40:return 0
 if not mv:return -10000+pl
 st=evl(b)*s
 if st>=be:return be
 if st>al:al=st
 if not mv[0][1]:return al
 for m in ordr(b,mv,None):
  nb=app(b,m);sc=-qui(nb,-s,-be,-al,pl+1,gen(nb,-s),0 if m[1] else q+1)
  if sc>al:al=sc
  if al>=be:break
 return al
def ordr(b,mv,tm):
 def ky(m):
  if m==tm:return -10**6
  if m[1]:return -1000-sum(VL[b[j]+2] for j in m[1])
  p=b[m[0][0]];return -500 if (p==1 and m[0][-1]>27) or (p==-1 and m[0][-1]<4) else 0
 return sorted(mv,key=ky)
CAP=[0]
def root(b,s,q=0):
 mv=gen(b,s)
 if len(mv)==1:return mv[0]
 CAP[0]=[30000,15000,8000][min(TOT[0]//6000000,2)];bs=mv[0]
 for d in range(1,11):
  ND[0]=0
  try:
   al=-10**9;be=10**9;cur=None
   for m in ordr(b,mv,bs if d>1 else None):
    sc=-srch(app(b,m),-s,d-1,-be,-al,1,0 if m[1] else q+1)
    if sc>al:al=sc;cur=m
    if al>=be:break
   if cur is not None:bs=cur
  except X:
   break
 return bs
FL="abcdefgh";MP={".":0,"b":1,"B":2,"w":-1,"W":-2}
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  ps=g["position"];b=[MP[c] for c in ps.split()[0]];s=1 if" b"in ps else -1
  g=P("/move",{"game":g["game"],"move":"".join(FL[(x%4)*2+x//4%2]+str(x//4+1) for x in root(b,s,int(ps.split()[2]))[0])})
