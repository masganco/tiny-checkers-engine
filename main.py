import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
RF=[(i//4,(i%4)*2+(i//4)%2) for i in range(32)]
DR=(1,1,-1,-1);DF=(-1,1,-1,1)
def qi(r,f): return r*4+f//2 if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
ST=[[qi(r+DR[d],f+DF[d]) for d in range(4)] for r,f in RF]
JM=[[None]*4 for _ in range(32)]
for s,(r,f) in enumerate(RF):
 for d in range(4):
  t=ST[s][d]
  JM[s][d]=(t,qi(r+2*DR[d],f+2*DF[d])) if t>=0 else None
AD=(0,0,2,4,7,11,16,0)
MN=[AD[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(1 if f in(0,7) else 0)+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0) for r,f in RF]
KN=[3*(min(f,7-f)+min(r,7-r))-6 for r,f in RF]
NM=['abcdefgh'[f]+str(r+1) for r,f in RF]
MATE=100000;INF=MATE+1;BUD=25000
N=[0];LIM=[0];AB=[0];TT={}
def ev(b,w,k,s,MN=MN,KN=KN):
 m=0;p=0;c=0
 x=b
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;c+=1
  if k>>q&1:m+=200;p+=KN[q]
  else:m+=100;p+=MN[q]
 x=w
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;c+=1
  if k>>q&1:m-=200;p-=KN[31-q]
  else:m-=100;p-=MN[31-q]
 v=m+p+m*(24-c)//96
 return v if s==0 else -v
def jp(sq,kg,ds,oc,th,tk,st,pa,out,cr):
 a=0
 for d in ds:
  j=JM[sq][d]
  if not j:continue
  mid,ld=j
  if ld<0 or oc>>ld&1 or not th>>mid&1:continue
  a=1;t=tk|1<<mid
  if not kg and RF[ld][0]==cr:out.append((st,ld,t,pa+(ld,) if pa is not None else None,1))
  else:jp(ld,kg,ds,oc&~(1<<mid),th&~(1<<mid),t,st,pa+(ld,) if pa is not None else None,out,cr)
 if not a and tk:out.append((st,sq,tk,pa,0))
def gn(b,w,k,s,pa):
 us=b if s==0 else w;th=w if s==0 else b;oc=b|w;cp=[]
 x=us
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;kg=k>>q&1
  jp(q,kg,(0,1,2,3) if kg else (0,1) if s==0 else (2,3),oc&~(1<<q),th,0,q,(q,) if pa else None,cp,7 if s==0 else 0)
 if cp:return cp,1
 out=[];x=us
 while x:
  l=x&-x;q=l.bit_length()-1;x^=l;kg=k>>q&1
  for d in (0,1,2,3) if kg else (0,1) if s==0 else (2,3):
   t=ST[q][d]
   if t>=0 and not oc>>t&1:out.append((q,t,0,(q,t) if pa else None,1 if not kg and RF[t][0]==(7 if s==0 else 0) else 0))
 return out,0
def ap(b,w,k,s,m):
 f,t,c,_,r=m;u=1<<f;v=1<<t;n=k&~c
 if k&u:n^=u|v
 elif r:n|=v
 return ((b&~u)|v,w&~c,n) if s==0 else (b&~c,(w&~u)|v,n)
def S(b,w,k,s,q,d,a,be,p,pl):
 N[0]+=1
 if LIM[0] and N[0]>=LIM[0]:AB[0]=1;return 0
 if q>=40:return 0
 mv,cf=gn(b,w,k,s,0)
 if not mv:return -MATE+p
 if p+pl>=400:return 0
 if d<=0 and not cf:return ev(b,w,k,s)+len(mv)
 key=b|(w<<32)|(k<<64)|s<<96|q<<97;e=TT.get(key);tm=None
 if e and e[0]>=d:
  sc,fl,_,tm=e
  if fl==0:return sc
  if fl==1 and sc>=be:return sc
  if fl==2 and sc<=a:return sc
 mv.sort(key=lambda m:(m==tm,m[2].bit_count()*2+(m[2]&k).bit_count(),m[4]),reverse=True)
 bs=-INF;bm=mv[0];a0=a
 for m in mv:
  nb,nw,nk=ap(b,w,k,s,m)
  sc=-S(nb,nw,nk,s^1,0 if m[2] else q+1,d-1,-be,-a,p+1,pl)
  if AB[0]:return 0
  if sc>bs:bs=sc;bm=m
  if sc>a:a=sc
  if a>=be:break
 if len(TT)>300000:TT.clear()
 TT[key]=(d,bs,2 if bs<=a0 else 1 if bs>=be else 0,bm)
 return bs
def root(b,w,k,s,q,pl):
 mv,cf=gn(b,w,k,s,1)
 if len(mv)==1:return mv[0]
 N[0]=0;AB[0]=0;od=mv;bt=mv[0]
 for d in range(1,41):
  LIM[0]=BUD if d>1 else 0;AB[0]=0;al=-INF;sc={}
  for m in od:
   nb,nw,nk=ap(b,w,k,s,m)
   v=-S(nb,nw,nk,s^1,0 if m[2] else q+1,d-1,-INF,-al,1,pl)
   if AB[0]:break
   sc[m]=v
   if v>al:al=v
  if AB[0]:break
  od=sorted(od,key=lambda m:sc.get(m,-INF),reverse=True);bt=od[0]
  if sc.get(bt,0)>=MATE-128:break
 return bt
def post(p,bo):
 r=u.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 with u.urlopen(r) as x:return json.load(x)
def parse(pos):
 f=pos.split();b=w=k=0
 for i,ch in enumerate(f[0]):
  if ch=='b':b|=1<<i
  elif ch=='B':b|=1<<i;k|=1<<i
  elif ch=='w':w|=1<<i
  elif ch=='W':w|=1<<i;k|=1<<i
 return b,w,k,0 if f[1]=='b' else 1,int(f[2])
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,w,k,s,q=parse(g["position"])
  mv=root(b,w,k,s,q,g["plies"])
  txt=''.join(NM[x] for x in mv[3])
  if txt not in(L:=g["legal_moves"]):
   txt=[t for t in L if t[:2]==NM[mv[0]] and t[-2:]==NM[mv[1]]][0]
  g=post("/move",{"game":g["game"],"move":txt})
