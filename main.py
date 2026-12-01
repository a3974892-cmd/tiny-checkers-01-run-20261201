import json,os,sys,urllib.request
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
ST=[[-1]*4 for _ in range(32)]
JM=[[(-1,-1)]*4 for _ in range(32)]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1)
 for d,(dr,df) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:ST[s][d]=a*4+b//2
  a,b=r+2*dr,f+2*df
  if 0<=a<8 and 0<=b<8:JM[s][d]=(r+dr)*4+(f+df)//2,a*4+b//2
MI=[(7-(s>>2))*4+(s&3) for s in range(32)]
MP=[(s>>2)*4+(2 if s&3 in(1,2) else 0) for s in range(32)]
N=[0]
CAP=20000
TT={}
class AB(Exception):pass
def post(p,b):
 q=urllib.request.Request(E+p,data=json.dumps(b).encode())
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(e)
def caps(B,side,s,king,occ,en,em,path,cm,ck,out):
 d0=0 if king else(0 if side==0 else 2)
 d1=4 if king else(2 if side==0 else 4)
 mv=0
 for d in range(d0,d1):
  o,l=JM[s][d]
  if o>=0 and en>>o&1 and not occ>>l&1:
   mv=1
   no=occ^(1<<s)^(1<<o)^(1<<l);ne=en^(1<<o)
   a,b=(cm|(1<<o),ck) if em>>o&1 else(cm,ck|(1<<o))
   ne2=em^(1<<o) if em>>o&1 else em
   if not king and(l>=28 if side==0 else l<4):out.append((path+(l,),a,b,king))
   else:caps(B,side,l,king,no,ne,ne2,path+(l,),a,b,out)
 if not mv and len(path)>1:out.append((path,cm,ck,king))
def gen(B,side):
 occ=B[0]|B[1]|B[2]|B[3]
 own=B[side*2]|B[side*2+1];en=B[(1-side)*2]|B[(1-side)*2+1]
 out=[];m=own
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b
  caps(B,side,s,(B[side*2+1]>>s)&1,occ,en,B[(1-side)*2],(s,),0,0,out)
 if out:return out,1
 m=own
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b
  kg=(B[side*2+1]>>s)&1
  d0=0 if kg else(0 if side==0 else 2)
  d1=4 if kg else(2 if side==0 else 4)
  for d in range(d0,d1):
   t=ST[s][d]
   if t>=0 and not occ>>t&1:out.append(((s,t),0,0,kg))
 return out,0
def do(B,side,mv):
 pa,cm,ck,kg=mv;f,t=pa[0],pa[-1]
 pm=side*2;pk=pm+1;em=(1-side)*2;ek=em+1
 B[em]^=cm;B[ek]^=ck
 if kg:B[pk]^=(1<<f)|(1<<t)
 elif(side==0 and t>=28)or(side==1 and t<4):B[pm]^=1<<f;B[pk]^=1<<t
 else:B[pm]^=(1<<f)|(1<<t)
def ev(B,side):
 s=0;m=B[0]
 while m:
  b=m&-m;i=b.bit_length()-1;s+=100+MP[i];m^=b
 m=B[1]
 while m:
  b=m&-m;i=b.bit_length()-1;s+=260;m^=b
 m=B[2]
 while m:
  b=m&-m;i=b.bit_length()-1;s-=100+MP[MI[i]];m^=b
 m=B[3]
 while m:
  b=m&-m;i=b.bit_length()-1;s-=260;m^=b
 return s if side==0 else -s
def srch(B,side,dep,al,be,ply,nc):
 N[0]+=1
 if N[0]>CAP:raise AB
 if nc>=40:return 0
 key=(B[0],B[1],B[2],B[3],side)
 e=TT.get(key)
 if e and e[0]>=dep:
  _,sc,fl,_=e
  if fl==0:return sc
  if fl==1:al=max(al,sc)
  else:be=min(be,sc)
  if al>=be:return sc
 mv,cp=gen(B,side)
 if not mv:return -99999+ply
 if dep<=0:
  if not cp:return ev(B,side)
  best=-99999
  for m in mv:
   do(B,side,m);sc=-srch(B,1-side,0,-be,-al,ply+1,0);do(B,side,m)
   if sc>best:best=sc
   if best>al:al=best
   if al>=be:break
  return best
 if e:bm=e[3]
 else:bm=None
 mv.sort(key=lambda m:(m!=bm,-(m[1]|m[2]).bit_count()))
 best=-99999;fl=2;bb=mv[0]
 for m in mv:
  do(B,side,m);sc=-srch(B,1-side,dep-1,-be,-al,ply+1,0 if m[1]|m[2] else nc+1);do(B,side,m)
  if sc>best:best=sc;bb=m
  if best>al:al=best;fl=0
  if al>=be:fl=1;break
 if len(TT)>400000:TT.clear()
 TT[key]=(dep,best,fl,bb)
 return best
def root(B,side,nc):
 mv,cp=gen(B,side)
 if len(mv)==1:return mv[0]
 N[0]=0;best=mv[0]
 for dep in range(1,40):
  try:
   bb=mv[0];al=-99999
   for m in mv:
    do(B,side,m);sc=-srch(B,1-side,dep-1,-99999,-al,1,0 if m[1]|m[2] else nc+1);do(B,side,m)
    if sc>al:al=sc;bb=m
   best=bb
  except AB:break
 return best
def parse(pos):
 B=[0,0,0,0]
 for i,c in enumerate(pos.split()[0]):
  if c!='.':B["bBwW".index(c)]|=1<<i
 return B
def nm(s):return F[(s&3)*2+(s>>2&1)]+str((s>>2)+1)
def main():
 while True:
  g=post("/game",{})
  if g.get("status")=="done":return
  while g.get("status")=="your_move":
   side=0 if g["colour"]=="black" else 1
   pos=g["position"];B=parse(pos);nc=int(pos.split()[2])
   mv=root(B,side,nc)
   ms="".join(nm(s) for s in mv[0])
   if ms not in g["legal_moves"]:ms=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":ms})
main()
