import json,os,sys,urllib.request as q
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no ENV")
D=0xAA55AA55AA55AA55
FA=0x0101010101010101;FB=0x0202020202020202;FG=0x4040404040404040;FH=0x8080808080808080
RK=tuple(255<<8*i&D for i in range(8))
CN=0x3C3C3C3C0000&D
TT={};NN=[0];LIM=15000;TX=0
class A(Exception):pass
def nm(s):return"abcdefgh"[s&7]+str(s//8+1)
def pt(s):return nm(s)if TX else""
def bc(x):return x.bit_count()
def ev(a,b,c,d):
 v=(bc(a)-bc(c))*100+(bc(b)-bc(d))*275
 t=0
 for i in range(8):t+=i*(bc(a&RK[i])-bc(c&RK[7-i]))
 return v+5*t+8*(bc(a&RK[0])+bc(c&RK[7]))+6*(bc(b&CN)-bc(d&CN))
def go(B,sd,s,t,man,cap):
 a,b,c,d=B
 M,K,E,F=(a,b,c,d)if sd==0 else(c,d,a,b)
 if cap>=0:E&=~(1<<cap);F&=~(1<<cap)
 if man:M&=~(1<<s)
 else:K&=~(1<<s)
 if man and(t>=56 if sd==0 else t<8):K|=1<<t
 elif man:M|=1<<t
 else:K|=1<<t
 return(M,K,E,F)if sd==0 else(E,F,M,K)
def jmp(B,sd,s,man,path,j,out):
 a,b,c,d=B
 E=(c|d)if sd==0 else(a|b)
 O=~(a|b|c|d)&D
 f=s&7;r=s>>3;g=False
 for d1 in(7,9,-7,-9):
  d2=2*d1
  if man and((sd==0)!=(d1>0)):continue
  if d1 in(7,-9):
   if f<2:continue
  elif f>5:continue
  if d1>0 and r>5 or d1<0 and r<2:continue
  m=s+d1;t=s+d2
  if not(E>>m)&1 or not(O>>t)&1:continue
  g=True
  N=go(B,sd,s,t,man,m)
  p=path+pt(t)
  if man and(t>=56 if sd==0 else t<8):out.append((N,p,j+1))
  else:jmp(N,sd,t,man,p,j+1,out)
 if not g and j:out.append((B,path,j))
def gen(B,sd):
 a,b,c,d=B
 M,K=(a,b)if sd==0 else(c,d)
 O=~(a|b|c|d)&D
 E=(c|d)if sd==0 else(a|b)
 AB=~(FA|FB);GH=~(FG|FH)
 UL=(E>>7)&(O>>14)&AB;UR=(E>>9)&(O>>18)&GH
 DL=(E<<9)&(O<<18)&AB;DR=(E<<7)&(O<<14)&GH
 J=(M&(UL|UR)if sd==0 else M&(DL|DR))|K&(UL|UR|DL|DR)
 out=[]
 if J:
  x=J
  while x:
   y=x&-x;s=y.bit_length()-1;x^=y
   jmp(B,sd,s,(M>>s)&1,pt(s),0,out)
  return out
 x=M|K
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y
  man=(M>>s)&1
  ds=(7,9,-7,-9)if not man else((7,9)if sd==0 else(-7,-9))
  for w in ds:
   t=s+w
   if t<0 or t>63 or not(O>>t)&1:continue
   if w in(7,-9)and(s&7)==0:continue
   if w in(9,-7)and(s&7)==7:continue
   out.append((go(B,sd,s,t,man,-1),pt(s)+pt(t),0))
 return out
def sr(B,sd,nc,pl,d,a,b,py):
 NN[0]+=1
 if NN[0]>LIM:raise A
 if nc>=40:return 0
 mv=gen(B,sd)
 if not mv:return-99999+py
 if pl>=400:return 0
 k=B+(sd,nc)
 e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:b=min(b,e[1])
  if a>=b:return e[1]
 if d<=0:
  v=ev(*B)*(1 if sd==0 else-1)
  cp=[m for m in mv if m[2]]
  if not cp:return v
  a=max(a,v)
  for x,t,c in sorted(cp,key=lambda m:-m[2]):
   v=max(v,-sr(x,1-sd,0,pl+1,0,-b,-a,py+1))
   if v>=b:break
   a=max(a,v)
  return v
 ao=a
 mv.sort(key=lambda m:-m[2])
 if e and e[3]:
  for i,m in enumerate(mv):
   if m[0]==e[3]:mv.insert(0,mv.pop(i));break
 bs=-10**9;bc_=None
 for x,t,c in mv:
  v=-sr(x,1-sd,0 if c else nc+1,pl+1,d-1,-b,-a,py+1)
  if v>bs:bs=v;bc_=x
  a=max(a,v)
  if a>=b:break
 TT[k]=(d,bs,1 if bs>=b else 2 if bs<=ao else 0,bc_)
 return bs
def root(B,sd,nc,pl,legal):
 global TX
 TX=1;mv=gen(B,sd);TX=0
 if not mv:return legal[0]
 if len(mv)==1:return mv[0][1]
 if len(TT)>120000:TT.clear()
 NN[0]=0;best=mv[0][1]
 try:
  for d in range(1,10):
   mv.sort(key=lambda m:(-m[2],m[1]!=best))
   cur=None;bv=-10**9
   for x,t,c in mv:
    v=-sr(x,1-sd,0 if c else nc+1,pl+1,d-1,-10**9,10**9,1)
    if v>bv:bv=v;cur=t
   if cur:best=cur
 except A:pass
 return best if best in legal else legal[0]
def post(p,bo):
 rq=q.Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with q.urlopen(rq)as r:return json.load(r)
 except Exception as e:sys.exit(str(e))
def parse(pos):
 f=pos.split();a=b=c=d=0
 for i,ch in enumerate(f[0]):
  r=i//4;s=8*r+(i%4)*2+r%2
  if ch=='b':a|=1<<s
  elif ch=='B':b|=1<<s
  elif ch=='w':c|=1<<s
  elif ch=='W':d|=1<<s
 return(a,b,c,d),0 if f[1]=='b'else 1,int(f[2])
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   B,sd,nc=parse(g["position"])
   g=post("/move",{"game":g["game"],"move":root(B,sd,nc,g["plies"],g["legal_moves"])})
 print(g,file=sys.stderr)
