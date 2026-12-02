import os,json,random,urllib.request as U
W=2**64-1;I=1e9
SQ=[i for i in range(64)if i%2==i//8%2]
F0=0x101010101010101;DR=((9,~(F0<<7)),(7,~F0),(-7,~(F0<<7)),(-9,~F0))
Z=[random.Random(i).getrandbits(64)for i in range(257)]
TT={};NT=0;TC=75e5;X=Exception
def H(bb,s):
 h=Z[256]if s<0 else 0
 for k,x in enumerate(bb):
  while x:l=x&-x;h^=Z[(l.bit_length()-1)*4+k];x^=l
 return h
def G(bb,s):
 bm,bk,wm,wk=bb;om,ok,mi,ki=(bm,bk,0,1)if s>0 else(wm,wk,2,3);pi=2-mi
 em=~sum(bb);caps=[];ms=[];nb=list(bb)
 def dfs(sq,kg,pa,cv):
  op=nb[pi]|nb[pi+1];n0=len(caps)
  for dd,mm in DR:
   ld=sq+2*dd
   if not((1<<sq)&mm and 0<=ld<64)or(not kg and(ld>sq)!=(s>0)):continue
   mb=1<<sq+dd
   if mb&mm and op&mb and not sum(nb)>>ld&1:
    isk=nb[pi+1]&mb;ui=ki if kg else mi;pr=not kg and(ld<8 or ld>55);vi=ki if kg or pr else mi
    nb[ui]&=~(1<<sq);nb[pi]&=~mb;nb[pi+1]&=~mb;nb[vi]|=1<<ld
    v=100+150*(isk>0)
    if pr:caps.append((pa+(ld,),cv+v,1))
    else:dfs(ld,kg,pa+(ld,),cv+v)
    nb[vi]&=~(1<<ld);nb[ui]|=1<<sq;nb[pi+1 if isk else pi]|=mb
  if len(caps)==n0 and len(pa)>1:caps.append((pa,cv,0))
 for pp,kg in((om,0),(ok,1)):
  x=pp
  while x:
   l=x&-x;q=l.bit_length()-1;dfs(q,kg,(q,),0)
   for dd,mm in DR:
    ld=q+dd
    if(1<<q)&mm and 0<=ld<64 and em>>ld&1 and(kg or(ld>q)==(s>0)):ms.append(((q,ld),0,not kg and(ld<8 or ld>55)))
   x^=l
 return caps or ms
def A(bb,pa,s,h):
 nb=list(bb);mi=0 if s>0 else 2;ki=mi+1;pi=2-mi;nh=h^Z[256];sq=pa[0];kg=nb[ki]>>sq&1
 ui=ki if kg else mi;nb[ui]&=~(1<<sq);nh^=Z[sq*4+ui]
 for a,b in zip(pa,pa[1:]):
  if abs(b-a)>9:
   md=(a+b)//2;mb=1<<md;nh^=Z[md*4+(pi+1 if nb[pi+1]&mb else pi)];nb[pi]&=~mb;nb[pi+1]&=~mb
 ld=pa[-1];pr=kg or ld<8 or ld>55;vi=ki if pr else mi
 nb[vi]|=1<<ld;nh^=Z[ld*4+vi]
 return tuple(nb),nh
def E(bb,s,nc):
 bm,bk,wm,wk=bb;v=0;e=~sum(bb)
 for k,pp in enumerate(bb):
  sg=1-2*(k>1);x=pp
  while x:
   l=x&-x;i=l.bit_length()-1;r=i//8 if sg>0 else 7-i//8;f=min(i%8,7-i%8)
   v+=sg*((250+min(f,i//8,7-i//8)*6)if k&1 else 100+r*r*2+f*2);x^=l
 for m,k,sg in((bm,bk,1),(wm,wk,-1)):
  d=0
  for pp,dirs in((m,DR[:2]if sg>0 else DR[2:]),(k,DR)):
   for dd,mm in dirs:d|=(((pp&mm)<<dd)&W if dd>0 else(pp&mm)>>-dd)&e
  v+=sg*6*int.bit_count(d)
 if nc>12:v=v*(40-nc)//28
 return v if s>0 else-v
def O(ms,tm):ms.sort(key=lambda m:-(m[1]*10+m[2]*450+9e5*(m[0]==tm)))
def S(bb,s,nc,d,al,be,ply,h):
 global ND;ND+=1
 if ND>BD:raise X
 if nc>=40:return 0
 ent=TT.get(key:=h*64+nc)or(-99,0,0)
 if ent[0]>=d and ply:return ent[1]
 if not(ms:=G(bb,s)):return-I+ply
 if d<=0 and ms[0][1]==0:return E(bb,s,nc)
 O(ms,ent[2]);bs=-I;a=al
 for i,m in enumerate(ms):
  p,cv,pr=m;nb,nh=A(bb,p,s,h);nc2=(nc+1)*(not cv)
  if not i:v=-S(nb,-s,nc2,d-1,-be,-a,ply+1,nh)
  else:
   v=-S(nb,-s,nc2,d-1,-a-1,-a,ply+1,nh)
   if v>a and v<be:v=-S(nb,-s,nc2,d-1,-be,-a,ply+1,nh)
  if v>bs:bs,bm=v,p
  if v>a:a=v
  if a>=be:break
 if al<bs<be:TT[key]=(d,bs,bm)
 return bs
def T(p):return"".join(chr(97+i%8)+str(i//8+1)for i in p)
def P(pos):
 pt=pos.split();bb=[0]*4
 for i,c in enumerate(pt[0]):
  if c!='.':bb['bBwW'.index(c)]|=1<<SQ[i]
 return tuple(bb),1-2*(pt[1]!='b'),int(pt[2])
def C(pos,legal,game,mno):
 global ND,BD,NT
 bb,s,nc=P(pos);h=H(bb,s);ms=[m for m in G(bb,s)if T(m[0])in legal]
 if not mno:TT.clear()
 BD=min(12e4,max(5e3,(TC-NT)//(1400-55*game-mno)*3));ND=0;bv=0;bm=ms[0][0]
 try:
  for d in range(1,60):
   bv=S(bb,s,nc,d,-I,I,0,h);bm=TT[h*64+nc][2]
   if ND>BD:break
 except X:pass
 NT+=ND;return T(bm if T(bm)in legal else ms[0][0]),bv,d
URL=os.environ["MAKEFUN_ENV_URL"]
def PO(p,b):
 req=U.Request(URL+p,data=json.dumps(b).encode())
 with U.urlopen(req,timeout=30)as r:return json.load(r)
def main():
 a=PO("/game",{});mno=0;cur=0
 while a["status"]!="done":
  if a["status"]=="your_move":
   if(g:=a["game"])!=cur:cur=g;mno=0
   try:mv,sc,dep=C(a["position"],a["legal_moves"],g,mno)
   except:mv,sc,dep=a["legal_moves"][0],0,0
   if sc<=-1200 and dep>=8:a=PO("/resign",{"game":g});continue
   try:a=PO("/move",{"game":g,"move":mv})
   except:a=PO("/move",{"game":g,"move":a["legal_moves"][0]})
   mno+=1
  else:a=PO("/game",{})
main()
