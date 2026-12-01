import json,os,urllib.request as U;E=os.environ["MAKEFUN_ENV_URL"]
NA=0xFEFEFEFEFEFEFEFE;NH=0x7F7F7F7F7F7F7F7F;M=(1<<64)-1
def sh(x,d):return (x&NA)<<7&M if d==0 else (x&NH)<<9&M if d==1 else (x&NA)>>9 if d==2 else (x&NH)>>7
MB=[0]*64;KB=[0]*64
for s in range(64):
 r=s>>3;f=s&7;MB[s]=100+r*(r+5)//2+4*(1<r<6)*(1<f<6)+7*(r<1);KB[s]=316-abs(2*f-7)-abs(2*r-7)
MW=[MB[63-i]for i in range(64)]
TT={};ND=[0];CAP=22000;DR=((0,1),(2,3));NB=[[sh(1<<i,d)for d in range(4)]for i in range(64)]
def gen(b,w,k,s,c=0,sh=sh):
 o,fo=(w,b) if s else (b,w);em=~(b|w)&M;mv=[];mn=o&~k;kn=o&k;cp=0;fm=255<<56-56*s
 for x,ds in ((mn,DR[s]),(kn,(0,1,2,3))):
  for d in ds:
   l=sh(sh(x,d)&fo,d)&em;cp|=l>>(14+4*d) if d<2 else l<<(26-4*d)
 def jp(b,w,k,p,kg,cv):
  fo=b if s else w;hd=0;em=~(b|w)&M;i=p.bit_length()-1
  for d in (0,1,2,3) if kg else DR[s]:
   m=NB[i][d]
   if m&fo:
    mi=m.bit_length()-1;l=NB[mi][d]
    if l&em:
     hd=1;nk=k&~m&~p|(l if kg else 0);nb,n=(b&~m,w&~p|l) if s else (b&~p|l,w&~m);v=KB[mi] if k&m else 100
     if not kg and l&fm:mv.append((nb,n,nk|l,1050+cv+v))
     else:jp(nb,n,nk,l,kg,cv+v)
  if not hd and cv:mv.append((b,w,k,1000+cv))
 if cp:
  while cp:
   p=cp&-cp;cp^=p;jp(b,w,k,p,k&p,0)
  return mv
 tg=[(mn&NA)>>9&em,(mn&NH)>>7&em] if s else [(mn&NA)<<7&em,(mn&NH)<<9&em];tk=[(kn&NA)<<7&em,(kn&NH)<<9&em,(kn&NA)>>9&em,(kn&NH)>>7&em]
 if c:return [] if any(tg+tk) else None
 for t,r,g2 in zip(tg+tk,((-9,-7) if s else (7,9))+(7,9,-9,-7),(0,0,1,1,1,1)):
  while t:
   x=t&-t;t^=x;p=x>>r if r>0 else x<<-r;cr=x&fm;nk=k&~p|x if g2 else k|(x if cr else 0);z=60*(cr>0)*(1-g2)
   mv.append((b,o&~p|x,nk,z) if s else (o&~p|x,w,nk,z))
 return mv
def ev(b,w,k,s,KB=KB):
 sc=0
 for x,P,g in ((b,MB,1),(w,MW,-1)):
  while x:
   p=x&-x;x^=p;i=p.bit_length()-1;sc+=g*(KB[i] if k&p else P[i])
 em=~(b|w)&M;bk=b&k;wk=w&k
 mb=(((b&NA)<<7|(b&NH)<<9|(bk&NA)>>9|(bk&NH)>>7)&em).bit_count();mw=(((w&NA)>>9|(w&NH)>>7|(wk&NA)<<7|(wk&NH)<<9)&em).bit_count()
 sc+=3*(mb-mw)
 sc+=sc//8*((b|w).bit_count()<=10)
 return -sc if s else sc
def sr(b,w,k,s,d,al,be,nc,y,gen=gen,ev=ev,TT=TT):
 ND[0]+=1
 if ND[0]>CAP:raise EOFError
 if nc>=40:return 0
 mv=gen(b,w,k,s,d<=0)
 if mv is None or not mv and d>0:return y-100000
 if d<=0 and (not mv or d<-10):return ev(b,w,k,s)
 key=b,w,k,s;tt=TT.get(key);tm=tt[3] if tt else 0
 if tt and tt[0]>=d and (not tt[2] or tt[2]==1 and tt[1]>=be or tt[2]==2 and tt[1]<=al):return tt[1]
 S=sr;mv.sort(key=lambda m:-m[3]*10-9999*(m==tm))
 bs=-10**9;bm=mv[0];a0=al
 for i,m in enumerate(mv):
  nn=0 if m[3]>=1000 else nc+1
  if i>2 and d>2 and m[3]<1000:
   v=-S(m[0],m[1],m[2],1-s,d-2,-al-1,-al,nn,y+1)
   if v>al:v=-S(m[0],m[1],m[2],1-s,d-1,-be,-al,nn,y+1)
  else:v=-S(m[0],m[1],m[2],1-s,d-1,-be,-al,nn,y+1)
  if v>bs:bs=v;bm=m
  if v>al:al=v
  if al>=be:break
 TT[key]=(d,bs,(bs>=be)+2*(bs<=a0),bm)
 return bs
def choose(P,L):
 if len(L)==1:return L[0]
 p0,p1,p2=P.split();b=w=k=0
 for i,c in enumerate(p0):
  r=i//4;q=1<<(r*8+(i%4)*2+r%2)
  if c in"bB":b|=q
  elif c!=".":w|=q
  if c.isupper():k|=q
 s=p1=="w";nc=int(p2);mv=gen(b,w,k,s);B=mv[0]
 if len(TT)>3e5:TT.clear()
 ND[0]=0
 for d in range(1,40):
  al=-10**9;cb=None
  try:
   for m in mv:
    v=-sr(m[0],m[1],m[2],1-s,d-1,-10**9,-al,0 if m[3]>=1000 else nc+1,1)
    if v>al:al=v;cb=m
  except EOFError:break
  B=cb
  if al>90000:break
  mv.remove(cb);mv[:0]=[cb]
 for m in L:
  sq=[ord(m[i])-97+(ord(m[i+1])-49)*8 for i in range(0,len(m),2)]
  nb,nw,nk=b,w,k;a=sq[0];z=sq[-1];kg=k>>a&1
  for j in range(len(sq)-1):
   if abs(sq[j+1]-sq[j])>9:
    x=1<<((sq[j]+sq[j+1])//2);nb&=~x;nw&=~x;nk&=~x
  if s:nw=nw&~(1<<a)|(1<<z)
  else:nb=nb&~(1<<a)|(1<<z)
  nk=nk&~(1<<a)|(1<<z if kg or z>>3==7-7*s else 0)
  if (nb,nw,nk)==B[:3]:return m
 return L[0]
def post(p,b):return json.load(U.urlopen(U.Request(E+p,data=json.dumps(b).encode())))
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  L=g["legal_moves"];n=g["game"]
  try:g=post("/move",{"game":n,"move":choose(g["position"],L)})
  except Exception:
   try:g=post("/move",{"game":n,"move":L[0]})
   except Exception:break
