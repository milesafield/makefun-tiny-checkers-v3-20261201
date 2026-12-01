import os,json,urllib.request as R
A=0x0101010101010101
H=0x8080808080808080
D=0xAA55AA55AA55AA55
Q=[chr(97+b%8)+str((b>>3)+1) for b in range(64)]
V=[0,0,2,4,8,12,18,18]
Y=[0,1,2,3,3,2,1,0]
P=[V[b>>3]+Y[b&7]+(3 if b<8 else 0) for b in range(64)]
J=[Y[b>>3]+Y[b&7] for b in range(64)]
DM=(((7,~A),(9,~H)),((-7,~H),(-9,~A)))
DK=((7,~A),(9,~H),(-7,~H),(-9,~A))
W=100000
TT={}
KL={}
ND=0
BD=15000
class E(Exception):pass
def pa(s):
 a=s.split(' ');M=[0,0];K=[0,0]
 for i,c in enumerate(a[0]):
  if c!='.':
   r=i>>2;b=(r<<3)+2*(i&3)+(r&1)
   (K if c.isupper() else M)[c in 'wW']|=1<<b
 return M,K,0 if a[1]=='b' else 1
def cf(M,K,sd,b,ph,out):
 o=1-sd;kg=(K[sd]>>b)&1
 ds=(-7,-9,7,9)
 fo=M[o]|K[o];oc=M[0]|K[0]|M[1]|K[1];f=b&7;got=False
 for st in ds if kg else ds[2:] if sd==0 else ds[:2]:
  if st==7 or st==-9:
   if f<2:continue
  elif f>5:continue
  m=b+st;l=b+2*st
  if l<0 or l>63:continue
  if((fo>>m)&1) and not((oc>>l)&1):
   got=True;M2=M[:];K2=K[:]
   (K2 if kg else M2)[sd]^=1<<b
   (M2 if(M[o]>>m)&1 else K2)[o]^=1<<m
   r=l>>3;cr=(not kg) and((sd==0 and r==7)or(sd==1 and r==0))
   (K2 if cr or kg else M2)[sd]|=1<<l
   if cr:out.append(ph+[l])
   else:cf(M2,K2,sd,l,ph+[l],out)
 if not got and len(ph)>1:out.append(ph)
def ge(M,K,sd):
 cp=[];x=M[sd]|K[sd]
 while x:
  l=x&-x;b=l.bit_length()-1;x^=l;cf(M,K,sd,b,[b],cp)
 if cp:return cp,[]
 oc=M[0]|K[0]|M[1]|K[1];E=~oc&D;q=[]
 for src,ds in((M[sd],DM[sd]),(K[sd],DK)):
  for sh,mk in ds:
   dst=((src&mk)<<sh)&E if sh>0 else((src&mk)>>(-sh))&E;y=dst
   while y:
    l=y&-y;d=l.bit_length()-1;y^=l;q.append([d-sh,d])
 return[],q
def ap(M,K,sd,ph):
 M=M[:];K=K[:];o=1-sd;fr=ph[0];to=ph[-1];kg=(K[sd]>>fr)&1
 (K if kg else M)[sd]^=1<<fr
 for a,b in zip(ph,ph[1:]):
  if abs(b-a)>9:
   m=(a+b)//2
   (M if(M[o]>>m)&1 else K)[o]^=1<<m
 r=to>>3;cr=(not kg) and((sd==0 and r==7)or(sd==1 and r==0))
 (K if cr or kg else M)[sd]|=1<<to
 return M,K
def ps(M,K,sd):
 s=0
 for bb,bs,ar in((M[sd],100,P),(K[sd],135,J)):
  x=bb
  while x:
   l=x&-x;b=l.bit_length()-1;x^=l;s+=bs+ar[b^56 if bs==100 and sd else b]
 return s
def nq(M,K,sd):
 oc=M[0]|K[0]|M[1]|K[1];E=~oc&D;n=0
 for src,ds in((M[sd],DM[sd]),(K[sd],DK)):
  for sh,mk in ds:
   n+=(((src&mk)<<sh)&E).bit_count() if sh>0 else(((src&mk)>>(-sh))&E).bit_count()
 return n
def ev(M,K,sd):
 o=1-sd;sc=ps(M,K,sd)-ps(M,K,o);a,b,c,d=(x.bit_count() for x in(M[sd],M[o],K[sd],K[o]))
 return sc+(100*(a-b)+135*(c-d))*(24-a-b-c-d)//96+(nq(M,K,sd)-nq(M,K,o))*4
def se(M,K,sd,dep,al,be,pl):
 global ND
 ND+=1
 if ND>BD:raise E
 ky=(M[0],K[0],M[1],K[1],sd);e=TT.get(ky);tm=None
 if e and e[0]>=dep:
  tm=e[3]
  if e[2]==0 or(e[2]==1 and e[1]>=be)or(e[2]==2 and e[1]<=al):return e[1]
 cp,qu=ge(M,K,sd)
 if not cp and not qu:return -W+pl
 if dep==0:
  if not cp:return ev(M,K,sd)
  mv=cp
 else:mv=cp+qu
 if cp:mv.sort(key=lambda p:-len(p))
 else:
  kl=KL.get(pl,[]);mv.sort(key=lambda p:(0 if p in kl else 1,0 if(p[-1]>>3)in(0,7) else 1))
 if tm in mv:mv.remove(tm);mv.insert(0,tm)
 ao=al;best=None
 for p in mv:
  M2,K2=ap(M,K,sd,p);s=-se(M2,K2,1-sd,dep-1 if dep>0 else 0,-be,-al,pl+1)
  if s>al:
   al=s;best=p
   if al>=be:
    if not cp:
     kl=KL.setdefault(pl,[])
     if p not in kl:kl.insert(0,p);del kl[2:]
    break
 if best is None:best=mv[0]
 TT[ky]=(dep,al,2 if al<=ao else 1 if al>=be else 0,best)
 return al
def rt(M,K,sd,pl):
 global ND,BD
 BD=(15000,7500,3750)[(pl>=160)+(pl>=240)]
 mv=ge(M,K,sd);mv=mv[0] or mv[1]
 if len(mv)==1:return mv[0]
 best=mv[0];ND=0;dep=1
 while ND<BD:
  try:
   se(M,K,sd,dep,-W,W,0);e=TT.get((M[0],K[0],M[1],K[1],sd))
   if e and e[3]:best=e[3]
  except E:break
  dep+=1
 return best
def mn():
 u=os.environ['MAKEFUN_ENV_URL']
 def post(ph,ob):
  rq=R.Request(u+ph,data=json.dumps(ob).encode(),headers={'Content-Type':'application/json'})
  with R.urlopen(rq,timeout=30) as r:return json.loads(r.read())
 g=post('/game',{})
 while g.get('status')!='done':
  while g.get('status')=='your_move':
   M,K,sd=pa(g['position']);mv=rt(M,K,sd,g['plies']);ms=''.join(Q[b] for b in mv);g=post('/move',{'game':g['game'],'move':ms})
  g=post('/game',{})
mn()
