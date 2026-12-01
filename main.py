import os,json,urllib.request as u
NB=[]
for i in range(32):
 r=i//4;f=(i%4)*2+(r&1);d=[]
 for dr in(-1,1):
  for df in(-1,1):
   a=r+dr;c=f+df;e=r+2*dr;g=f+2*df
   if 0<=a<8 and 0<=c<8 and (a+c)%2==0:d.append((a*4+(c-(a&1))//2,e*4+(g-(e&1))//2 if 0<=e<8 and 0<=g<8 else -1,dr))
 NB.append(d)
MB=[16,16,16,16,1,2,2,1,2,4,4,2,4,7,7,4,7,11,11,7,11,17,17,11,16,26,26,16,24,40,40,24]
KB=[0,0,0,0,6,12,12,6,12,24,24,12,30,48,48,30,30,48,48,30,12,24,24,12,6,12,12,6,0,0,0,0]
N=[0];B=30000;T={}
def cf(b,s,q,p,c,o):
 v=b[q];k=abs(v)==2
 for m,l,dr in NB[q]:
  if l<0 or b[l] or b[m]*s>=0 or(not k and dr*s<0):continue
  if not k and((s>0 and l>=28)or(s<0 and l<4)):o.append((p+[l],c+[m]));continue
  x=b[m];b[m]=0;b[l]=v;b[q]=0;n=len(o);cf(b,s,l,p+[l],c+[m],o)
  if len(o)==n:o.append((p+[l],c+[m]))
  b[m]=x;b[l]=0;b[q]=v
def mv(b,s):
 o=[]
 for i in range(32):
  if b[i]*s>0:cf(b,s,i,[i],[],o)
 if o:return[(p[0],p[1],1 if(s>0 and p[0][-1]>=28)or(s<0 and p[0][-1]<4)else 0)for p in o]
 for i in range(32):
  v=b[i]
  if v*s<=0:continue
  k=abs(v)==2
  for m,l,dr in NB[i]:
   if b[m]or(not k and dr*s<0):continue
   o.append(([i,m],[],1 if(not k and((s>0 and m>=28)or(s<0 and m<4)))else 0))
 return o
def do(b,m,s):
 p=m[0];c=m[1];v=b[p[0]];b[p[0]]=0;z=[(x,b[x])for x in c]
 for x,_ in z:b[x]=0
 b[p[-1]]=2*s if m[2]else v
 return v,z
def un(b,m,s,y):
 p=m[0];v,z=y;b[p[-1]]=0;b[p[0]]=v
 for x,w in z:b[x]=w
def ev(b,s):
 t=0;mt=0;np=0
 for i in range(32):
  v=b[i]
  if v==1:t+=100+MB[i];mt+=100;np+=1
  elif v==2:t+=300+KB[i];mt+=300;np+=1
  elif v==-1:t-=100+MB[31-i];mt-=100;np+=1
  elif v==-2:t-=300+KB[31-i];mt-=300;np+=1
 return (t+mt*(24-np)*3//100)*s
KL=[[[0,0],[0,0]]for _ in range(64)]
def od(b,ms,s,tm,pl):
 k=KL[pl]
 ms.sort(key=lambda m:-(10000*(m==tm)+500*(m==k[0])+300*(m==k[1])+(30*abs(b[m[1][0]])if m[1]else 0)+60*m[2]))
def qs(b,s,a,e,q,nc,pl):
 N[0]+=1
 if N[0]>B:raise TimeoutError
 if nc>=40:return 0
 st=ev(b,s)
 if st>=e:return e
 if st>a:a=st
 if q<=0:return a
 ms=mv(b,s)
 if not ms:return -10000+pl
 if not ms[0][1]:return a
 od(b,ms,s,None,pl)
 for m in ms:
  y=do(b,m,s);v=-qs(b,-s,-e,-a,q-1,0 if m[1]else nc+1,pl+1);un(b,m,s,y)
  if v>=e:return e
  if v>a:a=v
 return a
def se(b,s,d,a,e,pl,nc):
 N[0]+=1
 if N[0]>B:raise TimeoutError
 if nc>=40:return 0
 k=(tuple(b),s);en=T.get(k);tm=None
 if en and en[0]>=d:
  tm=en[3]
  if en[1]==0:return en[2]
  if en[1]==1 and en[2]>=e:return en[2]
  if en[1]==2 and en[2]<=a:return en[2]
 ms=mv(b,s)
 if not ms:return -10000+pl
 if d<=0:return qs(b,s,a,e,16,nc,pl)
 od(b,ms,s,tm,pl);bt=-100000;bm=ms[0];a0=a
 for j,m in enumerate(ms):
  y=do(b,m,s)
  if j==0:v=-se(b,-s,d-1,-e,-a,pl+1,0 if m[1]else nc+1)
  else:
   v=-se(b,-s,d-1,-a-1,-a,pl+1,0 if m[1]else nc+1)
   if a<v<e:v=-se(b,-s,d-1,-e,-a,pl+1,0 if m[1]else nc+1)
  un(b,m,s,y)
  if v>bt:bt=v;bm=m
  if v>a:a=v
  if a>=e:
   if not m[1]and pl<64:
    KL[pl][1]=KL[pl][0];KL[pl][0]=m
   break
 T[k]=(d,0 if a0<bt<e else(1 if bt>=e else 2),bt,bm)
 return bt
def bm(b,s,nc):
 ms=mv(b,s)
 if len(ms)==1:return ms[0]
 N[0]=0;T.clear();bt=ms[0]
 try:
  for d in range(1,21):
   od(b,ms,s,None,0);al=-100000;cu=ms[0];bv=-100000
   for m in ms:
    y=do(b,m,s);v=-se(b,-s,d-1,-100000,100000,1,0 if m[1]else nc+1);un(b,m,s,y)
    if v>bv:bv=v;cu=m
    if v>al:al=v
   bt=cu
 except TimeoutError:pass
 return bt
def nm(i):
 r=i//4;f=(i%4)*2+(r&1);return chr(97+f)+str(r+1)
def ps(o):
 q=o.split();mp={'b':1,'B':2,'w':-1,'W':-2,'.':0}
 return [mp[c]for c in q[0]],1 if q[1]=='b' else-1,int(q[2])
def po(url,o):
 r=u.Request(url,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
 with u.urlopen(r,timeout=9)as x:return json.load(x)
def main():
 base=os.environ['MAKEFUN_ENV_URL']
 while 1:
  g=po(base+'/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   b,s,nc=ps(g['position']);m=bm(b,s,nc)
   g=po(base+'/move',{'game':g['game'],'move':''.join(nm(x)for x in m[0])})
main()
