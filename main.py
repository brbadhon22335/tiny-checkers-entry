import json,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("no env")
def P(p,b):
 q=R.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with R.urlopen(q)as r:return json.load(r)
 except Exception as e:sys.exit(str(e))
Q=list(range(32))
Rk=[s//4+1 for s in Q]
Fl=[s%4*2+(Rk[s]%2==0)for s in Q]
Nm=[chr(97+Fl[s])+str(Rk[s])for s in Q]
def S(r,f):
 return (r-1)*4+(f-(0 if r%2 else 1))//2 if 1<=r<=8 and 0<=f<8 else -1
US=[[]for _ in Q];DS=[[]for _ in Q];UJ=[[]for _ in Q];DJ=[[]for _ in Q]
for s in Q:
 r,f=Rk[s],Fl[s]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  t=S(r+dr,f+df)
  if t>=0:(US if dr>0 else DS)[s].append(t)
  j=S(r+2*dr,f+2*df)
  if j>=0:(UJ if dr>0 else DJ)[s].append((j,t))
MV=[100+[0,0,2,4,7,11,16,0][Rk[s]-1]+(3 if 2<=Rk[s]-1<=5 and 2<=Fl[s]<=5 else 0)-(Fl[s] in(0,7))+(8 if Rk[s]==1 and Fl[s] in(2,6)else 4 if Rk[s]==1 and Fl[s]==4 else 0)for s in Q]
KV=[124+3*(min(Fl[s],7-Fl[s])+min(Rk[s]-1,8-Rk[s]))for s in Q]
def J(b,s,p,pa,ca):
 o=[]
 d=(UJ[s]+DJ[s])if abs(p)==2 else UJ[s] if p>0 else DJ[s]
 for t,j in d:
  if b[j]*p<0 and not b[t]:
   c=b[:];c[s]=0;c[j]=0;c[t]=p
   q=pa+(t,);w=ca+(j,)
   if abs(p)==1 and Rk[t]==(8 if p>0 else 1):
    c[t]=p*2;o.append((q,w))
   else:
    x=J(c,t,p,q,w)
    o+=x if x else[(q,w)]
 return o
def G(b,w):
 c=[]
 for s,p in enumerate(b):
  if p*w>0:c+=J(b,s,p,(s,),())
 if c:return c
 m=[]
 for s,p in enumerate(b):
  if p*w>0:
   d=(US[s]+DS[s])if abs(p)==2 else US[s] if w>0 else DS[s]
   for t in d:
    if not b[t]:m.append(((s,t),()))
 return m
def A(b,m):
 pa,ca=m;c=b[:];p=c[pa[0]];c[pa[0]]=0
 for j in ca:c[j]=0
 c[pa[-1]]=p*2 if abs(p)==1 and Rk[pa[-1]]==(8 if p>0 else 1) else p
 return c
def E(b):
 s=0;m=0;n=0
 for q,p in enumerate(b):
  if p==1:s+=MV[q];m+=100;n+=1
  elif p==2:s+=KV[q];m+=130;n+=1
  elif p==-1:s-=MV[31-q];m-=100;n+=1
  elif p==-2:s-=KV[31-q];m-=130;n+=1
 return s+int(m*(24-n)/96)
T={};N=0;NB=30000;K=[[0,0]for _ in range(64)];H=[0]*1024
class X(Exception):pass
def V(b,w,d,a,be,pl):
 global N;N+=1
 if N>NB:raise X
 if d<=0:return Y(b,w,a,be,20,pl)
 k=(tuple(b),w);e=T.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 ms=G(b,w)
 if not ms:return-10000+pl
 bm=e[3]if e else None;kl=K[pl]
 ms.sort(key=lambda m:(m!=bm,m not in kl,-len(m[1]),-H[m[0][0]*32+m[0][-1]]))
 v=-10**9;f=2;bb=None
 for m in ms:
  s=-V(A(b,m),-w,d-1,-be,-a,pl+1)
  if s>v:v=s;bb=m
  if v>a:a=v;f=0
  if a>=be:
   f=1
   if not m[1]:
    kl[1]=kl[0];kl[0]=m;H[m[0][0]*32+m[0][-1]]+=d*d
   break
 T[k]=(d,v,f,bb)
 return v
def Y(b,w,a,be,q,pl):
 global N;N+=1
 if N>NB:raise X
 ms=G(b,w)
 if not ms:return-10000+pl
 cs=[m for m in ms if m[1]]
 if not cs or q<=0:return w*E(b)
 v=-10**9
 for m in sorted(cs,key=lambda m:-sum(2*(abs(b[j])==2)+1 for j in m[1])):
  s=-Y(A(b,m),-w,-be,-a,q-1,pl+1)
  if s>v:v=s
  if v>a:a=v
  if a>=be:break
 return v
def B(b,w,pl):
 global N,NB;N=0
 NB=30000 if pl<120 else 12000 if pl<240 else 4000
 if len(T)>150000:T.clear()
 ms=G(b,w)
 if len(ms)==1:return ms[0]
 best=ms[0];sc={}
 for d in range(1,13):
  try:
   bd=None;bv=-10**9
   for m in ms:
    s=-V(A(b,m),-w,d-1,-10**9,10**9,1)
    sc[m]=s
    if s>bv:bv=s;bd=m
   best=bd;ms.sort(key=lambda m:-sc[m])
  except X:break
 return best
def Mv(m):return''.join(Nm[s]for s in m[0])
if __name__=="__main__":
 while True:
  g=P("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   z=g["position"].split();b=[{'.':0,'b':1,'B':2,'w':-1,'W':-2}[c]for c in z[0]];w=1 if z[1]=="b" else-1
   s=Mv(B(b,w,g["plies"]))
   if s not in g["legal_moves"]:s=g["legal_moves"][0]
   g=P("/move",{"game":g["game"],"move":s})
  print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
 print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
