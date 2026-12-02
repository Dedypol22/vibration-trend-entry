import json,os
from math import log10,exp,log
from bisect import bisect_left as B
from statistics import median as M
def C(t,v):
 n=len(t);y=[log10(x)for x in v];s=sorted(y);a=list(range(n))
 for g,i in sorted(((s[i+1]-s[i],i)for i in range(n-1)),reverse=True)[:3]:
  if g<.17:break
  th=s[i];L=[j for j in range(n)if y[j]<=th];U=[j for j in range(n)if y[j]>th]
  if len(U)<4:continue
  ut=[t[j]for j in U]
  if len(L)<=3 or(M([y[j]for j in U])-M([y[j]for j in L])>=.85 and not(t[L[0]]<ut[0]and ut[-1]<t[L[-1]]))or(B(ut,t[L[len(L)//2]])>=.15*len(ut)and any(3<=B(ut,t[j])<=len(ut)-3 for j in L)):a=U;break
 t=[t[j]for j in a];y=[y[j]for j in a];n=len(t)
 if n<15 or t[-1]-t[0]<14:return"insufficient_data",None
 g={i for i in range(1,n-1)if abs(y[i]-y[i-1])>.3 and abs(y[i]-y[i+1])>.3 and abs(y[i+1]-y[i-1])<.2}
 t=[t[i]for i in range(n)if i not in g];y=[y[i]for i in range(n)if i not in g];n=len(t)
 d=[y[i+1]-y[i]for i in range(n-1)];md=M(d);q=M([abs(x-md)for x in d]);u=1.78*q;th=max(.045,u);Dm=max(.06,u)
 sp=t[-1]-t[0];w=min(max(12,.15*sp),25);bs=[y[i]for i in range(n)if t[i]<=t[0]+w];m1=M(bs)if len(bs)>=4 else M(y[:6])
 P=[sorted(y[i:i+5])[2]for i in range(n-4)]
 def W(k):
  j=max(B(t,t[k]+14,k),min(n,k+4));z=sorted(y[k:j]);h=len(z)//2;return(z[h]if len(z)%2 else(z[h-1]+z[h])/2),z[h//2]
 def hit(k,md):
  if t[k-1]-t[0]<10:return 0
  if md:return P[k]>m1+th and P[k+1]>m1+th
  a,b=W(k),W(k+1);return a[0]>m1+th and b[0]>m1+th and a[1]>m1+.3*th and b[1]>m1+.3*th
 def scan(km,md):
  k=km;st=max(1,n//1500)
  while k<n-6 and t[-1]-t[k]>=14:
   if hit(k,md):
    while k>km and hit(k-1,md):k-=1
    return k
   k+=st
 def OJ(a,b,j,f):
  while j<n-2:
   if y[j]>a and M(y[j:j+3])>b:return(t[j-1]+t[j])/2
   j+=1
  return f
 def CX(lv,j):
  while j<len(P)-1:
   if P[j]>lv and P[j+1]>lv:return j,(t[j+1]+t[j+2])/2
   j+=1
  return j,t[-1]
 def BF(D8,W):
  m=len(D8);db=sum(D8)/m;U=[d-db for d in D8];sv=sum(W)
  s2u=sum(u*u for u in U)or 1;s3u=sum(u**3 for u in U);suv=sum(u*v for u,v in zip(U,W))
  bt=suv/s2u;gm=sv/m;sl2=sum((v-bt*u-gm)**2 for u,v in zip(U,W));xp=db-gm/(bt or 1e-4)
  w2=[u*u-(s3u/s2u)*u-s2u/m for u in U];sww=sum(w*w for w in w2)or 1;al=sum(w*v for w,v in zip(w2,W))/sww;bt=(suv-al*s3u)/s2u;g2=(sv-al*s2u)/m;sq2=sum((v-al*u*u-bt*u-g2)**2 for u,v in zip(U,W))
  if al>3*(sq2/m)**.5/sww**.5 and sq2<.75*sl2 and-35<=db-bt/(2*al)<=5:xp=db-bt/(2*al)
  be=1e18;xe=xp
  for rr in(.02,.03,.04,.05,.065):
   X=[exp(rr*d)for d in D8];sx=sum(X);sxx=sum(x*x for x in X);sxv=sum(x*v for x,v in zip(X,W))
   ae=(m*sxv-sx*sv)/((m*sxx-sx*sx)or 1);bee=(sv-ae*sx)/m;se=sum((v-ae*x-bee)**2 for x,v in zip(X,W))
   if ae>0>bee and ae+bee>=-.08 and se<be:be=se;xe=log(-bee/ae)/rr
  if be<.85*min(sl2,sq2)and xe>=-35:xp=xe
  return xp
 def shape(k):
  pk=max(P[k:]);pk3=max(sorted(y[i:i+3])[1]for i in range(k,n-2));D=max(pk,pk3)-m1
  if D<Dm:return
  r=(n-k)//3;p1=M(y[k:k+r]);p2=M(y[k+r:k+2*r]);p3=M(y[k+2*r:]);pe=M(y[max(B(t,t[-1]-10),n-5):])
  if pe-m1<=.55*D and p3<m1+.7*D:
   E=[i for i in range(k,n)if y[i]>m1+.5*D];cl=[[E[0]]]
   for i in E[1:]:
    if i-cl[-1][-1]<=3 and t[i]-t[cl[-1][-1]]<=4:cl[-1].append(i)
    else:cl.append([i])
   cm=lambda c:(lambda z:z[-2]if len(z)>1 else-9)(sorted(y[i]for i in c))
   E=max(cl,key=cm);em=max(y[i]for i in E);emr=min(em,cm(E)+.2)
   rg=any(c is not E and len(c)>=2 and max(y[i]for i in c)>=emr-.15*D for c in cl)
   if D>=.12 and not rg and len(E)>=3 and t[E[-1]]-t[E[0]]>=1 and len(E)/(E[-1]-E[0]+1)>=.5 and t[E[-1]]-t[E[0]]<=.7*(t[-1]-t[k])and n-1-E[-1]>=3 and M(y[E[-1]+1:])<=m1+.55*D:
    h=len(E)//2;eh=[i for i in E if y[i]>m1+.5*(em-m1)]
    if t[E[0]]-t[E[0]-1]>=3 and t[eh[-1]]-t[eh[0]]<=1.8 and y[E[0]]>=em-.15*(em-m1)and M([y[i]for i in E[:h]])>M([y[i]for i in E[h:]])+.3*D:return"rescan",E[-1]+1
    return"spike_recovery",OJ(m1+.5*D,m1+.4*D,E[0]-2,(t[E[0]-1]+t[E[0]])/2)
   if pe-m1<Dm:return
  if pe-m1>=Dm:
   wj=[y[i]for i in range(k,n)if t[k]+12<=t[i]<=t[k]+30]
   if len(wj)>=3 and M(wj)<=m1+th or sum(y[i]>m1+th for i in range(k,n))<.6*(n-k):return"rescan",B(t,t[k]+30)
   m=max(4,min(8,(n-k)//3));q8=(n-k)//m;D8=[];V8=[]
   for i in range(m):
    a=k+i*q8;b=k+(i+1)*q8 if i<m-1 else n;z=sorted(y[a:b]);D8.append(sum(t[a:b])/(b-a)-t[k]);V8.append(sum(z[2:-2])/(len(z)-4)if len(z)>=7 else M(z))
   W=[v-m1 for v in V8];xp=BF(D8,W);pl=0;z=P[k+1:k+9]
   if M(z)>m1+.03 and max(z)-min(z)<.035 and z[-1]-z[0]<.008:
    pl=M(z)-m1;jb,xb=CX(m1+pl+.05,k+1)
    if jb<len(P)-1:
     sl=(P[min(jb+3,n-5)]-P[jb])/((t[min(jb+5,n-1)]-t[jb+2])or 1);xp=max(xb-t[k]-(.05/sl if sl>0 else 0),0)
    else:xp=BF(D8,[v-pl for v in W])
   gm=sum(W)/m;su=[(d,v)for d,v in zip(D8,W)if d>=15];bd=sum(d for d,v in su)/(len(su)or 1);bt2=sum((d-bd)*(v-gm)for d,v in su)/(sum((d-bd)**2 for d,v in su)or 1)
   if p3-p1>=.35*(p3-m1)and p3-p2>=.12*(p3-m1)and bt2>.3*(p3-m1)/(t[-1]-t[k]):
    c1=M(t[k:k+r])-t[k];c2=M(t[k+r:k+2*r])-t[k];c3=M(t[k+2*r:])-t[k]
    s2=((p3-m1)**2-(p1-m1)**2)/((c3-c1)or 1)
    if s2>0 and p1-m1>.18*(p3-m1)and(p2-m1)**2>=.95*((p1-m1)**2+s2*(c2-c1)):xp=min(c1-(p1-m1)**2/s2,3)
    elif p1-m1>.3*(p3-m1):
     ep=max(.02,1.47*q);j=min(k+3,n-5)
     while j>0 and P[j]>m1+ep:j-=1
     xa=(t[j+1]+t[j+2])/2-t[k];l2=min(2.5*ep,.6*(p3-m1));jb,xb=CX(m1+l2,j);xp=xa-ep*(xb-t[k]-xa)/max(l2-ep,.01)
    return"sustained_rise",t[k]+min(max(xp,-40),30 if pl else 5)
   return"step_stable",OJ(m1+.35*(pe-m1),m1+.5*(pe-m1),max(1,k-3),(t[k-1]+t[k])/2)
 k0=scan(6,0)or scan(6,1)
 if k0:
  z=sorted(y[:k0]);h=k0//10;m1=sum(z[h:k0-h])/(k0-2*h)
 km=6
 for _ in range(4):
  k=scan(km,0)or scan(km,1)or(k0 if km==6 else None)
  if k is None:break
  r=shape(k)
  if r is None:break
  if r[0]=="rescan":km=r[1];continue
  return r[0],min(max(r[1],t[0]),t[-1])
 s=n
 for i in range(n-2,max(5,n-121),-1):
  z=y[i:]
  if M(z)>m1+Dm and sum(x>m1+th for x in z)>=.8*len(z):s=i
 if s<n:
  z=y[s:];e=sum(x>m1+th for x in z);fe=s+next(i for i,x in enumerate(z)if x>m1+th)
  if s>=6 and t[s-1]-t[0]>=10 and e>=7 and t[-1]-t[s]>=14:return"no_change",None
  if max(P[:fe-4])>=M(z)-th:return"no_change",None
  if t[fe]-t[fe-1]>=3 and y[-1]<y[fe]-.3*(y[fe]-m1):return"no_change",None
  if 2<=e<=6 or(e>=7 and t[-1]-t[s]<14):return"insufficient_data",None
 return"no_change",None
I=os.environ.get("MAKEFUN_INPUT_DIR","/input");O=os.environ.get("MAKEFUN_OUTPUT_DIR","/output")
os.makedirs(O,exist_ok=True)
for f in os.listdir(I):
 if f.endswith(".in"):
  try:
   d=json.load(open(I+"/"+f));r=C(d["timestamps"],d["values"])
  except Exception:r=("no_change",None)
  open(O+"/"+f[:-3]+".out","w").write(json.dumps({"label":r[0],"onset_time":r[1]}))
