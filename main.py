import json,os
from math import*
from bisect import bisect_left as B
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
M=lambda a:sorted(a)[len(a)//2]
def C(t,v):
 n=len(t);y=[log10(x)for x in v];s=sorted(y)
 for g,i in sorted((s[i+1]-s[i],i)for i in range(n-1))[::-1][:3]:
  if g<.17:break
  l=[j for j in range(n)if y[j]<=s[i]];u=[j for j in range(n)if y[j]>s[i]];w=[t[j]for j in u]
  if len(u)>3and(s[(n+i+1)//2]-s[(i+1)//2]>=.85or B(w,t[l[len(l)//2]])>=.15*len(w)and any(w[2]<t[j]<=w[-4]for j in l)):t=[t[j]for j in u];y=[y[j]for j in u];n=len(t);break
 if n<15or t[-1]-t[0]<14:return 4,None
 g={i for i in range(1,n-1)if abs(y[i]-y[i-1])>.3and abs(y[i]-y[i+1])>.3and abs(y[i+1]-y[i-1])<.2}
 t=[t[i]for i in range(n)if i not in g];y=[y[i]for i in range(n)if i not in g];n-=len(g)
 d=[y[i+1]-y[i]for i in range(n-1)];md=M(d);q=M([abs(x-md)for x in d]);h=max(.05,1.78*q);mg=(t[-1]-t[0])/(n-1);m=M(y[:max(6,B(t,t[0]+12))]);P=[M(y[i:i+5])for i in range(n-4)]
 def W(k):
  j=max(B(t,t[k]+14,k),k+4);z=sorted(y[k:j:max(1,(j-k)//60)]);return M(z),z[len(z)//4]
 def H(k,md):
  if t[k-1]-t[0]<10:return 0
  if md:return P[k]>m+h<P[k+1]
  a,b=W(k),W(k+1);return a[0]>m+h<b[0]and a[1]>m+.3*h<b[1]
 def S(k,md):
  st=max(1,n//1500)
  while k<n-6and t[-1]-t[k]>=14:
   if H(k,md):
    while k>6and H(k-1,md):k-=1
    return k
   k+=st
 def J(a,b,j):
  while j<n-2and not(y[j]>a and M(y[j:j+3])>b):j+=1
  return j
 def CX(lv,j):
  while j<len(P)-1:
   if P[j]>lv and P[j+1]>lv:return j,t[j+1]+(lv-P[j-1])/(P[j]-P[j-1]or 1)*(t[j+2]-t[j+1])if j else t[j+1]
   j+=1
  return j,t[-1]
 def BF(D8,W):
  m8=len(D8);db=sum(D8)/m8;gm=sum(W)/m8
  s2u=sum((d-db)**2for d in D8)or 1;bt=sum((d-db)*(v-gm)for d,v in zip(D8,W))/s2u;sl2=sum((v-bt*(d-db)-gm)**2for d,v in zip(D8,W));xp=db-gm/(bt or 1e-4)
  for p in(.5,2):
   Z=[max(v,.003)**p for v in W];Q=[max(v,.003)**(2-2*p)for v in W];sw=sum(Q);zb=sum(q*z for q,z in zip(Q,Z))/sw;dbb=sum(q*d for q,d in zip(Q,D8))/sw;b=sum(q*(d-dbb)*(z-zb)for q,d,z in zip(Q,D8,Z))/(sum(q*(d-dbb)**2for q,d in zip(Q,D8))or 1);a=zb-b*dbb
   e=sum((v-max(a+b*d,0)**(1/p))**2for d,v in zip(D8,W))
   if b>0and e<.75*sl2 and-35<=-a/b<=5:xp=-a/b;sl2=e
  return xp
 k0=S(6,0)or S(6,1)
 if k0:z=sorted(y[:k0]);i=k0//10;m=sum(z[i:k0-i])/(k0-2*i)
 elif M(y[:6])<m-h:m=M(y[:6])
 k=6
 for _ in range(4):
  k=S(k,0)or S(k,1)or(k0 if k==6 else None)
  if k is None:break
  D=max(M(y[i:i+3])for i in range(k,n-2))-m
  if D<h:break
  r=(n-k)//3;p1=M(y[k:k+r]);p2=M(y[k+r:k+2*r]);p3=M(y[k+2*r:]);e=M(y[max(B(t,t[-1]-10),n-5):])-m
  if e<=.55*D:
   E=[i for i in range(k,n)if y[i]>m+.4*D];c=[[E[0]]]
   for i in E[1:]:
    if i-c[-1][-1]>3or t[i]-t[c[-1][-1]]>4:c.append([])
    c[-1].append(i)
   E=max(c,key=lambda z:sorted(y[i]for i in z)[-2]if len(z)>1else-9);x=max(y[i]for i in E)
   if D>=.12and len(E)>2and t[E[-1]]-t[E[0]]>=1and n-E[-1]>3and M(y[E[-1]+1:])<=m+.55*D and all(z is E or len(z)<2or max(y[i]for i in z)<x-.3*D for z in c):
    eh=[i for i in E if y[i]>m+.5*(x-m)]
    if t[E[0]]-t[E[0]-1]>=max(3,3*mg)and t[eh[-1]]-t[eh[0]]<=1.8and y[E[0]]>x-.15*(x-m)and y[E[0]]>y[E[-1]]+.3*D and(len(eh)<2or y[eh[1]]<y[eh[0]]-.12*(x-m)):k=E[-1]+1;continue
    if not(e>=h and y[E[0]]>x-.1*D and sum(y[i]>m+.8*D for i in E)<2):
     j=J(m+.5*D,m+.4*D,E[0]-2)
     if t[j-1]-t[0]<10:k=E[-1]+1;continue
     return 2,(t[j-1]+t[j])/2
  if e>=h:
   if sum(x>m+h for x in y[k:])<.6*(n-k)or sum(x>m+h for x in y[k+r:k+2*r])<.65*r or sum(x>m+h for x in y[k+2*r:])<.65*(n-k-2*r):k=B(t,t[k]+30);continue
   m8=max(4,min(8,(n-k)//3));q8=(n-k)//m8;D8=[];V8=[]
   for i in range(m8):
    a=k+i*q8;b=a+q8 if i<m8-1else n;D8.append(sum(t[a:b])/(b-a)-t[k]);z=sorted(y[a:b]);V8.append(sum(z[1:-1])/(len(z)-2)if len(z)>4else M(z))
   W=[v-m for v in V8];gm=sum(W)/m8;su=[(d,v)for d,v in zip(D8,W)if d>=15];bd=sum(d for d,v in su)/(len(su)or 1);bt2=sum((d-bd)*(v-gm)for d,v in su)/(sum((d-bd)**2for d,v in su)or 1)
   if p3-p1>=.35*(p3-m)and p3-p2>=.12*(p3-m)and bt2>.3*(p3-m)/(t[-1]-t[k]):
    xp=BF(D8,W)if mg>2else BF([t[i]-t[k]for i in range(k,n)],[y[i]-m for i in range(k,n)]);pl=0;z=P[k+1:k+9]
    if M(z)>m+.09and max(z)-min(z)<.035and z[-1]-z[0]<.008:
     pl=M(z)-m;jb,xb=CX(m+pl+.05,k+1)
     if jb<len(P)-1:
      sl=(P[min(jb+3,n-5)]-P[jb])/((t[min(jb+5,n-1)]-t[jb+2])or 1);xp=max(xb-t[k]-(.05/sl if sl>0else 0),0)
    c1=M(t[k:k+r])-t[k];c2=M(t[k+r:k+2*r])-t[k];c3=M(t[k+2*r:])-t[k]
    s2=((p3-m)**2-(p1-m)**2)/((c3-c1)or 1)
    if s2>0and p1-m>.18*(p3-m)and(p2-m)**2>=.95*((p1-m)**2+s2*(c2-c1)):xp=min(c1-(p1-m)**2/s2,3)
    elif p1-m>.3*(p3-m)and mg<=2:
     ep=max(.03,1.8*q);j=min(k+3,n-5)
     while j>0and(P[j]>m+ep or P[j-1]>m+ep):j-=1
     xa=t[j+2]+(m+ep-P[j])/(P[j+1]-P[j]or 1)*(t[j+3]-t[j+2])-t[k];l2=min(2.5*ep,.6*(p3-m));jb,xb=CX(m+l2,j);xp=xa-ep*(xb-t[k]-xa)/max(l2-ep,.01)
    return 0,min(max(t[k]+min(max(xp,-40),30 if pl else 5),t[0]),t[-1])
   j=J(m+.35*e,m+.5*e,max(1,k-3))
   if t[j-1]-t[0]<10:m+=e;k=j;continue
   return 1,(t[j-1]+t[j])/2
  break
 s=n
 for i in range(n-2,max(5,n-121),-1):
  z=y[i:]
  if M(z)>m+h and sum(x>m+h for x in z)>=.8*len(z):s=i
 if s<n:
  z=y[s:];e=sum(x>m+h for x in z);f=s+next(i for i,x in enumerate(z)if x>m+h)
  if s>5and t[s-1]-t[0]>=10and e>6and t[-1]-t[s]>=14:return 3,None
  if max(P[:f-4])>=M(z)-h or t[f]-t[f-1]>=max(3,3*mg)and y[-1]<y[f]-.3*(y[f]-m):return 3,None
  if e<7or t[-1]-t[s]<14:return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output")
os.makedirs(O,exist_ok=True)
for f in os.listdir(I):
 if f[-3:]==".in":
  try:r=C(*json.load(open(I+"/"+f)).values())
  except:r=3,None
  open(O+"/"+f[:-3]+".out","w").write(json.dumps({"label":L[r[0]],"onset_time":r[1]}))
