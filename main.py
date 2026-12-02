import json,os
from math import*
from bisect import bisect_left as B
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
M=lambda a:sorted(a)[len(a)//2]
def C(t,v):
 n=len(t);y=[log10(x)for x in v];s=sorted(y);T=lambda a,b:M(y[a:b]);R=lambda j:(t[j-1]+t[j])/2
 for g,i in sorted((s[i+1]-s[i],i)for i in range(n-1))[::-1][:3]:
  if g<.17:break
  u=[j for j in range(n)if y[j]>s[i]];l=[j for j in range(n)if y[j]<=s[i]];w=[t[j]for j in u]
  if len(u)>3 and(s[(n+i+1)//2]-s[(i+1)//2]>=.85 or B(w,t[l[len(l)//2]])>=.15*len(w)and any(w[2]<t[j]<=w[-4]for j in l)):t=[t[j]for j in u];y=[y[j]for j in u];n=len(t);break
 if n<15 or t[-1]-t[0]<14:return 4,None
 g={i for i in range(1,n-1)if abs(y[i]-y[i-1])>.3 and abs(y[i]-y[i+1])>.3 and abs(y[i+1]-y[i-1])<.2}
 t,y=[t[i]for i in range(n)if i not in g],[y[i]for i in range(n)if i not in g];n-=len(g)
 d=[b-a for a,b in zip(y,y[1:])];e=M(d);q=M([abs(x-e)for x in d]);h=max(.05,1.78*q);mg=(t[-1]-t[0])/(n-1);m=T(0,max(6,B(t,t[0]+12)));P=[T(i,i+5)for i in range(n-4)]
 F=lambda a,b:sum(x>m+h for x in y[a:b])
 def W(k):j=max(B(t,t[k]+14,k),k+4);z=sorted(y[k:j:max(1,(j-k)//60)]);return M(z),z[len(z)//4]
 def H(k,md):return t[k-1]-t[0]>=10 and(P[k]>m+h<P[k+1]if md else W(k)[0]>m+h<W(k+1)[0]and W(k)[1]>m+.3*h<W(k+1)[1])
 def S(k,md):
  while k<n-6 and t[-1]-t[k]>=14:
   if H(k,md):
    while k>6 and H(k-1,md):k-=1
    return k
   k+=max(1,n//1500)
 def J(a,b,j):
  while j<n-2 and(y[j]<=a or T(j,j+3)<=b):j+=1
  return j
 def CX(lv,j):
  while j<len(P)-1 and not(P[j]>lv<P[j+1]):j+=1
  return j,R(j+2)if j<len(P)-1 else t[-1]
 def BF(D,W):
  m8=len(D);db=sum(D)/m8;gm=sum(W)/m8;s2u=sum((d-db)**2 for d in D)or 1;bt=sum((d-db)*(v-gm)for d,v in zip(D,W))/s2u;sl2=sum((v-bt*(d-db)-gm)**2 for d,v in zip(D,W));xp=db-gm/(bt or 1e-4)
  for p in(.5,2):
   U=[max(v,.003)for v in W];Z=[u**p for u in U];Q=[u**(2-2*p)for u in U];sw=sum(Q);zb=sum(q*z for q,z in zip(Q,Z))/sw;dbb=sum(q*d for q,d in zip(Q,D))/sw;b=sum(q*(d-dbb)*(z-zb)for q,d,z in zip(Q,D,Z))/(sum(q*(d-dbb)**2 for q,d in zip(Q,D))or 1);a=zb-b*dbb;e=sum((v-max(a+b*d,0)**(1/p))**2 for d,v in zip(D,W))
   if b>0 and e<.75*sl2 and-35<=-a/b<=5:xp=-a/b;sl2=e
  return xp
 def BN(i):
  a=k+i*q8;b=a+q8 if i<m8-1 else n;z=sorted(y[a:b]);return sum(t[a:b])/(b-a)-t[k],sum(z[1:-1])/(len(z)-2)if len(z)>4 else M(z)
 k0=S(6,0)or S(6,1)
 if k0:z=sorted(y[:k0]);i=k0//10;m=sum(z[i:k0-i])/(k0-2*i)
 k=6
 for _ in range(4):
  k=S(k,0)or S(k,1)or(k0 if k==6 else None)
  if k is None:break
  D=max(T(i,i+3)for i in range(k,n-2))-m;r=(n-k)//3;p=[T(k+i*r,k+i*r+r)for i in range(3)];e=T(n-5,n)-m
  if D<h:break
  if e<=.55*D:
   E=[i for i in range(k,n)if y[i]>m+.4*D];c=[[E[0]]]
   for i in E[1:]:c.append([])if i-c[-1][-1]>3 or t[i]-t[c[-1][-1]]>4 else None;c[-1].append(i)
   E=max(c,key=lambda z:sorted(y[i]for i in z)[-2]if len(z)>1 else-9);x=max(y[i]for i in E)
   if D>=.12 and len(E)>2 and t[E[-1]]-t[E[0]]>=1 and n-E[-1]>3 and T(E[-1]+1,n)<=m+.55*D and all(z is E or len(z)<2 or max(y[i]for i in z)<x-.3*D for z in c):
    eh=[i for i in E if y[i]>m+.5*(x-m)]
    if t[E[0]]-t[E[0]-1]>=max(3,3*mg)and t[eh[-1]]-t[eh[0]]<=1.8 and y[E[0]]>y[E[-1]]+.3*D and(len(eh)<2 or y[eh[1]]<y[eh[0]]-.12*(x-m)):k=E[-1]+1;continue
    j=J(m+.5*D,m+.4*D,E[0]-2);return 2,R(j)
  if e>=h:
   if F(k,n)<.6*(n-k)or F(k+r,k+2*r)<.65*r or F(k+2*r,n)<.65*(n-k-2*r):k=B(t,t[k]+30);continue
   u=p[0]-m;v=p[1]-m;w=p[2]-m;pl=0;z=P[k+1:k+9]
   if w-u>=.35*w and w-v>=.12*w:
    if mg>2 or u>.3*w:
     m8=max(4,min(8,(n-k)//3));q8=(n-k)//m8;D8,V8=zip(*[BN(i)for i in range(m8)]);xp=BF(D8,[v-m for v in V8])
    else:xp=BF([t[i+2]-t[k]for i in range(k,n-4)],[P[i]-m for i in range(k,n-4)])
    if M(z)>m+.09 and max(z)-min(z)<.035:
     pl=M(z)-m;jb,xb=CX(m+pl+.05,k+1)
     if jb<len(P)-1:
      sl=(P[min(jb+3,n-5)]-P[jb])/((t[min(jb+5,n-1)]-t[jb+2])or 1);xp=max(xb-t[k]-(.05/sl if sl>0 else 0),0)
    c=[M(t[k+i*r:k+i*r+r])-t[k]for i in range(3)];s2=(w*w-u*u)/((c[2]-c[0])or 1)
    if s2>0 and u>.18*w and v*v>=.95*(u*u+s2*(c[1]-c[0])):xp=min(c[0]-u*u/s2,3)
    elif u>.3*w and mg<=2 and v<.5*(u+w):
     ep=max(.03,1.8*q);j=min(k+3,n-5)
     while j>0 and(P[j]>m+ep or P[j-1]>m+ep):j-=1
     xa=t[j+2]+(m+ep-P[j])/(P[j+1]-P[j]or 1)*(t[j+3]-t[j+2])-t[k];l2=min(2.5*ep,.6*w);jb,xb=CX(m+l2,j);xp=xa-ep*(xb-t[k]-xa)/max(l2-ep,.01)
    return 0,min(max(t[k]+min(max(xp,-40),30 if pl else 5),t[0]),t[-1])
   j=J(m+.35*e,m+.5*e,k-3)
   if t[j-1]-t[0]<10:m+=e;k=j;continue
   return 1,R(j)
  break
 s=n
 for i in range(n-2,max(5,n-121),-1):
  if T(i,n)>m+h and F(i,n)>=.8*(n-i):s=i
 if s<n:
  z=y[s:];e=F(s,n);f=s+next(i for i,x in enumerate(z)if x>m+h)
  if max(P[:f-4])>=T(s,n)-h or t[f]-t[f-1]>=max(3,3*mg)and y[-1]<y[f]-.3*(y[f]-m):return 3,None
  if e<7 or t[-1]-t[s]<14:return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:r=C(*json.load(open(I+"/"+f)).values())
 except:r=3,None
 open(O+"/"+f[:-3]+".out","w").write(json.dumps({"label":L[r[0]],"onset_time":r[1]}))
