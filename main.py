import json,os
from math import*
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
M=lambda a:sorted(a)[len(a)//2]
def C(t,v):
 n=len(t);y=[log10(x)for x in v];s=sorted(y)
 for g,i in sorted((s[i+1]-s[i],i)for i in range(n-1))[::-1][:3]:
  if g<.17:break
  u=[j for j in range(n)if y[j]>s[i]];l=[j for j in range(n)if y[j]<=s[i]]
  if len(u)>5 and(i<3 or M(s[i+1:])-M(s[:i+1])>=.85 or u[2]<l[len(l)//2]<=u[-4]):t=[t[j]for j in u];y=[y[j]for j in u];n=len(u);break
 if n<15 or t[-1]-t[0]<14:return 4,None
 d=[b-a for a,b in zip(y,y[1:])];e=M(d);h=max(.05,1.78*M([abs(x-e)for x in d]));m=M(y[:max(6,sum(x<t[0]+14 for x in t))]);R=[M(y[i:i+5])for i in range(n-4)];G=lambda a,b:sum(x>m+h for x in y[a:b]);q=0;k=6
 def X(v):
  j=i
  while j>1 and max(R[j-2:j])>m+.6*v:j-=1
  while j<n-5 and R[j]<=m+v:j+=1
  return t[j+2]
 def J(a,b,j):
  while j<n-2 and(y[j]<=a or M(y[j:j+3])<=b):j+=1
  return j
 for _ in range(9):
  while k<n-6 and t[-1]-t[k]>=14 and(t[k-1]-t[0]<10 or not(R[k]>m+h<R[k+1] and(R[min(k+10,n-5)]>m+h or R[k]>m+2*h))):k+=1
  if k>=n-6 or t[-1]-t[k]<14:break
  i=k
  if not q:q=1;z=sorted(y[:i]);a=i//10;m=sum(z[a:i-a])/(i-2*a);k=6;continue
  D=max(R[i:])-m
  if D<.06:break
  r=(n-i)//3;p1,p2,p3=[M(y[i+j*r:i+j*r+r])for j in range(3)];e=M(y[-5:])-m
  if e<=.6*D:
   E=[j for j in range(i,n)if y[j]>m+D/2];pk=max(range(i,n-4),key=lambda a:R[a]);W=[j for j in E if abs(t[j]-t[pk+2])<8];F=[j for j in W if y[j]>m+.7*D];x=max(y[j]for j in E)if E else 0
   if D>=.12 and len(F)>1 and t[F[-1]]-t[F[0]]>=.5 and n-W[-1]>3 and M(y[W[-1]+1:])<=m+.55*D and max(R[:E[0]-4])<M([y[j]for j in F])-.5*h:
    eh=[j for j in E if y[j]>m+.5*(x-m)]
    if t[E[0]]-t[E[0]-1]>=max(3,3*(t[-1]-t[0])/(n-1))and t[eh[-1]]-t[eh[0]]<=1.8 and y[eh[0]]>y[eh[-1]]+.3*D:k=W[-1]+1;continue
    j=J(m+D/2,m+.4*D,E[0]-2);return 2,(t[j-1]+t[j])/2
   k=W[-1]+1 if W else i+1;continue
  if min(R[i+3:i+16:3]or[R[-1]])<=m+h:k=i+10;continue
  if e<max(.06,h):break
  if G(i,n)<.6*(n-i)or G(i+r,i+2*r)<.65*r:
   k=i+1
   while k<n-5 and R[k]>m+h:k+=1
   continue
  w=p3-m;u=p1-m
  if p3-p1>=.35*w and p3-p2>=.12*w:
   z=R[i:i+8];pl=M(z)-m
   if u>.32*w and p3-p2>=1.3*(p2-p1):o=max(X(h)-(X(2.5*h)-X(h))/1.5,t[i])
   elif pl>.07 and max(z)-min(z)<.02:o=1.5*X(pl+.05)-.5*X(pl+.15)
   else:
    if u>.3*w:
     c=n-i;nb=min(8,c);B=[(sum(t[a:b])/(b-a),max((sum(z[1:-1])/(len(z)-2)if len(z)>2 else z[-1])-m,.002))for b in range(nb)for a in[i+b*c//nb]for b in[i+(b+1)*c//nb]for z in[sorted(y[a:b])]];X,U=zip(*B)
    else:X=[t[a+2]for a in range(i,n-4)];U=[max(R[a]-m,.002)for a in range(i,n-4)]
    o=0;s=9e9;v=len(X);x=sum(X);w2=sum(a*a for a in X)
    for p in(1,.5,2):
     z=[a**p for a in U];Z=sum(z);b=(v*sum(a*b for a,b in zip(X,z))-x*Z)/(v*w2-x*x or 1);a=(Z-b*x)/v;o2=-a/b;s2=sum((u2-max(a+b*c,0)**(1/p))**2 for u2,c in zip(U,X))
     if p==1 or s2<.75*s and t[i]-35<=o2<=t[i]+12:o,s=o2,s2
   return 0,max(t[0],min(o,t[-1]))
  j=J(m+.35*e,m+.5*e,i-3)
  if t[j-1]-t[0]<10:m+=e;k=j;continue
  return 1,(t[j-1]+t[j])/2
 s=n-1
 while s>1 and(y[s-1]>m+h or y[s-2]>m+h):s-=1
 e2=G(s,n);f=s
 while f<n and y[f]<=m+h:f+=1
 if e2>1 and f<n and not(max(R[:f-4])>=M(y[s:])-h or t[f]-t[f-1]>=3 and y[-1]<y[f]-.3*(y[f]-m))and(e2<7 or t[-1]-t[s]<14):return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:r=C(*json.load(open(I+"/"+f)).values())
 except:r=3,None
 json.dump({"label":L[r[0]],"onset_time":r[1]},open(O+"/"+f[:-3]+".out","w"))
