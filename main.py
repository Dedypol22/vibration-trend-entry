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
  while j>1 and(R[j-1]>m+.6*v or R[j-2]>m+.6*v):j-=1
  while j<n-5 and R[j]<=m+v:j+=1
  return t[j+2]
 for _ in range(9):
  while k<n-6 and t[-1]-t[k]>=14 and(t[k-1]-t[0]<10 or not(R[k]>m+h<R[k+1] and(R[min(k+10,n-5)]>m+h or R[k]>m+2*h))):k+=1
  if k>=n-6 or t[-1]-t[k]<14:break
  i=k
  if not q:q=1;z=sorted(y[:i]);a=i//10;m=sum(z[a:i-a])/(i-2*a);k=6;continue
  D=max(R[i:])-m
  if D<.06:break
  r=(n-i)//3;p1,p2,p3=[M(y[i+j*r:i+j*r+r])for j in range(3)];e=M(y[-5:])-m
  if e<=.6*D:
   E=[j for j in range(i,n)if y[j]>m+D/2];c=[[E[0]]]if E else[]
   for j in E[1:]:
    if j-c[-1][-1]>3 or t[j]-t[c[-1][-1]]>4:c.append([])
    c[-1].append(j)
   E=max(c,key=lambda z:sorted(y[j]for j in z)[-2]if len(z)>1 else-9)if c else[];x=max(y[j]for j in E)if E else 0
   if D>=.12 and len(E)>2 and t[E[-1]]-t[E[0]]>=1 and n-E[-1]>3 and M(y[E[-1]+1:])<=m+.55*D and max(R[:E[0]-4])<M([y[j]for j in E])-.5*h and all(z is E or len(z)<2 or sorted(y[j]for j in z)[-2]<x-.3*D for z in c):
    eh=[j for j in E if y[j]>m+.5*(x-m)]
    if t[E[0]]-t[E[0]-1]>=max(3,3*(t[-1]-t[0])/(n-1))and t[eh[-1]]-t[eh[0]]<=1.8 and y[eh[0]]>y[eh[-1]]+.3*D:k=E[-1]+1;continue
    j=E[0]-2
    while j<n-2 and(y[j]<=m+D/2 or M(y[j:j+3])<=m+.4*D):j+=1
    return 2,(t[j-1]+t[j])/2
   k=E[-1]+1 if E else i+1;continue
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
     c=n-i;nb=min(8,c);B=[(sum(t[a:b])/(b-a),max((sum(z[1:-1])/(len(z)-2)if len(z)>2 else M(z))-m,.002))for b in range(nb)for a in[i+b*c//nb]for b in[i+(b+1)*c//nb]for z in[sorted(y[a:b])]];X,U=zip(*B)
    else:X=[t[a+2]for a in range(i,n-4)];U=[max(R[a]-m,.002)for a in range(i,n-4)]
    o=0;s=9e9
    for p in(1,.5,2):
     z=[a**p for a in U];x=sum(X);Z=sum(z);b=(len(X)*sum(a*b for a,b in zip(X,z))-x*Z)/(len(X)*sum(a*a for a in X)-x*x or 1);a=(Z-b*x)/len(X);o2=-a/b;s2=sum((u2-max(a+b*c,0)**(1/p))**2 for u2,c in zip(U,X))
     if p==1 or s2<.75*s and t[i]-35<=o2<=t[i]+12:o,s=o2,s2
   return 0,max(t[0],min(o,t[-1]))
  j=i-3
  while j<n-2 and(y[j]<=m+.35*e or M(y[j:j+3])<=m+.5*e):j+=1
  if t[j-1]-t[0]<10:m+=e;k=j;continue
  return 1,(t[j-1]+t[j])/2
 s=n
 for i in range(n-2,max(5,n-151),-1):
  if M(y[i:])>m+max(.06,h) and G(i,n)>=.8*(n-i):s=i
 if s<n:
  e2=G(s,n);f=s+next(j for j,x in enumerate(y[s:])if x>m+h)
  if e2>1 and not(max(R[:f-4])>=M(y[s:])-h or t[f]-t[f-1]>=3 and y[-1]<y[f]-.3*(y[f]-m))and(e2<7 or t[-1]-t[s]<14):return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:r=C(*json.load(open(I+"/"+f)).values())
 except:r=3,None
 open(O+"/"+f[:-3]+".out","w").write(json.dumps({"label":L[r[0]],"onset_time":r[1]}))
