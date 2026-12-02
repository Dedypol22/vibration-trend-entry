import json,os
from math import*
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
M=lambda a:sorted(a)[len(a)//2]
def C(t,v):
 n=len(t);y=[log10(x)for x in v];s=sorted(y)
 i=max(range(n-1),key=lambda i:s[i+1]-s[i]);u=[j for j in range(n)if y[j]>s[i]];l=[j for j in range(n)if y[j]<=s[i]]
 if s[i+1]-s[i]>=.17 and len(u)>5 and(i<3 or M(s[i+1:])-M(s[:i+1])>=.85 or u[2]<l[len(l)//2]<=u[-4]and l[len(l)//2]>u[len(u)*3//20]):t=[t[j]for j in u];y=[y[j]for j in u];n=len(u)
 if n<15 or t[-1]-t[0]<14:return 4,None
 t,y=zip(*[(t[j],y[j])for j in range(n)if j<1 or j>n-2 or abs(y[j]-y[j-1])<.3 or abs(y[j]-y[j+1])<.3 or abs(y[j+1]-y[j-1])>.2]);n=len(t)
 d=[b-a for a,b in zip(y,y[1:])];e=M(d);h=max(.05,1.78*M([abs(x-e)for x in d]))
 m=M(y[:max(6,sum(x<=t[0]+14 for x in t))]);R=[M(y[i:i+5])for i in range(n-4)];mg=(t[-1]-t[0])/(n-1)
 def J(a,b,j):
  while j<n-2 and(y[j]<=a or M(y[j:j+3])<=b):j+=1
  return j
 def F(p):
  z=[u**p for u in U];q=[u**(2-2*p)for u in U];S=sum(q);x=sum(a*b for a,b in zip(q,X))/S;Z=sum(a*b for a,b in zip(q,z))/S;b=sum(a*(c-x)*(d-Z)for a,c,d in zip(q,X,z))/(sum(a*(c-x)**2 for a,c in zip(q,X))or 1);a=Z-b*x;return -a/b,sum((u-max(a+b*c,0)**(1/p))**2 for c,u in zip(X,U))
 k=6
 while t[k-1]-t[0]<10:k+=1
 k0=k
 while k0<n-6 and t[-1]-t[k0]>=14 and not(R[k0]>m+h<R[k0+1] and R[min(k0+10,n-5)]>m+h):k0+=1
 if k0<n-6 and t[-1]-t[k0]>=14:z=sorted(y[:k0]);a=k0//10;m=sum(z[a:k0-a])/(k0-2*a)
 for _ in range(16):
  while k<n-6 and t[-1]-t[k]>=14 and not(R[k]>m+h<R[k+1] and(R[min(k+10,n-5)]>m+h or R[k]>m+2*h)):k+=1
  if k>=n-6 or t[-1]-t[k]<14:break
  i=k;D=max(R[i:])-m
  if D<.06:break
  r=(n-i)//3;p1=M(y[i:i+r]);p2=M(y[i+r:i+2*r]);p3=M(y[i+2*r:]);e=M(y[-5:])-m
  if e<=.6*D:
   E=[j for j in range(i,n)if y[j]>m+.5*D];c=[[E[0]]]if E else[]
   for j in E[1:]:
    if j-c[-1][-1]>3 or t[j]-t[c[-1][-1]]>4:c.append([])
    c[-1].append(j)
   E=max(c,key=lambda z:sorted(y[j]for j in z)[-2]if len(z)>1 else-9)if c else[];x=max(y[j]for j in E)if E else 0
   if D>=.12 and len(E)>2 and t[E[-1]]-t[E[0]]>=1 and n-E[-1]>3 and M(y[E[-1]+1:])<=m+.55*D and max(R[:E[0]-4])<M([y[j]for j in E])-.5*h and all(z is E or len(z)<2 or sorted(y[j]for j in z)[-2]<x-.3*D for z in c):
    eh=[j for j in E if y[j]>m+.5*(x-m)]
    if t[E[0]]-t[E[0]-1]>=max(3,3*mg) and t[eh[-1]]-t[eh[0]]<=1.8 and y[E[0]]>y[E[-1]]+.3*D and(len(eh)<2 or y[eh[1]]<y[eh[0]]-.12*(x-m)):k=E[-1]+1;continue
    j=J(m+.5*D,m+.4*D,max(1,E[0]-2));return 2,(t[j-1]+t[j])/2
   k=E[-1]+1 if E else i+1;continue
  if min(R[i+3:i+16:3]or[R[-1]])<=m+h:k=i+10;continue
  if e<max(.06,h):break
  if sum(x>m+h for x in y[i:])<.6*(n-i) or sum(x>m+h for x in y[i+r:i+2*r])<.65*r:
   k=i+1
   while k<n-5 and R[k]>m+h:k+=1
   continue
  w=p3-m;u=p1-m
  if p3-p1>=.35*w and p3-p2>=.12*w:
   def X(lv):
    j=i
    while j>1 and(R[j-1]>m+.6*lv or R[j-2]>m+.6*lv):j-=1
    while j<n-5 and R[j]<=m+lv:j+=1
    return t[j+1]+(m+lv-R[j-1])/(R[j]-R[j-1]or 1)*(t[j+2]-t[j+1])if j>0 else t[0]
   z=R[i:i+8];pl=M(z)-m
   if u>.32*w and p3-p2>=1.3*(p2-p1):o=X(h)-(X(2.5*h)-X(h))/1.5
   elif pl>.07 and max(z)-min(z)<.02:
    j=i
    while j<n-5 and R[j]<=m+pl+.05:j+=1
    sl=(R[min(j+3,n-5)]-R[j])/((t[min(j+5,n-1)]-t[j+2])or 1);o=(t[j+1]+t[j+2])/2-(.05/sl if sl>0 else 0)
   else:
    if u>.3*w:
     c=n-i;nb=min(8,c);B=[(sum(t[a:b])/(b-a),max((sum(z[1:-1])/(len(z)-2)if len(z)>2 else M(z))-m,.002))for b in range(nb)for a in[i+b*c//nb]for b in[i+(b+1)*c//nb]for z in[sorted(y[a:b])]];X,U=zip(*B)
    else:X=[t[j+2]for j in range(i,n-4)];U=[max(R[j]-m,.002)for j in range(i,n-4)]
    o,s=F(1)
    for p in(.5,2):
     o2,s2=F(p)
     if s2<.75*s and t[i]-35<=o2<=t[i]+12:o,s=o2,s2
   return 0,max(t[0],min(o,t[-1]))
  j=J(m+.35*e,m+.5*e,max(1,i-3))
  if t[j-1]-t[0]<10:m+=e;k=j;continue
  return 1,(t[j-1]+t[j])/2
 s=n
 for i in range(n-2,max(5,n-151),-1):
  if M(y[i:])>m+max(.06,h) and sum(x>m+h for x in y[i:])>=.8*(n-i):s=i
 if s<n:
  e2=sum(x>m+h for x in y[s:]);f=s+next(j for j,x in enumerate(y[s:])if x>m+h)
  if e2>1 and not(max(R[:f-4])>=M(y[s:])-h or t[f]-t[f-1]>=3 and y[-1]<y[f]-.3*(y[f]-m)) and(e2<7 or t[-1]-t[s]<14):return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:r=C(*json.load(open(I+"/"+f)).values())
 except:r=3,None
 open(O+"/"+f[:-3]+".out","w").write(json.dumps({"label":L[r[0]],"onset_time":r[1]}))
