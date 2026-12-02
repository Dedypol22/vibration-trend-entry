import json,os,math;L="sustained_rise step_stable spike_recovery no_change insufficient_data".split();G=range;N=len;Z=sorted;Y=sum;X=max;P=zip;M=lambda a:Z(a)[N(a)//2]
def C(t,v):
 y=[math.log10(x)for x in v];n=N(y);s=Z(y);g,i=X((s[j+1]-s[j],j)for j in G(n-1))
 if g>=.17:
  u=[j for j in G(n)if y[j]>s[i]];l=[j for j in G(n)if y[j]<=s[i]]
  if N(u)>5 and(M(s[i+1:])-M(s[:i+1])>=.85 or u[2]<l[(i+1)//2]<=u[-4]):t,y=P(*[(t[j],y[j])for j in u]);n=N(u)
 if n<15 or t[-1]-t[0]<14:return 4,None
 k={i for i in G(1,n-1)if abs(y[i]-M(y[i-1:i+2]))>.3};p=[(t[i],y[i])for i in G(n)if i not in k];t,y=P(*p);n-=N(k)
 d=[b-a for a,b in P(y,y[1:])];e=M(d);h=min(X(.05,1.9*M([abs(x-e)for x in d])),.12);m=M(y[:Y(a<=t[0]+14 for a in t)]);R=[M(y[i:i+5])for i in G(n-4)];k=6;q=0
 def J(a,b,j):
  while j<n-1 and(y[j]<=a or M(y[j:j+3])<=b):j+=1
  return j
 def K(v):return t[next((j for j in G(i,n-5)if R[j]>m+v),n-5)+2]
 for _ in G(12):
  i=next((i for i in G(k,n-6)if t[i-1]>=t[0]+10 and t[i]<=t[-1]-14 and R[i]>m+h<R[i+1]),None)
  if i==None:break
  if q<1:q=1;a=i//10;m=Y(Z(y[:i])[a:i-a])/(i-2*a);k=6;continue
  D=X(R[i:])-m;e=R[-1]-m
  if e<=.6*D:
   p=R.index(X(R[i:]),i);W=[j for j in G(i,n)if y[j]>m+.4*D and abs(t[j]-t[p+2])<8]
   if D>=.12 and N(W)>2 and t[W[-1]]-t[W[0]]>1 and W[-1]<n-3 and M(y[W[-1]+1:])<=m+.55*D and X(R[:i])<m+D-.5*h:
    e=[j for j in W if y[j]>(X(y[j]for j in W)+m)/2]
    if t[W[0]]-t[W[0]-1]>=3 and t[W[-1]]-t[W[0]]<=3 and t[e[-1]]-t[e[0]]<=1.8 and y[e[0]]>y[e[-1]]+.3*D:k=W[-1]+1;continue
    j=J(m+D/2,m+.4*D,W[0]-2);return 2,(t[j-1]+t[j])/2
   k=(W[-1]if W else i)+1;continue
  if min(R[i+3:i+16]or R[-1:])<=m:k=i+10;continue
  if e<h:break
  if M(y[i:])<=m+h:k=i+10;continue
  if Y(x>m+.7*e for x in R[:i-4])>6:k=i+10;continue
  r=(n-i)//3;A,B,F=[M(y[i+j*r:i+j*r+r])for j in G(3)]
  if F-A>=.35*(F-m)and F-B>=.12*(F-m):
   z=R[i:i+8];p=M(z)-m
   if A-m>.32*(F-m)and F-B>=1.2*(B-A):x=K(h);o=X(x-(K(2.5*h)-x)/1.5,t[i])
   elif p>.07 and X(z)-min(z)<.02:o=1.5*K(p+.05)-.5*K(p+.15)
   else:
    T,U=P(*[(t[a+2],X(R[a]-m,.002))for a in G(i,n-4)]);S=N(U);x=Y(T);d=S*Y(a*a for a in T)-x*x;o=t[i];s=9e9
    for p in(1,.5,2):
     z=[a**p for a in U];q=Y(z);b=(S*Y(a*b for a,b in P(T,z))-x*q)/d;a=(q-b*x)/S;Q=-a/b;V=Y((u-X(a+b*c,0)**(1/p))**2 for u,c in P(U,T))
     if V<.9*s and Q>=t[i]-35:o,s=Q,V
   return 0,X(t[0],o)
  j=J(m+.35*e,m+.5*e,i-3)
  if t[j-1]<t[0]+10:m+=e;k=j;continue
  return 1,(t[j-1]+t[j])/2
 s=n-1
 while s and y[s-1]>m+h:s-=1
 e=n-s;q=M(y[s:])
 if e>1 and q>m+h and X(R[:s-4])<q-h and not(t[s]-t[s-1]>=3 and y[-1]<.7*y[s]+.3*m)and(e<7 or t[-1]-t[s]<14):return 4,None
 return 3,None
e=os.getenv;I=e("MAKEFUN_INPUT_DIR","/input");O=e("MAKEFUN_OUTPUT_DIR","/output");os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:r=C(*json.load(open(I+"/"+f)).values())
 except:r=3,None
 json.dump(dict(label=L[r[0]],onset_time=r[1]),open(O+"/"+f[:-3]+".out","w"))
