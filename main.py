import json,os
from math import log10 as G,sqrt as Q
R=range;N=len;Z=sorted;X=max;U=min;S=sum;P=zip
M=lambda a:Z(a)[N(a)//2]
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
def C(t,v):
 y=[G(x)for x in v];n=N(y);s=Z(y);z=s[3*n//4]-.9
 t,y=P(*[(a,b)for a,b in P(t,y)if b>z]);n=N(y)
 if n<15 or t[-1]-t[0]<14:return 4,None
 k={i for i in R(1,n-1)if abs(y[i]-y[i-1])>.3 and abs(y[i]-y[i+1])>.3 and abs(y[i+1]-y[i-1])<.2};t,y=P(*[(t[i],y[i])for i in R(n)if i not in k]);n-=N(k)
 d=[y[i+1]-y[i]for i in R(n-1)];e=M(d);h=U(X(.05,1.9*M([abs(x-e)for x in d])),.12);sp=t[-1]-t[0]
 r=[M(y[X(0,i-4):i+1])for i in R(n)]
 w=[a for a,b in P(r[5:],t[5:])if b<=t[0]+.4*sp]or r[:5];mw=M(w);up=[x for x in w if x>mw+.1]
 m=M(up)if N(up)>.35*N(w) and S((a>mw+.05)!=(b>mw+.05)for a,b in P(w,w[1:]))>=4 else M([x for x in w if x<=mw+.08]);s0=0
 for _ in R(3):
  i=next((i for i in R(s0,n-2)if i>=6 and t[i-1]-t[0]>=10 and n-i>=7 and t[-1]-t[i]>=14 and r[i]>m+h and r[i+2]>m+h),-1)
  if i<0:break
  D=X(r[i:])-m;e=M(r[-8:])-m;G2=n-i;p1=r[i+G2//6];p2=r[i+G2//2];p3=r[i+5*G2//6]
  if e<=.55*D:
   p=i+r[i:].index(X(r[i:]));a=next((j+1 for j in R(p-1,i-1,-1)if r[j]<=m+.55*D),i);b=next((j-1 for j in R(p+1,n)if r[j]<=m+.55*D),n-1)
   E=[j for j in R(X(1,a-4),U(n,b+3))if y[j]>m+.4*D]
   if D>=.12 and N(E)>=3 and t[E[-1]]-t[E[0]]>=1 and b<n-3 and M(y[b+1:])<=m+.55*D and X(r[b+4:]or r[-1:])<=m+.7*D:
    c=(a+b)//2
    if t[a]-t[a-1]>=3 and t[b]-t[a]<=3 and M(y[a:c])>M(y[c:b+1])+.3*D:s0=b+1;continue
    j=next(j for j in R(X(1,a-3),n)if y[j]>m+.4*D and r[U(n-1,j+1)]>m+.25*D);return 2,(t[j-1]+t[j])/2
   s0=i+1;continue
  if e<h:break
  if p3-p1>=.35*(p3-m) and p3-p2>=.12*(p3-m):
   c1=t[i+G2//6];c3=t[i+5*G2//6];mid=(t[i-1]+t[i])/2
   if X(r[i:i+7])-U(r[i:i+7])<.35*(r[i]-m)+.02 and r[U(n-1,i+24)]-r[i]>4*(r[i]-m) and p3-p2<=p2-p1:
    j=X(R(i,n-6),key=lambda j:r[j+6]-r[j])
    while j>i and r[j-1]<=r[j]+.02 and r[j]>r[i]+.02:j-=1
    on=(t[j-1]+t[j])/2
   else:
    def LS(Xx,Yy):
     nx=N(Xx);mx=S(Xx)/nx;my=S(Yy)/nx;return mx,my,S((x-mx)*(yy-my)for x,yy in P(Xx,Yy))/S((x-mx)**2 for x in Xx)
    mx,my,b=LS(t[i:],y[i:]);mx2,my2,b2=LS(t[i-2:-2],r[i:])
    y4=Z(b for b,c in P(y,t)if c<=t[0]+.4*sp);q25=y4[N(y4)//4];mo=m-U(.5*(m-q25),.03)if m-q25<=.2 else m-U(.06,4*b)
    s1=Q(X(p1-mo,1e-6));s3=Q(X(p3-mo,1e-6));u1=(p1-mo)**2;u3=(p3-mo)**2;Yy=[yy-mo for yy in y[i:]]
    k2=U(n-1,i+6);sl=(r[k2]-r[i])/(t[k2]-t[i]);cand=[(t[i-2]-(r[i]-mo)/sl if sl>0 else mid,1),(((mx-(my-mo)/b)+(mx2-(my2-mo)/b2))/2 if b>0 and b2>0 else mid,1),((c3*s1-c1*s3)/(s1-s3),2),((c3*u1-c1*u3)/(u1-u3),.5)]
    on=mid;bs=1e18
    for o,p in cand:
     o=U(mid,X(mid-30,o));Xx=[X(x-o,0)**p for x in t[i:]];a=S(x*yy for x,yy in P(Xx,Yy))/S(x*x for x in Xx)
     if abs(a*X(t[i]-o,0)**p-(r[i]-mo))>.6*(r[i]-mo)+.03 or a*X(t[i-5]-o,0)**p>(X(r[i-3],M(r[i-6:i-2]))-mo)+.5*h+.005:continue
     sse=S((yy-a*x)**2 for x,yy in P(Xx,Yy))
     if sse<bs:bs=sse;on=o
   return 0,on
  j=next(j for j in R(X(1,i-4),n)if y[j]>m+.4*e and y[U(n-1,j+1)]>m+.4*e and r[U(n-1,j+3)]>m+.4*e)
  if U(r[j+3:])<=m+.3*e:s0=j+1;continue
  return 1,(t[j-1]+t[j])/2
 s=next((j for j in R(n-1,0,-1)if y[j-1]<=m+h),0);e2=n-s;q=M(y[s:])
 if e2>=2 and q>m+h and (e2<7 or t[-1]-t[s]<14) and not(X(r[:s])>=q-h or (t[s]-t[s-1]>=3 and y[-1]<y[s]-.3*(y[s]-m))):return 4,None
 return 3,None
e=os.getenv;I=e('MAKEFUN_INPUT_DIR','/input');O=e('MAKEFUN_OUTPUT_DIR','/output');os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:
  t,v=json.load(open(I+'/'+f)).values();l,on=C(t,v)
  if on!=None:on=U(X(on,t[0]),t[-1])
 except:l,on=3,None
 json.dump({'label':L[l],'onset_time':on},open(O+'/'+f[:-3]+'.out','w'))
