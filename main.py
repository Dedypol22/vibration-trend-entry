import json as J,os
from math import log10 as G
R=range;N=len;Z=sorted;X=max;U=min;S=sum;P=zip
M=lambda a:((s:=Z(a))[N(a)//2]+s[~N(a)//2])/2
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
def C(t,v):
 y=[*map(G,v)];n=N(y);s=Z(y);k=X(R(n-1),key=lambda k:s[k+1]-s[k]);a=s[k];b=s[k+1];c=n-k-1
 if b-a>=.28 and c>=10 and(k<3 or s[k+1+c//2]+s[k+1+(c-1)//2]-s[(k+1)//2]-s[k//2]>=1.7):t,y=P(*[z for z in P(t,y)if z[1]>a]);n=N(y)
 if n<15 or t[-1]-t[0]<14:return 4,None
 H=lambda j:(t[j-1]+t[j])/2;t0=t[0];bt=[];by=[];st=[];bd=[];pk=-1;nb=0
 for i in R(n):
  k=(t[i]-t0)//2
  if k!=pk:bt+=t0+2*k+1,;by.append(cur:=[]);st+=i,;pk=k;nb+=1
  cur+=y[i],;bd+=nb-1,
 by=[M(a)for a in by];g=[M(by[X(0,i-1):i+2])for i in R(nb)];f=g[1:]+g[-1:];st+=n,;d=[b-a for a,b in P(by,by[1:])];e=M(d);h=U(X(.045,1.9*M([abs(x-e)for x in d])),.12);w=[a for a,b in P(by,bt)if b<=t0+.4*(t[-1]-t0)];mw=M(w);u=mw+.05;up=[x for x in w if x>u];nw=N(w);m=M(up)if N(up)>.3*nw and S((a>u)!=(b>u)for a,b in P(w,w[1:]))>=4 else M([x for x in w if x<=mw+.08]);s0=0
 for _ in R(99):
  i=next((i for i in R(s0,nb-1)if f[i]>m+h and f[i+1]>m+h and st[i]>=6 and t[st[i]-1]>=t0+10 and n-st[i]>=7 and bt[i]<=t[-1]-14),-1)
  if i<0:break
  D=X(by[i:])-m;e=M(by[-5:])-m;G2=nb-i;p3=g[i+5*G2//6]
  if e<=.55*D:
   W=f[i:i+11];p=i+W.index(X(W));Dp=X(by[p-1:p+2])-m;T=m+.55*D;b=p
   while b<nb-1 and by[b+1]>T:b+=1
   E=[k for k in R(p,U(nb,b+3))if by[k]>m+.2*D]or[p];Er=[j for j in R(st[E[0]],st[E[-1]+1])if y[j]>m+.25*D]
   if D>=.12 and N(Er)>=3 and b<nb-2 and M(by[b+1:])<=m+.55*Dp and X(f[b+2:])<=m+.7*Dp:
    s=t[Er[0]];r=y[Er[0]];q=next((j for j in Er if t[j]>=s+1),-1)
    if bt[E[0]]-bt[E[0]-1]>=5 and t[Er[-1]]-s<=3.5 and(q<0 or y[q]-m<=.6*(r-m)):s0=b+1;continue
    j=next((j for j in R(X(1,st[E[0]]-2),n)if U(y[j],y[U(n-1,j+1)])>m+.35*D),st[E[0]]);return 2,H(j)
   if e<2*h:s0=i+1;continue
  if e<h:break
  if p3-g[i+G2//6]>=.35*(p3-m):
   if g[U(nb-1,i+12)]-g[i]>6*((fi:=f[i])-m):
    j=X(R(i,nb-3),key=lambda j:g[j+3]-g[j])
    while j>i and g[j]>fi+.02:j-=1
    j=next((j for j in R(X(1,st[X(i,j-1)]),n)if M(y[j:j+3])>fi+.02),st[j]);on=H(j)
   elif(z:=g[i+3])-g[i]>=.05 and g[U(nb-1,i+12)]-g[U(nb-1,i+6)]<=.06 and p3-z>=.15:
    j=next((j for j in R(X(1,st[i-2]),n)if M(y[j:j+3])>m+.25*(z-m)),st[i]);on=H(j)
   else:
    mo=m-U(.5*(m-Z(w)[nw//4]),.05);B=bt[i:];Gg=g[i:];mx=S(B)/G2;my=S(Gg)/G2;k=st[X(0,i-8)];ts=t[k:];Ys=[yy-mo for yy in y[k:]];q=N(ts)//400+1;ts=ts[::q];Ys=Ys[::q]
    def A(o,p):
     Xx=[X(x-o,0)**p for x in B];aa=S(x*(yy-mo)for x,yy in P(Xx,Gg))/S(x*x for x in Xx);return S(U((yy-aa*X(x-o,0)**p)**2,.01)for x,yy in P(ts,Ys))
    B0=B[0];on=U(B0+4,min([(mx-(my-mo)/((S((x-mx)*(yy-my)for x,yy in P(B,Gg))/S((x-mx)**2 for x in B))or 1e-9),1)]+[(min(R(int(B0-30),int(B0+5),2),key=lambda oo:A(oo,p)),p)for p in(.5,1,2)],key=lambda c:A(U(B0+4,c[0]),c[1])*(1.1 if c[1]-1 else 1))[0])
   return 0,on
  v=m+.3*e;j=next((j for j in R(1,n)if y[j]>v and M(y[j:j+3])>m+.45*e and U(f[bd[j]+2:]or f[-1:])>v),st[i]);return 1,H(j)
 s=next((j for j in R(n-1,0,-1)if y[j-1]<=m+h),0);e2=n-s;q=M(y[s:])
 if e2>=2 and q>m+h and(e2<7 or t[-1]-t[s]<14)and not(X(by[:bd[s]]or[-9])>=q-h or(s and t[s]-t[s-1]>=3 and y[-1]<.7*y[s]+.3*m)):return 4,None
 return 3,None
e=os.getenv;I=e('MAKEFUN_INPUT_DIR','/input');O=e('MAKEFUN_OUTPUT_DIR','/output');os.makedirs(O,exist_ok=1)
for f in os.listdir(I):
 try:t,v=J.load(open(I+'/'+f)).values();l,on=C(t,v);on=on and U(X(on,t[0]),t[-1])
 except:l,on=3,None
 J.dump({'label':L[l],'onset_time':on},open(O+'/'+f[:-3]+'.out','w'))
