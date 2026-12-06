import os as O,json as J,math as H
R=range;N=len;S=sum;X=max;U=min;Z=sorted
M=lambda a:((s:=Z(a))[N(a)//2]+s[~N(a)//2])/2
def C(t,v):
 y=[H.log10(x)for x in v];n=N(y);s=Z(y)
 if n>1:
  d=[s[i+1]-s[i]for i in R(n-1)];k=d.index(X(d));V=M(s[k+1:])-M(s[:k+1])
  if d[k]>.3 and n-k>8 and V>.8 and(k<3 or V>1):t,y=zip(*[(t[i],y[i])for i in R(n)if y[i]>s[k]]);n=N(y)
 if n<15 or t[-1]-t[0]<14:return 4,0
 E=t[0];B={}
 for i in R(n):B.setdefault((t[i]-E)//2,[]).append(y[i])
 V=[E+2*k+1 for k in B];W=[M(v)for v in B.values()];K=N(V);Q=[0]
 for v in B.values():Q+=[Q[-1]+N(v)]
 g=[M(W[X(0,i-1):i+2])for i in R(K)];f=g[1:]+g[-1:];d=[b-a for a,b in zip(W,W[1:])];F=M(d);h=U(X(.045,1.9*M([abs(x-F)for x in d])),.12);w=[b for b,tb in zip(W,V)if tb<=E+.4*(t[-1]-E)];Y=M(w);u=Y+.05;T=[x for x in w if x>u]
 m=M(T)if N(T)>.3*N(w)and S((a>u)!=(b>u)for a,b in zip(w,w[1:]))>3 else M([x for x in w if x<=Y+.08])
 P=m+h;L=0
 while L<K-1:
  i=next((j for j in R(L,K-1)if f[j]>P and f[j+1]>P and Q[j]>5 and t[Q[j]-1]>=E+10 and n-Q[j]>6 and V[j]<=t[-1]-14),-1)
  if i<0:break
  G,A,e,o=X(g[i:])-m,X(W[i:])-m,M(W[-5:])-m,i+W[i:].index(X(W[i:]))
  if e<=.5*A and A>=.12:
   a=b=o
   while a>0 and W[a-1]>m+.45*A:a-=1
   while b<K-1 and W[b+1]>m+.45*A:b+=1
   F=X(W[o-1:o+2])-m;T=[j for j in R(Q[a-1],Q[U(K,b+2)])if y[j]>m+.4*A]
   if N(T)>=3 and b<=K-4 and M(W[b+1:])<=m+.5*F and X(f[b+2:])<=m+.7*F and S(x>m+.7*A for x in g[:a])<2 and M(W[a-3:a-1])<=m+.15*A:
    q=next((j for j in T if t[j]>=t[T[0]]+1),-1)
    if V[a]-V[a-1]>=5 and t[T[-1]]-t[T[0]]<=3.5 and(q<0 or y[q]-m<=.6*(y[T[0]]-m)):L=b+1;continue
    j=next((j for j in R(Q[a]-2,n-1)if U(y[j],y[j+1])>m+.35*A),n)
    if j<n:return 2,(t[j-1]+t[j])/2
  if G<U(.06,1.2*h)or e<h:break
  if S(x>P for x in W[i:])<.6*(K-i):L=i+1;continue
  q=(K-i)//3 or 1;T=M(g[-q:])
  if T-M(g[i:i+q])>=.45*(T-m):
   Y=g[U(K-1,i+12)];F=f[i]
   if Y-g[i]>6*(F-m):
    j,r=i,-1e9
    for k in R(i,K-3):
     d=g[k+3]-g[k]
     if d>r:r,j=d,k
    while j>i and g[j]>F+.02:j-=1
    l=Q[X(i,j-1)];k=next((k for k in R(l,n)if M(y[k:k+3])>F+.02),Q[j])
    return 0,(t[k-1]+t[k])/2
   F=g[U(K-1,i+3)]
   if F-g[i]>=.05 and Y-g[U(K-1,i+6)]<=.06 and T-F>=.15:
    k=next((k for k in R(Q[i-2],n)if M(y[k:k+3])>m+.25*(F-m)),Q[i])
    return 0,(t[k-1]+t[k])/2
   Y=m-U(.5*(m-Z(w)[N(w)//4]),.05);F=int(V[i]);b=[(V[j],g[j]-Y)for j in R(i,K)];l=Q[X(0,i-8)];K=[(t[j],y[j]-Y)for j in R(l,n,(n-l)//120 or 1)]
   def A(o,p):
    q=S(X(x-o,0)**p*yy for x,yy in b)/(S(X(x-o,0)**(2*p)for x,yy in b)or 1)
    return S(U((yy-q*X(x-o,0)**p)**2,.01)for x,yy in K)
   l=0;V=1e9
   for p in(.5,1,2):
    T,W=U((A(o,p),o)for o in R(F-30,F+5,2))
    T*=1.1 if p!=1 else 1
    if T<V:V,l=T,W
   return 0,X(U(F+4,l)+(1 if F-l>15 else 0),E+6)
  j=next((k for k in R(Q[i-1],n)if y[k]>m+.3*e and M(y[k:k+3])>m+.45*e),-1)
  if j<6 or t[j-1]<E+10:break
  return 1,(t[j-1]+t[j])/2
 s=next((j+1 for j in R(n-1,-1,-1)if y[j]<=P),0);e=n-s
 if e>=2 and(e<7 or t[-1]-t[s]<14):
  F=M(y[s:])
  if F>m+.06:
   Y=X([g[j]for j in R(K)if V[j]<t[s]-1]or[-9])
   if not(Y>=F-h or(s>0 and t[s]-t[s-1]>=3 and y[-1]<y[s]-.3*(y[s]-m))):return 4,0
 return 3,0
L="sustained_rise step_stable spike_recovery no_change insufficient_data".split()
K=lambda l,o:{"label":L[l],"onset_time":o}
I,D=O.getenv('MAKEFUN_INPUT_DIR','/input'),O.getenv('MAKEFUN_OUTPUT_DIR','/output')
O.makedirs(D,511,1)
for f in O.listdir(I):
 try:l,o=C(*J.load(open(I+'/'+f)).values());r=K(l,o or None)
 except:r=K(3,None)
 J.dump(r,open(D+'/'+f[:-3]+'.out','w'))
