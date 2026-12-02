import json,os,math
M=lambda a:sorted(a)[len(a)//2]
L=('sustained_rise','step_stable','spike_recovery','no_change','insufficient_data')
def C(t,v):
 y=[math.log10(x)for x in v];n=len(y);s=sorted(y);z=s[3*n//4]-.9
 k=[i for i in range(n)if y[i]>z];t=[t[i]for i in k];y=[y[i]for i in k];n=len(y);A=t[:]
 if n<15 or t[-1]-t[0]<14:return 4,None
 k=[i for i in range(n)if i==0 or i==n-1 or abs(y[i]-y[i-1])<=.3 or abs(y[i]-y[i+1])<=.3 or abs(y[i+1]-y[i-1])>=.2]
 t=[t[i]for i in k];y=[y[i]for i in k];n=len(y)
 d=[y[i+1]-y[i]for i in range(n-1)];md=M(d);q=M([abs(x-md)for x in d]);h=min(max(.05,1.9*q),.12);S=t[-1]-t[0]
 R=[M(y[max(0,i-4):i+1])for i in range(n)]
 w=[R[i]for i in range(5,n)if t[i]<=t[0]+.4*S]or R[:5];mw=M(w);up=[r for r in w if r>mw+.1];m=M(up)if len(up)>.35*len(w) and sum(1 for a,b in zip(w,w[1:])if (a>mw+.05)!=(b>mw+.05))>=4 else M([r for r in w if r<=mw+.08]);s0=0
 for _ in range(3):
  i=next((i for i in range(s0,n-2)if i>=6 and t[i-1]-t[0]>=10 and n-i>=7 and t[-1]-t[i]>=14 and R[i]>m+h and R[i+2]>m+h),-1)
  if i<0:break
  D=max(R[i:])-m
  if D<max(h,.06):break
  e=M(R[-8:])-m;G=n-i;p1=R[i+G//6];p2=R[i+G//2];p3=R[i+5*G//6]
  if e<=.55*D:
   p=i+R[i:].index(max(R[i:]));a=p
   while a>i and R[a-1]>m+.55*D:a-=1
   b=p
   while b<n-1 and R[b+1]>m+.55*D:b+=1
   E=[j for j in range(max(1,a-4),min(n,b+3))if y[j]>m+.4*D]
   if D>=.12 and len(E)>=3 and t[E[-1]]-t[E[0]]>=1 and n-1-b>=3 and M(y[b+1:])<=m+.55*D and max(R[b+4:]or R[-1:])<=m+.7*D:
    if t[a]-t[a-1]>=3 and t[b]-t[a]<=3 and M(y[a:(a+b)//2])>M(y[(a+b)//2:b+1])+.3*D:s0=b+1;continue
    j=next(j for j in range(max(1,a-3),n)if y[j]>m+.4*D and R[min(n-1,j+1)]>m+.25*D)
    return 2,(t[j-1]+t[j])/2
   s0=i+1;continue
  if e<h:break
  if p3-p1>=.35*(p3-m) and p3-p2>=.12*(p3-m):
   c1=t[i+G//6];c3=t[i+5*G//6];mid=(t[i-1]+t[i])/2
   if max(R[i:i+7])-min(R[i:i+7])<.35*(R[i]-m)+.02 and R[min(n-1,i+24)]-R[i]>4*(R[i]-m) and p3-p2<=p2-p1:
    j=max(range(i,n-6),key=lambda j:R[j+6]-R[j])
    while j>i and R[j-1]<=R[j]+.02 and R[j]>R[i]+.02:j-=1
    on=(t[j-1]+t[j])/2
   else:
    k2=min(n-1,i+6);sl=(R[k2]-R[i])/(t[k2]-t[i]);nx=n-i;mx=sum(t[i:])/nx;my=sum(y[i:])/nx;b=sum((t[j]-mx)*(y[j]-my)for j in range(i,n))/sum((t[j]-mx)**2 for j in range(i,n));X=[t[j-2]for j in range(i,n)];Y=R[i:];mx2=sum(X)/nx;my2=sum(Y)/nx;b2=sum((x-mx2)*(yy-my2)for x,yy in zip(X,Y))/sum((x-mx2)**2 for x in X);y4=sorted(y[j]for j in range(n)if t[j]<=t[0]+.4*S);q25=y4[len(y4)//4];mo=m-min(.5*(m-q25),.03)if m-q25<=.2 else m-min(.06,4*b);ol=((mx-(my-mo)/b)+(mx2-(my2-mo)/b2))/2 if b>0 and b2>0 else mid
    s1=math.sqrt(max(p1-mo,1e-6));s3=math.sqrt(max(p3-mo,1e-6));u1=(p1-mo)**2;u3=(p3-mo)**2;Yy=[y[j]-mo for j in range(i,n)]
    cand=[(t[i-2]-(R[i]-mo)/sl if sl>0 else mid,1),(ol,1),((c3*s1-c1*s3)/(s1-s3)if s1!=s3 else mid,2),((c3*u1-c1*u3)/(u1-u3)if u1!=u3 else mid,.5)]
    on=mid;bs=None
    for o,p in cand:
     o=min(mid,max(mid-30,o));X=[max(t[j]-o,0)**p for j in range(i,n)];dn=sum(x*x for x in X);a=sum(x*yy for x,yy in zip(X,Yy))/dn if dn else 0
     if abs(a*max(t[i]-o,0)**p-(R[i]-mo))>.6*(R[i]-mo)+.03 or a*max(t[i-5]-o,0)**p>(max(R[i-3],M(R[i-6:i-2]))-mo)+.5*h+.005:continue
     sse=sum((yy-a*x)**2 for x,yy in zip(X,Yy))
     if bs is None or sse<bs:bs=sse;on=o
   return 0,on
  j=next(j for j in range(max(1,i-4),n)if y[j]>m+.4*e and y[min(n-1,j+1)]>m+.4*e and R[min(n-1,j+3)]>m+.4*e)
  if min(R[j+3:])<=m+.3*e:s0=j+1;continue
  return 1,(t[j-1]+t[j])/2
 s=n-1
 while s>0 and y[s-1]>m+h:s-=1
 e2=n-s
 if e2>=2 and M(y[s:])>m+h and (e2<7 or t[-1]-t[s]<14):
  tf=t[s];tp=max([x for x in A if x<tf]or[t[s-1]])
  if not(max(R[:s])>=M(y[s:])-h or (t[s]-t[s-1]>=3 and y[-1]<y[s]-.3*(y[s]-m))):return 4,None
 return 3,None
I=os.environ.get('MAKEFUN_INPUT_DIR','/input');O=os.environ.get('MAKEFUN_OUTPUT_DIR','/output')
os.makedirs(O,exist_ok=True)
for f in os.listdir(I):
 if f.endswith('.in'):
  try:
   d=json.load(open(os.path.join(I,f)));t=d['timestamps'];l,on=C(t,d['values'])
   if on is not None:on=min(max(on,t[0]),t[-1])
  except Exception:l,on=3,None
  json.dump({'label':L[l],'onset_time':on},open(os.path.join(O,f[:-3]+'.out'),'w'))
