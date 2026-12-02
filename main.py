import json,os
from math import log10,sqrt
from bisect import bisect_left as B,bisect_right as R
def M(a):
 s=sorted(a);n=len(s);return s[n//2] if n%2 else(s[n//2-1]+s[n//2])/2
def C(t,v):
 n=len(t);y=[log10(x) for x in v];sy=sorted(y);act=list(range(n));tr=0
 for g,i in sorted(((sy[i+1]-sy[i],i)for i in range(n-1)),reverse=True):
  if g<.17 or tr>=3:break
  tr+=1;th=sy[i];L=[j for j in range(n)if y[j]<=th];U=[j for j in range(n)if y[j]>th]
  if len(U)<4:continue
  ut=[t[j] for j in U];su=sum(t[j]<ut[0]for j in L)>=3 and sum(t[j]>ut[-1]for j in L)>=3;ok=0
  if len(L)<=3:ok=1
  elif M([y[j]for j in U])-M([y[j]for j in L])>=.85 and not su:ok=1
  elif sum(x<t[L[len(L)//2]]for x in ut)>=.15*len(U):
   for j in L:
    if B(ut,t[j])>=3 and len(ut)-R(ut,t[j])>=3:ok=1;break
  if ok:act=U;break
 ta=[t[j]for j in act];ya=[y[j]for j in act]
 if len(ta)<15 or ta[-1]-ta[0]<14:return"insufficient_data",None
 m=len(ta);gl=set()
 for i in range(1,m-1):
  if abs(ya[i]-ya[i-1])>.3 and abs(ya[i]-ya[i+1])>.3 and abs(ya[i+1]-ya[i-1])<.2:gl.add(i)
 if m>=3:
  if abs(ya[0]-ya[1])>.35 and abs(ya[0]-ya[2])>.35 and abs(ya[1]-ya[2])<.2:gl.add(0)
  if abs(ya[-1]-ya[-2])>.35 and abs(ya[-1]-ya[-3])>.35 and abs(ya[-2]-ya[-3])<.2:gl.add(m-1)
 tc=[ta[i]for i in range(m)if i not in gl];yc=[ya[i]for i in range(m)if i not in gl];n=len(tc)
 if n<10:return"no_change",None
 d=[yc[i+1]-yc[i]for i in range(n-1)];md=M(d);sg=1.4826*M([abs(x-md)for x in d])/sqrt(2)
 th=max(.045,1.7*sg);Dm=max(.06,1.7*sg);sp=tc[-1]-tc[0];w=min(max(12,.15*sp),25)
 bs=[yc[i]for i in range(n)if tc[i]<=tc[0]+w];m1=M(bs)if len(bs)>=4 else M(yc[:6])
 P=[M(yc[i:i+5])for i in range(n-4)]
 def W(k):
  j=B(tc,tc[k]+14,k)
  if j-k<4:
   j=min(n,k+4)
   while j>k and tc[j-1]>tc[k]+21:j-=1
  sg2=sorted(yc[k:j])
  if len(sg2)>48:sg2=sg2[::(len(sg2)+23)//24]
  return M(sg2),sg2[len(sg2)//4]
 def scan(km,t2):
  def hit(k):
   if tc[k-1]-tc[0]<10:return 0
   if t2==2:return k+2<n and yc[k]>m1+th and M(yc[k:k+3])>m1+th
   if t2:return k+1<len(P)and P[k]>m1+th and P[k+1]>m1+th
   a,b=W(k),W(k+1);return a[0]>m1+th and b[0]>m1+th and a[1]>m1+.3*th and b[1]>m1+.3*th
  k=max(6,km);st=max(1,n//4000)
  while k<n and n-k>=7 and tc[-1]-tc[k]>=14:
   if hit(k):
    for kk in range(max(6,k-st+1,km),k):
     if hit(kk):return kk
    return k
   k+=st
 def thirds(k):
  t0,t1=tc[k],tc[-1];e1=B(tc,t0+(t1-t0)/3,k);e2=B(tc,t0+2*(t1-t0)/3,k);ps=[]
  for a,b in((k,e1),(e1,e2),(e2,n)):
   if b-a>=1:
    sg2=yc[a:b]
    if len(sg2)>200:sg2=sg2[::(len(sg2)+99)//100]
    ps.append(M(sg2))
   else:ps.append(None)
  if any(p is None for p in ps):
   q=(n-k)//3;ps=[M(yc[k:k+q]),M(yc[k+q:k+2*q]),M(yc[k+2*q:])]
  return ps
 def ro(k,p1,p3):
  def cr(ba,ep,j0):
   j=j0
   while j+3<len(P)and tc[j]<=tc[k]+25:
    if P[j]>ba+ep and P[j+3]>ba+ep:return j
    j+=1
   return k
  ep=max(.04,.12*(p3-m1),1.4*sg);jd=cr(m1,ep,max(0,k-6));bases=[m1]
  if k>=8:
   sr=sorted(yc[:k]);tq=sr[k//10:k-k//10];mb=sum(tq)/len(tq)
  else:mb=m1
  if abs(mb-m1)>.015:bases.append(mb)
  pa=0;pl=W(k)[0]
  if pl>m1+th:
   jd2=len(P)-1
   for j in range(k,len(P)):
    if P[j]>pl+.05:jd2=j;break
   run=[];gp=0;i=min(jd2+2,n-1)
   while i>=0:
    if abs(yc[i]-pl)<=.05:run.append(i);gp=0
    else:
     gp+=1
     if gp>1:break
    i-=1
   if len(run)>=4 and tc[run[0]]-tc[run[-1]]>=6:
    st=[tc[i]for i in run];syy=[yc[i]for i in run];mt=sum(st)/len(st);my=sum(syy)/len(syy)
    dn=sum((x-mt)**2 for x in st);sl=sum((x-mt)*(yy-my)for x,yy in zip(st,syy))/dn if dn>0 else 0
    j3=min(jd2+6,len(P)-1);psl=(P[j3]-P[jd2])/max(tc[min(j3+2,n-1)]-tc[min(jd2+2,n-1)],1)
    if sl<=.002 and psl>0 and sl<=.15*psl:bases.append(pl);pa=1
  lo=max(tc[0],tc[k]-35);bins=[]
  for wb in((6.,12.)if tc[-1]-lo>=70 else(max(3.5,(tc[-1]-lo)/8),)):
   x=lo
   while x<tc[-1]:
    a=B(tc,x);b=B(tc,x+wb)
    if b>a:
     sg2=yc[a:b]
     if len(sg2)>60:sg2=sg2[::(len(sg2)+29)//30]
     bins.append((sum(sg2)/len(sg2),min(b-a,10)/2,x,x+wb))
    x+=wb
  def fit(ba,o,cn=1):
   s=ps=pw2=s2=s3=s4=r0=r1=0.;post=[];pw=12 if(pa and ba==pl)else 25
   for yy,w,b0,e in bins:
    if e<=o:
     if e>o-pw:ps+=w*(yy-ba)**2;pw2+=w
    else:
     L=e-b0;u1=max(0.,b0-o);u2=e-o;A1=(u2*u2-u1*u1)/(2*L);A2=(u2**3-u1**3)/(3*L)
     wd=w/(1+(u1+u2)/36)**2;post.append((A1,A2,u1,u2,L,yy,wd));dd=yy-ba
     s2+=wd*A1*A1;s3+=wd*A1*A2;s4+=wd*A2*A2;r0+=wd*A1*dd;r1+=wd*A2*dd
   if len(post)<3:return 1e18,0,0
   dt=s2*s4-s3*s3
   if abs(dt)<1e-12:return 1e18,0,0
   a=(r0*s4-r1*s3)/dt;b=(s2*r1-s3*r0)/dt
   if cn and a<0:a=0;b=max(0.,r1/s4)if s4>0 else 0
   for A1,A2,u1,u2,L,yy,wd in post:s+=wd*(yy-ba-a*A1-b*A2)**2
   if pw2>0:s+=10*ps/pw2
   if cn:
    from math import exp
    for r in(.01,.02,.04,.08):
     sx=sxx=0.;xs=[]
     for A1,A2,u1,u2,L,yy,wd in post:
      X=(exp(r*u2)-exp(r*u1))/(r*L)-(u2-u1)/L;xs.append(X);sx+=wd*X*(yy-ba);sxx+=wd*X*X
     if sxx>0:
      A=sx/sxx
      if A>0:
       se=sum(wd*(yy-ba-A*X)**2 for X,(A1,A2,u1,u2,L,yy,wd)in zip(xs,post))+(10*ps/pw2 if pw2>0 else 0)
       if se<s:s=se;b=-9;a=A*r
   return s,b,a
  best=bp=(1e18,(tc[k-1]+tc[k])/2,0,m1);olo=max(tc[3],tc[k]-30);ohi=min(tc[-1]-10,max(tc[k]+10,tc[jd]+15))
  for ba in bases:
   o=olo
   while o<=ohi:
    v,b,a=fit(ba,o)
    if v<best[0]:best=(v,o,b,ba)
    if pa and ba==pl and v<bp[0]:bp=(v,o,b,pl)
    o+=.5
  o=best[1]
  for ba in bases:
   for do in(-.25,.25):
    v,b,a=fit(ba,o+do)
    if v<best[0]:best=(v,o+do,b,ba)
  if pa and best[3]!=pl and bp[0]<=1.3*best[0]:best=bp
  on=best[1]
  if best[2]!=-9 and best[3]!=pl and not pa and -5<=tc[jd]-best[1]<=15:
   of=max(olo,tc[jd]-2);_,b2,a2=fit(best[3],of,0)
   if b2<0:
    tm=tc[min(jd+2,n-1)];sl=a2+2*b2*max(tm-of,0)
    if sl>.002:on=tm-min(10,max(.02,m1+ep-best[3])/sl)
   elif b2>0:
    oq=of-a2/(2*b2)
    if best[1]-15<=oq<=ohi and fit(best[3],oq)[0]<=1.1*best[0]:on=oq
    else:
     o=max(olo,best[1]-15)
     while o<best[1]:
      if fit(best[3],o)[0]<=1.1*best[0]:on=o;break
      o+=.5
  return min(max(on,tc[0]),tc[-1])
 def shape(k):
  pk=max(P[k:])
  if pk<m1+Dm:return
  p1,p2,p3=thirds(k);pe=M(yc[min(B(tc,tc[-1]-10),n-5):])
  pk3=max(M(yc[i:i+3])for i in range(k,n-2))if n-k>=3 else pk
  pk2=sorted(yc[k:k+10])[-2]if n-k>=2 else pk;D=max(pk,pk3,pk2)-m1
  if pe-m1<=.5*D and p3<pk-.3*D:
   cl=[]
   for i in[i for i in range(k,n)if yc[i]>m1+.5*D]:
    if cl and i-cl[-1][-1]<=3 and tc[i]-tc[cl[-1][-1]]<=4 and min(yc[cl[-1][-1]:i+1])>=m1+.3*D:cl[-1].append(i)
    else:cl.append([i])
   ip=k+P[k:].index(pk);E=[];rg=0
   for c in cl:
    if c[0]<ip+5 and c[-1]>=ip:E=c
   emx=max([yc[i]for i in E],default=m1)
   for c in cl:
    if c is not E and len(c)>=2 and tc[c[-1]]-tc[c[0]]>=.8 and len(c)/(c[-1]-c[0]+1)>=.7 and max(yc[i]for i in c)>=emx-.15*D:rg=1
   vf=0
   if((len(E)>=3 and tc[E[-1]]-tc[E[0]]>=1 and D>=.12)or(len(E)==2 and D>=.18 and tc[E[-1]]-tc[E[0]]>=1.2))and not rg:
    rc=yc[E[-1]+1:]
    if len(rc)>=3 and M(rc)<=m1+.5*D and tc[E[-1]]-tc[E[0]]<=.7*(tc[-1]-tc[k])and len(E)/(E[-1]-E[0]+1)>=(.55 if len(E)>=3 else .5):vf=1
   if vf:
    h=len(E)//2;gb=E[0]>0 and tc[E[0]]-tc[E[0]-1]>=3;em=max(yc[i]for i in E)
    eh=[i for i in E if yc[i]>m1+.5*(em-m1)]
    if gb and tc[eh[-1]]-tc[eh[0]]<=1.8 and yc[E[0]]>=em-.15*(em-m1)and M([yc[i]for i in E[:h]])>M([yc[i]for i in E[h:]])+.3*D:return"rescan",E[-1]+1
    on=(tc[k-1]+tc[k])/2
    for j in range(max(1,E[0]-2),n-2):
     if yc[j]>m1+.6*D and M(yc[j:j+3])>m1+.45*D:on=(tc[j-1]+tc[j])/2;break
    return"spike_recovery",on
   if pe-m1<Dm:return
  if pe-m1>=Dm:
   wj=[yc[i]for i in range(k,n)if tc[k]+12<=tc[i]<=tc[k]+30]
   if len(wj)>=3 and M(wj)<=m1+th:
    i=k;last=k;gp=0
    while i<n:
     if yc[i]>m1+th:last=i;gp=0
     else:
      gp+=1
      if gp>2:break
     i+=1
    if tc[last]-tc[k]<10:return"rescan",B(tc,tc[k]+30)
   fr=sum(yc[i]>m1+th for i in range(k,n))/(n-k);hf=sorted(yc[k+(n-k)//2:])
   if fr<.65 or hf[len(hf)//4]<=m1+.4*Dm:return
   t90=next((tc[i]for i in range(k,len(P))if P[i]>=m1+.9*(p3-m1)),tc[-1])
   sp2=[(tc[i+2],P[i])for i in range(k,len(P))if tc[i]>=tc[k]+15]
   slp=1
   if len(sp2)>=3:
    mt=sum(x for x,_ in sp2)/len(sp2);my=sum(yy for _,yy in sp2)/len(sp2)
    dn=sum((x-mt)**2 for x,_ in sp2);slp=sum((x-mt)*(yy-my)for x,yy in sp2)/dn if dn>0 else 1
   if slp>.35*(p3-m1)/(tc[-1]-tc[k])and p3-m1>=Dm and p3-p1>=.35*(p3-m1)and(p3-p2>=.12*(p3-m1)or(t90-tc[k]>=15 and pe>p2+.08*(p3-m1))):return"sustained_rise",ro(k,p1,p3)
   on=(tc[k-1]+tc[k])/2;pp=max([P[i]for i in range(k-4)if tc[i]>=tc[k]-30],default=m1)if k>=5 else m1
   t55=max(m1+.55*(pe-m1),pp+.02)
   for j in range(max(1,k-5),n-2):
    if yc[j]>m1+.3*(pe-m1)and M(yc[j:j+5])>t55:
     wj=[yc[i]for i in range(j,n)if tc[j]+8<=tc[i]<=tc[j]+16]
     if len(wj)<2 or M(wj)>t55:on=(tc[j-1]+tc[j])/2;break
   return"step_stable",on
 k0=scan(6,0)
 if k0 is None:k0=scan(6,1)
 if k0 is None:k0=scan(6,2)
 if k0 is not None:m1=M(yc[:k0])
 km=6;res=None
 for _ in range(4):
  k=scan(km,0)
  if k is None:k=scan(km,1)
  if k is None:k=scan(km,2)
  if k is None and km==6:k=k0
  if k is None:break
  r=shape(k)
  if r is None:break
  if r[0]=="rescan":km=r[1];continue
  res=r;break
 if res:return res[0],min(max(res[1],t[0]),t[-1])
 sf=None
 for s in range(n-2,max(0,n-120)-1,-1):
  sg2=yc[s:]
  if M(sg2)>m1+Dm and sum(x>m1+th for x in sg2)>=.8*len(sg2):sf=s
 if sf is None:return"no_change",None
 s=sf;sg2=yc[s:];e=sum(x>m1+th for x in sg2)
 if s>=6 and tc[s-1]-tc[0]>=10 and e>=7 and tc[-1]-tc[s]>=14:
  r=shape(s)
  if r and r[0]!="rescan":return r[0],min(max(r[1],t[0]),t[-1])
  return"no_change",None
 fe=s+next(i for i,x in enumerate(sg2)if x>m1+th)
 if(max(P[:max(1,fe-4)])if fe>=1 else m1)>=M(sg2)-th:return"no_change",None
 if fe>0 and tc[fe]-tc[fe-1]>=3 and yc[-1]<yc[fe]-.3*(yc[fe]-m1):return"no_change",None
 if 2<=e<=6 or(e>=7 and tc[-1]-tc[s]<14):return"insufficient_data",None
 return"no_change",None
idir=os.environ.get("MAKEFUN_INPUT_DIR","/input");odir=os.environ.get("MAKEFUN_OUTPUT_DIR","/output")
os.makedirs(odir,exist_ok=True)
for fn in sorted(os.listdir(idir)):
 if not fn.endswith(".in"):continue
 try:
  d=json.load(open(os.path.join(idir,fn)));lab,on=C(d["timestamps"],d["values"])
 except Exception:lab,on="no_change",None
 open(os.path.join(odir,fn[:-3]+".out"),"w").write(json.dumps({"label":lab,"onset_time":on}))
