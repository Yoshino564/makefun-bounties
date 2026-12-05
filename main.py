# vibration trend, log domain: floor/level/glitch clean, spike, CUSUM step.
import json,os
from math import log10 as L
from bisect import bisect_left as B
def M(x):
 s=sorted(x);n=len(s)
 return s[n//2]if n%2 else .5*(s[n//2-1]+s[n//2])if n else 0.
def A(x):return sum(x)/len(x)if x else 0.
def F(v):
 n=len(v);f=[0]*n
 if n<4:return f
 o=sorted(range(n),key=lambda i:v[i]);g=0;k=-1
 for i in range(n-1):
  d=v[o[i+1]]-v[o[i]]
  if d>g:g,k=d,i
 if k<0 or g<L(1.8):return f
 lo=k+1;up=n-lo
 if lo>=.45*n and up>=.3*n:return f
 t=.5*(v[o[k]]+v[o[k+1]])
 if lo>=.45*n:
  u=[x>=t for x in v];c=0;p=u[0]
  for x in u[1:]:
   if x!=p:c+=1
   p=x
  if c<5 and g<L(6.):return f
 return[1 if x<t else 0 for x in v]
def R(t,v,a):
 n=len(v);I=[i for i in range(n)if a[i]]
 if len(I)<10:return a
 t0,t1=t[I[0]],t[I[-1]];s=t1-t0
 if s<=0:return a
 o=sorted(I,key=lambda i:v[i]);g=0;k=-1
 for i in range(len(o)-1):
  d=v[o[i+1]]-v[o[i]];ln=i+1;un=len(o)-ln
  if ln<.2*len(o) or un<.2*len(o):continue
  if d>g:g,k=d,i
 if k<0 or g<L(1.5):return a
 lo=o[:k+1];a0=min(t[i]for i in lo);a1=max(t[i]for i in lo)
 if a0>t0+s/3 or a1<t0+2*s/3:return a
 th=.5*(v[o[k]]+v[o[k+1]]);c=0;p=None
 for i in I:
  cu=v[i]<th
  if p is not None and cu!=p:c+=1
  p=cu
 if c<4:return a
 b=list(a)
 for i in lo:
  if v[i]<th:b[i]=0
 return b
def G(v,a):
 n=len(v);g=[0]*n;I=[i for i in range(n)if a[i]]
 if len(I)<9:return g
 x=[v[i]for i in I];r=[]
 for j in range(len(x)):
  w=sorted(x[max(0,j-4):j+5]);r.append(x[j]-M(w))
 d=M([abs(z)for z in r])or 0.;th=max(.12,3*d);m=len(x)
 for j,i in enumerate(I):
  if abs(r[j])<=th:continue
  s=1 if r[j]>0 else-1;ok=0
  for k in(j-1,j+1):
   if 0<=k<m and r[k]*s>th*.5:ok=1;break
  if not ok:g[i]=1
 return g
def P(t,v,I):
 m=len(I)
 if m<20:return None
 x=[v[i]for i in I];y=sorted(x);b=y[int(.3*(len(y)-1))]
 sl=L(1.5);bl=L(1.35);j=0
 while j<m:
  if x[j]-b>=sl:
   a=j
   while j<m and x[j]-b>=sl*.7:j+=1
   e=j
   if e-a>=3 and t[I[e-1]]-t[I[a]]>=2. and a>=6 and m-a>=7 and m-e>=7:
    pm=M(x[:a]);qm=M(x[e:]);wm=A(x[a:e])
    if t[I[a-1]]-t[I[0]]>=10. and t[I[-1]]-t[I[a]]>=14. and wm-pm>=sl and qm-pm<=bl:return .5*(t[I[a-1]]+t[I[a]])
  else:j+=1
 return None
def S(v,I):
 m=len(I)
 if m<13:return None,0.
 x=[v[i]for i in I];p=[0.]
 for z in x:p.append(p[-1]+z)
 b=None;bs=0.
 for k in range(6,m-6):
  a=p[k]/k;c=(p[m]-p[k])/(m-k);d=c-a
  if d<=0:continue
  sc=k*(m-k)/m*d*d
  if sc>bs:bs,b=sc,(k,10.**d)
 if not b or b[1]<1.15:return None,0.
 return b
def O(t,v,I,k,pm):
 for j in range(k+1):
  nx=I[j:j+5]
  if len(nx)<3:continue
  if A([v[i]for i in nx])-pm<L(1.15):continue
  up=I[j:k]
  if up and A([v[i]for i in up])-pm<L(1.1):continue
  return t[I[0]]if j==0 else .5*(t[I[j-1]]+t[I[j]])
 return .5*(t[I[k-1]]+t[I[k]])
def C(t,vs):
 n=len(vs)
 if n<4:return"insufficient_data",None
 v=[L(x)for x in vs];f=F(v);a=[not f[i]for i in range(n)];a=R(t,v,a);g=G(v,a)
 A_=[i for i in range(n)if a[i]]
 if len(A_)<15 or t[A_[-1]]-t[A_[0]]<14.:return"insufficient_data",None
 I=[i for i in A_ if not g[i]]
 o=P(t,v,I)
 if o is not None:return"spike_recovery",round(o,4)
 k,_=S(v,I)
 if k is not None:
  pm=A([v[i]for i in I[:k]]);o=O(t,v,I,k,pm)
  ft=[t[i]for i in I];j=B(ft,o);pr=I[:j];po=I[j:]
  ps=t[pr[-1]]-t[pr[0]]if len(pr)>=2 else 0.;qs=t[po[-1]]-t[po[0]]if len(po)>=2 else 0.
  if len(pr)>=6 and ps>=10. and len(po)>=7 and qs>=14.:
   po2=I[k:];q=max(1,len(po2)//4)
   fq=A([v[i]for i in po2[:q]]);lq=A([v[i]for i in po2[-q:]])
   return("sustained_rise"if 10.**(lq-fq)>=1.4 else"step_stable"),round(o,4)
  return"insufficient_data",None
 tl=I[-5:];hd=I[:-5]
 if len(hd)>=6 and len(tl)>=2:
  hm=A([v[i]for i in hd]);tm=A([v[i]for i in tl])
  if 10.**(tm-hm)>=1.15:
   md=.5*(t[hd[-1]]+t[tl[0]])
   if t[I[-1]]-md<7.:return"insufficient_data",None
 return"no_change",None
def main():
 i=os.environ.get("MAKEFUN_INPUT_DIR","/input");o=os.environ.get("MAKEFUN_OUTPUT_DIR","/output")
 os.makedirs(o,exist_ok=True)
 for n in sorted(os.listdir(i)):
  if not n.endswith(".in"):continue
  s=n[:-3]
  with open(os.path.join(i,n))as f:d=json.load(f)
  l,on=C(d["timestamps"],d["values"])
  with open(os.path.join(o,s+".out"),"w")as f:f.write(json.dumps({"label":l,"onset_time":on})+"\n")
if __name__=="__main__":main()
