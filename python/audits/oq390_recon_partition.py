"""OQ-390 recon (2026-12-15): seed x model x draw partition, chi rank, seed-text leakage. Exploratory, post hoc. Run from repo root."""
import json,numpy as np,collections
R='outputs/coherent_a3966e7/pipeline_output.%s.json'
M={'flash':('flash2','flash3'),'haiku':('haiku2','haiku3'),'sonnet':('sonnet2','sonnet3'),'stealth':('stealth2','stealth3')}
legs=[l for m in M.values() for l in m]
D={}
for l in legs:
    d=json.load(open(R%l)); assert d['manifest']['code_commit_short']=='a3966e7'
    D[l]={x['id']:x for x in d['per_constraint']}
ids=sorted(set.intersection(*[set(v) for v in D.values()])); print('common seeds',len(ids),{l:len(D[l]) for l in legs})
P=['powerless','moderate','institutional','analytical']
def slope(x):
    try: s=x['drift_trajectory']['base_extractiveness']['series']; return s[-1]['v']-s[0]['v'] if len(s)>1 else None
    except Exception: return None
F={'eps':lambda x:x['base_extractiveness'],'supp':lambda x:x['suppression'],'theater':lambda x:x['theater_ratio'],'eps_change_over_time':slope,
 'purity':lambda x:x['purity_score'],'h1':lambda x:x['h1_band'],'n_victims':lambda x:len(x['victims'] or []),'n_benef':lambda x:len(x['beneficiaries'] or [])}
for q in P:
    F['d_'+q]=lambda x,q=q:(x['perspective_chi'].get(q) or {}).get('d'); F['chi_'+q]=lambda x,q=q:(x['perspective_chi'].get(q) or {}).get('chi')
def arr(f):
    A=np.full((len(ids),4,2),np.nan)
    for j,m in enumerate(M):
        for k,l in enumerate(M[m]):
            for i,c in enumerate(ids):
                v=f(D[l][c]); 
                if isinstance(v,(int,float)) and not isinstance(v,bool): A[i,j,k]=v
    return A
def vc(A):
    n,a,r=A.shape; g=A.mean(); s=A.mean((1,2)); m=A.mean((0,2)); c=A.mean(2)
    MSs=a*r*((s-g)**2).sum()/(n-1); MSm=n*r*((m-g)**2).sum()/(a-1)
    MSi=r*((c-s[:,None]-m[None]+g)**2).sum()/((n-1)*(a-1)); MSe=((A-c[:,:,None])**2).sum()/(n*a*(r-1))
    v=np.array([(MSs-MSi)/(a*r),(MSm-MSi)/(n*r),(MSi-MSe)/r,MSe]).clip(0); return v/v.sum() if v.sum() else v
rng=np.random.default_rng(1)
ker=np.array([c.split('__')[0] for c in ids]); G=collections.defaultdict(list)
for i,k in enumerate(ker): G[k].append(i)
print('kernels w/ >=2 common readings',sum(len(v)>1 for v in G.values()),'of',len(G))
def r(a,b): return np.corrcoef(a,b)[0,1]
def contrast(B): # subtract kernel mean
    o=[];
    for v in B: o.append(v-v.mean(0))
    return np.vstack(o)
print('%-22s %5s | seed model sxm draw | KERNEL-part / READING-contrast cross-model r (null95) within-model r'%('obs','n'))
ok=True
for k,f in F.items():
    A=arr(f); good=~np.isnan(A).any((1,2)); n=good.sum()
    if n<200: print(k,n,'skip'); continue
    v=vc(A[good])
    grp=[[i for i in g if good[i]] for g in G.values()]; grp=[g for g in grp if len(g)>1]
    C=A.mean(2); L=[C[g] for g in grp]; Z=contrast(L)
    pairs=[(a,b) for a in range(4) for b in range(a)]
    if (Z.std(0)<1e-9).any(): print(k,n,v.round(2),'zero-variance contrast'); continue
    cross=np.mean([r(Z[:,a],Z[:,b]) for a,b in pairs])
    null=[]
    for _ in range(300):
        W=np.vstack([np.column_stack([z[rng.permutation(len(z)),j] for j in range(4)]) for z in [x-x.mean(0) for x in L]])
        null.append(np.mean([r(W[:,a],W[:,b]) for a,b in pairs]))
    wi=np.mean([r(*contrast([A[g][:,j,:] for g in grp]).T) for j in range(4)])
    K=np.array([x.mean(0) for x in L]); kc=np.mean([r(K[:,a],K[:,b]) for a,b in pairs])
    print('%-22s %5d | %.2f %.2f %.2f %.2f | kern %.2f  read %.2f (%.2f)  within %.2f'%(k,n,*v,kc,cross,np.quantile(null,.95),wi))
print('--categorical: raw agree / kappa, within-model vs cross-model')
Cc={'claimed':'claimed_type','sig':'signature','cs_pattern':'cs_pattern','drift_terminal':'cs_drift_terminal','verdict':None}
for q in P: Cc['type_'+q]=q
Cc['gapdir']='g'
def get(x,k,v):
    if k=='verdict': return (x['verdict_join'] or {}).get('verdict')
    if k=='gapdir': return (x['cs_drift_gap'] or {}).get('direction')
    if k.startswith('type_'): return x['perspectives'].get(v)
    return x[v]
def kap(a,b):
    a=np.array(a,str);b=np.array(b,str);po=(a==b).mean();pe=sum((a==t).mean()*(b==t).mean() for t in set(a)|set(b)); return po,(po-pe)/(1-pe) if pe<1 else np.nan
for k,v in Cc.items():
    V={l:[get(D[l][c],k,v) for c in ids] for l in legs}
    w=np.mean([kap(V[a],V[b]) for a,b in M.values()],0); c=np.mean([kap(V[a],V[b]) for x in range(8) for y in range(x) if x//2!=y//2 for a,b in [(legs[x],legs[y])]],0)
    print('%-20s within %.2f k=%.2f | cross %.2f k=%.2f'%(k,*w,*c))
# held-out factor structure on seed profiles
use=['eps','supp','theater','eps_change_over_time','d_powerless','d_moderate','d_institutional','d_analytical']
T=np.stack([arr(F[u]).mean(2) for u in use],2); g=~np.isnan(T).any((1,2)); T=T[g]; T=T-T.mean(0); sd=T.std(0); keep=(sd>1e-6).all(0); print('feature sd by model',dict(zip(use,sd.round(3).T.tolist())))
T=T[:,:,keep]/sd[:,keep]; print('profile tensor',T.shape,[u for u,q in zip(use,keep) if q])
for m in range(4):
    s=np.linalg.svd(T[:,m],compute_uv=0)**2; print(list(M)[m],'variance per axis',(s/s.sum()).round(2))
S=np.linalg.svd(T.mean(1),full_matrices=False); print('seed-mean',(S[1]**2/(S[1]**2).sum()).round(2)); print('loadings',S[2][:3].round(2))
for tr,te in [((0,1),(2,3)),((0,2),(1,3)),((0,3),(1,2))]:
    a=T[:,tr].mean(1);b=T[:,te].mean(1);W=np.linalg.svd(a,full_matrices=False)[2]
    print(tr,te,'axis scores r, held-out models',[round(r(a@w,b@w),2) for w in W])
print('chi story x position: SVD energy (uncentred), share of rank 1..4')
for l in legs:
    X=np.array([[D[l][c]['perspective_chi'][q]['chi'] for q in P] for c in ids],float); s=np.linalg.svd(X,compute_uv=0)**2; print(l,(s/s.sum()).round(4))
E=arr(F['eps']); C=E.mean(2)
# is the cross-model eps agreement only "which type is it"? condition on the CONSENSUS claimed type
from collections import Counter
ty=np.array([Counter(D[l][c]['claimed_type'] for l in legs).most_common(1)[0][0] for c in ids])
una=np.array([len({D[l][c]['claimed_type'] for l in legs})==1 for c in ids]); print('unanimous claimed_type',una.mean().round(3))
for t,n in Counter(ty).most_common():
    g=(ty==t); 
    if n>25: print(t,n,'eps mean %.2f'%C[g].mean(),'cross-model r within type %.2f'%np.mean([r(C[g,a],C[g,b]) for a in range(4) for b in range(a)]), 'unanimous only n=%d r=%.2f'%((g&una).sum(),np.mean([r(C[g&una,a],C[g&una,b]) for a in range(4) for b in range(a)]) if (g&una).sum()>25 else np.nan))
x=np.sort(C.mean(1)); print('eps hist',np.histogram(x,np.arange(0,1.01,.1)))
import re
from collections import Counter
S={s['constraint_id']:s for s in json.load(open('prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json'))}
print('seeds found',sum(c in S for c in ids))
E=arr(F['eps']); C=E.mean(2); T=[S[c]['summary']+' '+S[c]['human_readable']+' '+S[c].get('expected_structural_delta','') for c in ids]
rx={'type words':r'\b(mountain|rope|snare|tangled|scaffold|piton)\b','metric words':r'\b(extracti\w*|epsilon|ε|suppress\w*|coerc\w*|theater)\b','digits .dd':r'\b0\.\d+'}
hit={k:np.array([bool(re.search(v,t,re.I)) for t in T]) for k,v in rx.items()}
cr=lambda g:np.mean([r(C[g,a],C[g,b]) for a in range(4) for b in range(a)])
ker=np.array([c.split('__')[0] for c in ids])
def sib(g):
    Z=[C[(ker==k)&g]-C[(ker==k)&g].mean(0) for k in set(ker) if ((ker==k)&g).sum()>1]; Z=np.vstack(Z); return len(Z),np.mean([r(Z[:,a],Z[:,b]) for a in range(4) for b in range(a)])
for k,h in hit.items(): print(k,'present in',h.sum(),'| eps cross-model r with %.2f without %.2f'%(cr(h) if h.sum()>20 else np.nan,cr(~h)))
cl=~np.any(list(hit.values()),0); print('clean of all: n',cl.sum(),'r %.2f'%cr(cl),'sibling contrast n,r',sib(cl))
from sklearn.feature_extraction.text import TfidfVectorizer; from sklearn.linear_model import RidgeCV; from sklearn.model_selection import GroupKFold,cross_val_predict
X=TfidfVectorizer(min_df=3,ngram_range=(1,2),sublinear_tf=True).fit_transform(T)
y=C.mean(1); pr=cross_val_predict(RidgeCV(np.logspace(-1,2,8)),X,y,groups=ker,cv=GroupKFold(10)); print('word-only prediction of consensus eps, held-out kernels r=%.2f'%r(pr,y))
R_=C-pr[:,None]; print('cross-model r of eps after removing word-only prediction %.2f'%np.mean([r(R_[:,a],R_[:,b]) for a in range(4) for b in range(a)]))
pat=re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*[^,]+,\s*(\w+),\s*(\w+),\s*(\w+),\s*(\w+),\s*(\w+)\s*\)',re.M)
H={}
for l in legs:
    for c in ids: H[l,c]=pat.findall(open(f'prolog/testsets_{l}/{c}.pl').read())
print('zero-stakeholder stories per leg',{l:sum(not H[l,c] for c in ids) for l in legs}); print('field vocab',[Counter(t[i] for v in H.values() for t in v).most_common(7) for i in range(5)])
def st(f):
    A=np.full((len(ids),4,2),np.nan)
    for j,m in enumerate(M):
        for k,l in enumerate(M[m]):
            for i,c in enumerate(ids):
                if H[l,c]: A[i,j,k]=f(H[l,c])
    return A
for nm,f in {'n_seats':len,'share payer':lambda h:np.mean([t[0]=='payer' for t in h]),'share benef':lambda h:np.mean([t[0]=='beneficiary' for t in h]),'share powerless':lambda h:np.mean(['powerless' in t for t in h]),'share institutional':lambda h:np.mean(['institutional' in t for t in h]),'share trapped':lambda h:np.mean(['trapped' in t for t in h]),'payers powerless':lambda h:np.mean([t[0]=='payer' and 'powerless' in t for t in h]),'share arbitrage/mobile':lambda h:np.mean([('arbitrage' in t) or ('mobile' in t) for t in h])}.items():
    A=st(f); g=~np.isnan(A).any((1,2)); A=A[g]; c=A.mean(2); kk=ker[g]; Z=np.vstack([c[kk==k]-c[kk==k].mean(0) for k in set(kk) if (kk==k).sum()>1])
    e=C[g].mean(1); print('%-24s n=%d seed/model/sxm/draw'%(nm,g.sum()),vc(A).round(2),'sibling-contrast r %.2f'%np.mean([r(Z[:,a],Z[:,b]) for a in range(4) for b in range(a)]),'corr w/ eps %.2f'%r(c.mean(1),e))
