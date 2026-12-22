# Expected values for every scratch-computed number quoted in Chapter 5, §5.3.
# Independent Python check (30 Oct 2026). Mirrors analyses/speech_music/results_section3_values.R key for key.
import pandas as pd, numpy as np, itertools
from scipy import stats
# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"); keep them as text after reading.
import pandas as _pd_pseudo
_PSEUDO_ID_COLS = ['performer', 'player', 'performers', 'dropped_performer', 'leave_one_out_most_influential', 'largest_departure', 'largest_mismatch', 'strongest_negative', 'strongest_positive', 'source_name']
_pseudo_orig_read_csv = _pd_pseudo.read_csv
def _pseudo_read_csv(*args, **kwargs):
    d = _pseudo_orig_read_csv(*args, **kwargs)
    if isinstance(d, _pd_pseudo.DataFrame):
        for c in _PSEUDO_ID_COLS:
            if c in d.columns and _pd_pseudo.api.types.is_numeric_dtype(d[c]):
                d[c] = d[c].map(lambda v: None if _pd_pseudo.isna(v) else "%02d" % int(round(v)))
    return d
_pd_pseudo.read_csv = _pseudo_read_csv
# -----------------------------------------------------------------------------

U='output/'  # run from the project root: python3 docs/speech_music/checks/results_section3_expected_values.py
out={}
def put(k,v): out[k]=float(v)
r=lambda x,y: stats.pearsonr(x,y)[0]
rho=lambda x,y: stats.spearmanr(x,y)[0]
def pcor(x,y,Z):
    Z=np.column_stack([np.ones(len(x))]+[np.asarray(z,float) for z in Z])
    rx=x-Z@np.linalg.lstsq(Z,x,rcond=None)[0]; ry=y-Z@np.linalg.lstsq(Z,y,rcond=None)[0]
    return stats.pearsonr(rx,ry)[0]
MV={'542a':'Fantasia','542b':'Fugue','MI':'MI','MIV':'MIV'}; MVS=['Fantasia','Fugue','MI','MIV']
# speech
sp=pd.read_csv(U+'speech_music/summaries/speech_sample_measure_table.csv')
npv=sp.pivot(index='performer',columns='sample',values='nPVI')
rate=sp.pivot(index='performer',columns='sample',values='speaking_rate')
scv=sp.pivot(index='performer',columns='sample',values='cv_syllable_duration_pct')
eng=sp.drop_duplicates('performer').set_index('performer').native_language_group.eq('English')
# note nPVI
nv=pd.read_csv(U+'npvi/summaries/note_value_npvi_by_performance.csv'); nv=nv[np.isfinite(nv.nPVI)&(nv.n_pairs>0)].copy()
nv['movement']=nv.movement.map(MV)
med=nv.groupby(['movement','note_value']).n_pairs.median()
cells=sorted([c for c in med.index if med[c]>=12],key=lambda c:(MVS.index(c[0]),c[1]))
assert len(cells)==12
nnp=nv.groupby(['performer','movement','note_value']).nPVI.mean()
# note CV and IOI
nc=pd.read_csv(U+'speech_music/summaries/note_ioi_cv_by_performance.csv')
ncv=nc.groupby(['performer','movement','note_value']).cv_pct.mean()
nioi=nc.groupby(['performer','movement','note_value']).mean_ioi_ms.mean()
# performance movement measures
pm=pd.read_csv(U+'speech_music/summaries/performance_movement_measure_table.csv')
pa=pm.groupby(['performer','movement'])[['mean_tempo','cv_ibi_pct','ibi_nPVI']].mean()
tempo=pa.mean_tempo.unstack()[MVS]; tz=(tempo-tempo.mean())/tempo.std(); tz['all4']=tz[MVS].mean(axis=1,skipna=False)
bcv=pa.cv_ibi_pct.unstack()[MVS]; bcv['all4']=bcv[MVS].mean(axis=1,skipna=False)
bnp=pa.ibi_nPVI.unstack()[MVS]; bnp['all4']=bnp[MVS].mean(axis=1,skipna=False)
def cellser(s,m,v): return s.xs((m,v),level=(1,2))
def composite(s):
    z=pd.concat({f'{m}|{v}':cellser(s,m,v) for m,v in cells},axis=1)
    z=(z-z.mean())/z.std(); return z.mean(axis=1,skipna=False).dropna()
cnp=composite(nnp); ccv=composite(ncv)
def grp_block(prefix,speech,perf):
    d=pd.concat([speech,perf.rename('x'),eng.rename('E')],axis=1,join='inner').dropna(subset=['x'])
    e=d[d.E]; o=d[~d.E]
    put(prefix+'|all|poetry',r(d.Poetry,d.x)); put(prefix+'|all|prose',r(d.Prose,d.x))
    put(prefix+'|eng|poetry',r(e.Poetry,e.x)); put(prefix+'|eng|prose',r(e.Prose,e.x))
    put(prefix+'|oth|poetry',r(o.Poetry,o.x)); put(prefix+'|oth|prose',r(o.Prose,o.x))
    put(prefix+'|oth|native',r(o.L1,o.x))
# Table 3
for m,v in cells:
    put(f'T3|{m}|{v}|median_pairs',med[(m,v)])
    grp_block(f'T3|{m}|{v}',npv,cellser(nnp,m,v))
grp_block('T3|composite',npv,cnp)
# Table 4 (beat nPVI)
for m in MVS+['all4']: grp_block(f'T4|{m}',npv,bnp[m].dropna())
# group medians across the 12 cells (poetry/prose)
for g in ['all','eng','oth']:
    for t in ['poetry','prose']:
        vals=[out[f'T3|{m}|{v}|{g}|{t}'] for m,v in cells]; put(f'T3|median12|{g}|{t}',np.median(vals)); put(f'T3|npos12|{g}|{t}',sum(x>0 for x in vals))
vals=[out[f'T3|{m}|{v}|oth|native'] for m,v in cells]; put('T3|median12|oth|native',np.median(vals)); put('T3|npos12|oth|native',sum(x>0 for x in vals))
# composite details
d=pd.concat([npv.Poetry,cnp.rename('c'),eng.rename('E')],axis=1,join='inner')
put('comp|rho',rho(d.Poetry,d.c)); loo=[r(d.drop(i).Poetry,d.drop(i).c) for i in d.index]; put('comp|loo_min',min(loo)); put('comp|loo_max',max(loo))
put('comp|rho_eng',rho(d.Poetry[d.E],d.c[d.E])); put('comp|rho_oth',rho(d.Poetry[~d.E],d.c[~d.E]))
ap=d.Poetry>d.Poetry.mean(); ac=d.c>d.c.mean()
put('comp|n_above_poetry',ap.sum()); put('comp|n_above_both',(ap&ac).sum()); put('comp|n_below_poetry',(~ap).sum()); put('comp|n_below_both',(~ap&~ac).sum())
sl,ic=np.polyfit(d.Poetry,d.c,1); res=d.c-(sl*d.Poetry+ic)
lang=sp.drop_duplicates('performer').set_index('performer').native_language_group
for L in ['English','French','German']: put(f'comp|mean_resid|{L}',res[lang.loc[res.index]==L].mean())
# Leave-one-out ranges within each language group; other-L1 without 22 (§3.1.3)
for g,sub in [('eng',d[d.E]),('oth',d[~d.E])]:
    lg=[r(sub.drop(i).Poetry,sub.drop(i).c) for i in sub.index]; put(f'comp|loo_min|{g}',min(lg)); put(f'comp|loo_max|{g}',max(lg))
nr=d[~d.E].drop('22'); put('comp|oth|no22',r(nr.Poetry,nr.c))
# Language-centred check (§2.6, §3.1.3)
dl=d.assign(L=lang.loc[d.index])
for key,langs in [('EFG',['English','French','German']),('FG',['French','German'])]:
    s=dl[dl.L.isin(langs)].copy()
    for col in ['Poetry','c']: s[col]=s[col]-s.groupby('L')[col].transform('mean')
    put(f'comp|lang_centred|{key}|r',r(s.Poetry,s.c)); put(f'comp|lang_centred|{key}|rho',rho(s.Poetry,s.c)); put(f'comp|lang_centred|{key}|n',len(s))
    ls=[r(s.drop(i).Poetry,s.drop(i).c) for i in s.index]; put(f'comp|lang_centred|{key}|loo_min',min(ls)); put(f'comp|lang_centred|{key}|loo_max',max(ls))
# Spearman by group for each cell (appendix)
for m,v in cells:
    dd=pd.concat([npv.Poetry,cellser(nnp,m,v).rename('x'),eng.rename('E')],axis=1,join='inner').dropna()
    put(f'rank|{m}|{v}|eng',rho(dd.Poetry[dd.E],dd.x[dd.E])); put(f'rank|{m}|{v}|oth',rho(dd.Poetry[~dd.E],dd.x[~dd.E]))
# group SDs of note and beat nPVI (appendix)
for m,v in cells:
    x=cellser(nnp,m,v); put(f'sd|{m}|{v}|eng',x[eng.loc[x.index]].std()); put(f'sd|{m}|{v}|oth',x[~eng.loc[x.index]].std())
for m in MVS:
    x=bnp[m].dropna(); put(f'sd|{m}|beat|eng',x[eng.loc[x.index]].std()); put(f'sd|{m}|beat|oth',x[~eng.loc[x.index]].std())
# Table 5 (rate x tempo; CV x beat CV; note CV composite)
for m in MVS+['all4']:
    grp_block(f'T5|rate|{m}',rate,tz[m].dropna()); grp_block(f'T5|beatcv|{m}',scv,bcv[m].dropna())
grp_block('T5|notecv|composite',scv,ccv)
for m,v in cells: grp_block(f'notecv|{m}|{v}',scv,cellser(ncv,m,v))
for t in ['poetry','prose']:
    vals=[out[f'notecv|{m}|{v}|all|{t}'] for m,v in cells]; put(f'notecv|median12|{t}',np.median(vals)); put(f'notecv|npos12|{t}',sum(x>0 for x in vals))
# within-domain note CV pairs (same duration, the 12 cells only)
pairs=[]
for v in sorted(set(v for _,v in cells)):
    ms=[m for m,vv in cells if vv==v]
    for a,b in itertools.combinations(ms,2):
        dd=pd.concat([cellser(ncv,a,v),cellser(ncv,b,v)],axis=1,join='inner').dropna(); x=r(dd.iloc[:,0],dd.iloc[:,1]); pairs.append(x); put(f'within_notecv|{v}|{a}-{b}',x)
put('within_notecv|min',min(pairs)); put('within_notecv|max',max(pairs)); put('within_notecv|median',np.median(pairs))
tp=[r(*tempo[[a,b]].dropna().T.values) for a,b in itertools.combinations(MVS,2)]; put('within_tempo|median',np.median(tp))
bp=[r(*bcv[[a,b]].dropna().T.values) for a,b in itertools.combinations(MVS,2)]; put('within_beatcv|median',np.median(bp))
# English-L1 prose rate x tempo by movement range
er=[out[f'T5|rate|{m}|eng|prose'] for m in MVS]; put('rate|eng_prose_min',min(er)); put('rate|eng_prose_max',max(er))
# specificity partials (Table 6)
specs={'raw':[],'ioi':['ioi'],'rate':['r'],'rate_cv':['r','c'],'rate_cv_ioi':['r','c','ioi'],'all':['r','c','ioi','ncv']}
for t,mask in [('poetry',None),('prose',None),('native',~eng)]:
    col={'poetry':'Poetry','prose':'Prose','native':'L1'}[t]
    res_={k:[] for k in specs}
    for m,v in cells:
        s_=npv[col] if mask is None else npv.loc[mask[mask].index,col]
        dd=pd.concat([s_.rename('n'),rate[col].rename('r'),scv[col].rename('c'),cellser(nnp,m,v).rename('y'),cellser(nioi,m,v).rename('ioi'),cellser(ncv,m,v).rename('ncv')],axis=1,join='inner').dropna()
        for k,cs in specs.items():
            val=r(dd.n,dd.y) if not cs else pcor(dd.n.values,dd.y.values,[dd[c].values for c in cs]); res_[k].append(val); put(f'T6|{t}|{m}|{v}|{k}',val)
    for k in specs: put(f'T6|{t}|median|{k}',np.median(res_[k])); put(f'T6|{t}|npos|{k}',sum(x>0 for x in res_[k]))
dd=pd.concat([npv.Poetry.rename('n'),rate.Poetry.rename('r'),scv.Poetry.rename('c'),bnp['all4'].rename('y')],axis=1,join='inner').dropna()
put('T6|beat_all4|poetry|rate_cv',pcor(dd.n.values,dd.y.values,[dd.r.values,dd.c.values]))
dd=pd.concat([npv.loc[eng[~eng].index,'L1'].rename('n'),rate.L1.rename('r'),scv.L1.rename('c'),bnp['all4'].rename('y')],axis=1,join='inner').dropna()
put('T6|beat_all4|native|raw',r(dd.n,dd.y)); put('T6|beat_all4|native|rate_cv',pcor(dd.n.values,dd.y.values,[dd.r.values,dd.c.values]))
dd=pd.concat([scv.Prose.rename('c'),npv.Prose.rename('n'),rate.Prose.rename('r'),bcv['all4'].rename('y'),tz['all4'].rename('t')],axis=1,join='inner').dropna()
put('cv_prose|hold_prose_npvi',pcor(dd.c.values,dd.y.values,[dd.n.values]))
put('cv_prose|hold_rate_tempo',pcor(dd.c.values,dd.y.values,[dd.r.values,dd.t.values]))
# overlap
for t,col in [('poetry','Poetry'),('prose','Prose')]:
    put(f'overlap|syll_npvi_cv|{t}',r(npv[col],scv[col])); put(f'overlap|syll_npvi_rate|{t}',r(npv[col],rate[col]))
o_=[]
for m,v in cells:
    dd=pd.concat([cellser(nnp,m,v).rename('y'),cellser(ncv,m,v).rename('c'),cellser(nioi,m,v).rename('i')],axis=1,join='inner').dropna()
    a=r(dd.y,dd.c); b=r(dd.y,dd.i); o_.append(a); put(f'overlap|note_npvi_cv|{m}|{v}',a); put(f'overlap|note_npvi_ioi|{m}|{v}',b)
put('overlap|note_npvi_cv|min',min(o_)); put('overlap|note_npvi_cv|max',max(o_))
put('overlap|note_npvi_cv|median',np.median(o_))
oth=eng[~eng].index
put('overlap|syll_npvi_cv|native',r(npv.loc[oth,'L1'],scv.loc[oth,'L1'])); put('overlap|syll_npvi_rate|native',r(npv.loc[oth,'L1'],rate.loc[oth,'L1']))
nat=pd.DataFrame({'n':npv.loc[oth,'L1'],'c':scv.loc[oth,'L1'],'r':rate.loc[oth,'L1'],'L':lang.loc[oth]})
nk=nat[~nat.L.isin(['Korean','Mandarin'])]; put('overlap|syll_npvi_cv|native_noKM',r(nk.n,nk.c)); put('overlap|syll_npvi_rate|native_noKM',r(nk.n,nk.r))
fg=nat[nat.L.isin(['French','German'])].copy()
for c_ in ['n','c','r']: fg[c_]=fg[c_]-fg.groupby('L')[c_].transform('mean')
put('overlap|syll_npvi_cv|native_FG_centred',r(fg.n,fg.c)); put('overlap|syll_npvi_rate|native_FG_centred',r(fg.n,fg.r))
# proficiency
pr=pd.read_csv(U+'speech_music/summaries/speech_english_proficiency_rate.csv').set_index('performer')
q=pr.join(npv.add_suffix('_npvi'))
put('prof|npvi|prose',rho(q.english_code,q.Prose_npvi)); put('prof|npvi|poetry',rho(q.english_code,q.Poetry_npvi))
put('prof|rate|prose',rho(pr.english_code,pr.Prose)); put('prof|rate|poetry',rho(pr.english_code,pr.Poetry))
t_=pr.drop('27'); put('prof|rate_no27|prose',rho(t_.english_code,t_.Prose)); put('prof|rate_no27|poetry',rho(t_.english_code,t_.Poetry))
# ---------------------------------------------------------------------------
# Exploratory metre and phrasing measures (Methods 2.6; Results 3.4; Appendix G)
# ---------------------------------------------------------------------------
import os
# Sibling repos, found the same way as in the R pipeline: set SPEECH_ANALYSES_ROOT,
# ORGAN_SCORE_EXPRESSION_ROOT and MIXED_METHODS_ANALYSES_ROOT, or keep the repos next to this one.
def _sibling(env, default):
    root=os.environ.get(env, default)
    if not os.path.exists(root):
        raise FileNotFoundError(f"{root} not found. Set {env} to the folder of that repo.")
    return root
SPEECH_ROOT=_sibling('SPEECH_ANALYSES_ROOT','../speech_analyses')
OSE_ROOT=_sibling('ORGAN_SCORE_EXPRESSION_ROOT','../organ_score_expression')
PA_ROOT=_sibling('MIXED_METHODS_ANALYSES_ROOT','../mixed_methods_analyses')
SPEECH_DIR=os.path.join(SPEECH_ROOT,'input','')
MIN_SEC=0.001
LINE_LENS=[8,6,8,6,8,6,8,6]
SCAN={1:[2,4,6,8],2:[1,4,6],3:[1,4,6,8],4:[2,4,6],5:[2,4,6,8],6:[1,4,6],7:[1,4,6,8],8:[1,4,6]}
SCAN_STRICT={L:list(range(2,LINE_LENS[L-1]+1,2)) for L in range(1,9)}
PROSE_ENDS={10:'comma',25:'sentence',50:'sentence',62:'comma',71:'comma',86:'sentence',89:'comma',96:'comma',109:'sentence',113:'comma',122:'sentence',134:'comma',156:'sentence'}
def read_sheets(fn):
    x=pd.ExcelFile(SPEECH_DIR+fn); out={}
    for sh in x.sheet_names:
        if 'redo' in sh.lower(): continue
        d=x.parse(sh)[['position','syllable','tmin','tmax']].copy()
        d['dur']=d.tmax-d.tmin; d['dash']=d.syllable.astype(str).str.strip()=='-'
        d['real_pause']=d.dash & (d.dur>=MIN_SEC); d['pron']=(~d.dash) & (d.dur>=MIN_SEC)
        d['next_pause']=d.real_pause.shift(-1,fill_value=False)
        out[sh[0].upper()+sh[1:]]=d.reset_index(drop=True)
    return out
def strong_weak(d,scan,drop_inverted_openings=False):
    syl=d[~d.dash].reset_index(drop=True); assert len(syl)==56
    syl['line']=np.repeat(range(1,9),LINE_LENS); syl['pos']=np.concatenate([np.arange(1,n+1) for n in LINE_LENS])
    syl['final']=syl.pos==syl.line.map(dict(zip(range(1,9),LINE_LENS)))
    k=syl[syl.pron & ~syl.final & ~syl.next_pause]
    # Dropping positions 1 and 2 of the inverted lines leaves the two scansions identical.
    if drop_inverted_openings:
        k=k[~(k.line.isin(INVERTED_LINES)&(k.pos<=2))]
    st=k.apply(lambda r: r.pos in scan[r.line],axis=1)
    return np.log(k.dur[st]).mean()-np.log(k.dur[~st]).mean()
# Lines 2, 3, 6, 7 and 8 open on a strong syllable. Position 2 is
# "and", "and", "one", "and", "in".
INVERTED_LINES={2,3,6,7,8}
def inverted_unstressed(d):
    syl=d[~d.dash].reset_index(drop=True); assert len(syl)==56
    syl['line']=np.repeat(range(1,9),LINE_LENS); syl['pos']=np.concatenate([np.arange(1,n+1) for n in LINE_LENS])
    syl['final']=syl.pos==syl.line.map(dict(zip(range(1,9),LINE_LENS)))
    syl['strong']=syl.apply(lambda r: r.pos in SCAN[r.line],axis=1)
    words=syl.loc[syl.line.isin(INVERTED_LINES)&(syl.pos==2),'syllable'].astype(str).str.strip().str.lower().tolist()
    assert words==['and','and','one','and','in'], words
    k=syl[syl.pron & ~syl.final & ~syl.next_pause]
    pos2=k.line.isin(INVERTED_LINES)&(k.pos==2)
    weak_else=(~k.strong)&~(k.line.isin(INVERTED_LINES)&(k.pos<=2))
    return np.log(k.dur[pos2]).mean()-np.log(k.dur[weak_else]).mean()
def phrase_final(d,kind=None,drop_last=False):
    p=d[d.pron]; ends=[q for q,v in PROSE_ENDS.items() if (kind is None or v==kind) and not (drop_last and q==156)]
    return np.log(p.dur[p.position.isin(ends)]).mean()-np.log(p.dur[~p.position.isin(list(PROSE_ENDS))]).mean()
def pre_pause(d):
    p=d[d.pron]; return np.log(p.dur[p.next_pause]).mean()-np.log(p.dur[~p.next_pause]).mean()
def phrase_slope(d):
    p=d[d.pron].copy(); order=sorted(PROSE_ENDS); p['pid']=np.searchsorted(order,p.position.values,side='left')
    xs=[];ys=[]
    for _,g in p.groupby('pid'):
        if len(g)<3: continue
        xs+=list((g.position.rank()-1)/(len(g)-1)); y=np.log(g.dur); ys+=list(y-y.mean())
    return np.polyfit(xs,ys,1)[0]
poem_d=read_sheets('poetry.xlsx'); prose_d=read_sheets('prose.xlsx')
ex=pd.DataFrame({
 'sw':{k:strong_weak(v,SCAN) for k,v in poem_d.items()},
 'sw_strict':{k:strong_weak(v,SCAN_STRICT) for k,v in poem_d.items()},
 'sw_no_inverted':{k:strong_weak(v,SCAN,True) for k,v in poem_d.items()},
 'inv_unstressed':{k:inverted_unstressed(v) for k,v in poem_d.items()}})
ex2=pd.DataFrame({
 'pf':{k:phrase_final(v) for k,v in prose_d.items()},
 'pf_sentence':{k:phrase_final(v,'sentence') for k,v in prose_d.items()},
 'pf_comma':{k:phrase_final(v,'comma') for k,v in prose_d.items()},
 'pf_no_last':{k:phrase_final(v,drop_last=True) for k,v in prose_d.items()},
 'prepause':{k:pre_pause(v) for k,v in prose_d.items()},
 'slope':{k:phrase_slope(v) for k,v in prose_d.items()}})
ex=ex.join(ex2,how='outer')
coef_path=os.path.join(PA_ROOT,'output','performer_ols','models','performer_ols_{}_ioi_coefs.csv')
import os
pcs=[]
for code in ['542a','542b','MI','MIV']:
    fp=coef_path.format(code)
    if not os.path.exists(fp):
        raise FileNotFoundError(f"{fp} not found. Run Rscript analyses/performer_ols.R in mixed_methods_analyses.")
    c=pd.read_csv(fp); c=c[c.piece==code] if 'piece' in c else c
    pcs.append(c[c.term.isin(['is_on_beat','phrase_l1_position_z'])][['performer','piece','term','estimate']])
pc=pd.concat(pcs).drop_duplicates(); pc['movement']=pc.piece.map(MV)
def player_z(term):
    w=-pc[pc.term==term].pivot(index='performer',columns='movement',values='estimate')[MVS]
    z=(w-w.mean())/w.std(); z['all4']=z[MVS].mean(axis=1,skipna=False); return z
onb=player_z('is_on_beat'); phr=player_z('phrase_l1_position_z')
def ex_r(key,a,b):
    d=pd.concat([a.rename('a'),b.rename('b')],axis=1,join='inner').dropna()
    put(f'EX|{key}|r',r(d.a,d.b)); put(f'EX|{key}|rho',rho(d.a,d.b)); put(f'EX|{key}|n',len(d))
for col in ['sw','pf']:
    put(f'EX|desc|{col}|mean',ex[col].mean()); put(f'EX|desc|{col}|n_positive',(ex[col]>0).sum())
ex_r('1a',ex.sw,cnp); ex_r('1b',onb.all4.dropna(),npv.Poetry); ex_r('1c',ex.sw,onb.all4.dropna())
ex_r('1_within_speech',ex.sw,npv.Poetry); ex_r('1_within_perf',onb.all4.dropna(),cnp)
ex_r('1a_strict',ex.sw_strict,cnp); ex_r('1c_strict',ex.sw_strict,onb.all4.dropna()); ex_r('1_within_speech_strict',ex.sw_strict,npv.Poetry)
ex_r('scansion_agreement',ex.sw,ex.sw_strict)
ex_r('1c_no_inverted',ex.sw_no_inverted,onb.all4.dropna())
ex_r('inv_unstressed',ex.inv_unstressed,onb.all4.dropna())
put('EX|desc|inv_unstressed|n_positive',int((ex.inv_unstressed>0).sum()))
put('EX|desc|inv_unstressed|n_readers',int(ex.inv_unstressed.notna().sum()))
for m in MVS: ex_r(f'1b|{m}',onb[m].dropna(),npv.Poetry)
ex_r('2a',ex.pf,scv.Prose); ex_r('2b',phr.all4.dropna(),bcv['all4']); ex_r('2c',ex.pf,phr.all4.dropna()); ex_r('2d',ex.pf,bcv['all4'])
for v in ['pf_sentence','pf_comma','pf_no_last','prepause','slope']:
    ex_r(f'2a|{v}',ex[v],scv.Prose); ex_r(f'2c|{v}',ex[v],phr.all4.dropna()); ex_r(f'2d|{v}',ex[v],bcv['all4'])
for m in MVS: ex_r(f'2b|{m}',phr[m].dropna(),bcv[m].dropna())

# Phrase-end checks (Results 3.4; Appendix G): prose CV without phrase-final
# syllables, and beat CV without the beats at level-1 phrase ends.
def _cv(x): return 100*x.std(ddof=1)/x.mean()
prose_cv_noends=pd.Series({k:_cv(d[d.pron].dur[~d[d.pron].position.isin(list(PROSE_ENDS))]) for k,d in prose_d.items()})
_n=pd.read_csv(os.path.join(OSE_ROOT,'input','notes.csv'),usecols=['onset_beat','onset_sec','performance','performer','organ','piece','take'])
_n=_n[_n.organ.isin(['E','Q'])&(_n['take']=='take1')&_n.piece.isin(['542a','542b','MendelssohnI','MendelssohnIV'])].copy()
_n['movement']=_n.piece.map({'542a':'Fantasia','542b':'Fugue','MendelssohnI':'MI','MendelssohnIV':'MIV'})
_g=_n.groupby(['performance','performer','organ','movement','onset_beat']).onset_sec.mean().reset_index()
_g=_g[np.isfinite(_g.onset_sec)]
_frac=((_g.onset_beat+np.where(_g.movement=='Fugue',1.5,0))%1)
_g=_g[np.isclose(_frac,0,atol=1e-9)|np.isclose(_frac,1,atol=1e-9)].sort_values(['performance','onset_beat'])
_g['dsec']=_g.groupby('performance').onset_sec.shift(-1)-_g.onset_sec
_g['dbeat']=_g.groupby('performance').onset_beat.shift(-1)-_g.onset_beat
_g['bpm']=_g.dbeat/_g.dsec*60
_g=_g[np.isfinite(_g.dsec)&(_g.dsec>0)]
_g=_g[np.isclose(_g.dbeat,1)&(_g.bpm>0)&(_g.bpm<=_g.movement.map({'Fantasia':95,'Fugue':160,'MI':250,'MIV':700}))&(_g.dsec>=0.1)]
def _on(bar,beat,o=0): return (bar-1)*4+(beat-1)-o
PHRASE_ENDS_L1={
 'Fantasia':[_on(9,1.5),_on(13,1.5),_on(15,1.5),_on(20,1.5),_on(24,1.5),_on(25,1.5),_on(31,1.5),_on(35,1),_on(44,1.5),_on(49,1)],
 'Fugue':[_on(b,t,1.5) for b,t in zip([7,10,12,14,17,21,24,27,29,32,37,39,43,46,51,53,57,61,63,66,68,70,72,76,80,82,84,86,89,91,93,96,101,103,106,110,115],[1,1,3,3,3,3,3,3,3,1,1,3,1,3,1,3,3,1,3,1,1,1,3,1,1,3,3,1,3,3,3,3,1,3,1,3,1])],
 'MI':[_on(b,t) for b,t in [(11,1),(40,3),(44,1),(46,2),(50,1),(52,3),(60,1),(77,1),(81,1),(82,1),(86,1),(87,1),(91,1),(107,1),(121,1),(129,1)]],
 'MIV':[_on(b,1) for b in [8,15,23,31,39,55,62,68,76,84,112,116,122,130,144]]}
for k in [1,2,4]:
    _g[f'end{k}']=[any((e-k)<b<=e for e in PHRASE_ENDS_L1[m]) for b,m in zip(_g.onset_beat,_g.movement)]
_res=_g.groupby(['performance','performer','organ','movement']).apply(lambda d: pd.Series({
 'all':_cv(d.dsec),'no1':_cv(d.dsec[~d.end1]),'no2':_cv(d.dsec[~d.end2]),'no4':_cv(d.dsec[~d.end4])})).reset_index()  # include_groups dropped: absent before pandas 2.2
beat_cv_ends={}
for c in ['all','no1','no2','no4']:
    w=_res.groupby(['performer','movement'])[c].mean().unstack()[MVS]; w['all4']=w[MVS].mean(axis=1,skipna=False); beat_cv_ends[c]=w
put('EX|desc|share_ibis_at_phrase_end2',_g.end2.mean())
ex_r('2a|prose_cv_without_ends',ex.pf,prose_cv_noends)
ex_r('cv_link|prose_without_ends_x_beat_all',prose_cv_noends,bcv['all4'])
for c in ['no1','no2','no4']:
    ex_r(f'2b|beat_cv_{c}',phr.all4.dropna(),beat_cv_ends[c]['all4'])
for c in ['no2','no4']:
    ex_r(f'cv_link|prose_all_x_beat_{c}',scv.Prose,beat_cv_ends[c]['all4'])
    ex_r(f'cv_link|prose_without_ends_x_beat_{c}',prose_cv_noends,beat_cv_ends[c]['all4'])
ex_r('beat_cv_all_x_beat_cv_no2',bcv['all4'],beat_cv_ends['no2']['all4'])
for m in MVS: ex_r(f'2b|beat_cv_no2|{m}',phr[m].dropna(),beat_cv_ends['no2'][m].dropna())

pd.Series(out,name='expected').rename_axis('key').reset_index().to_csv('docs/speech_music/checks/results_section3_expected_values.csv',index=False,float_format='%.6f')
print(len(out))
for k in ['T3|composite|all|poetry','comp|loo_min','comp|n_above_both','T6|poetry|median|rate_cv','cv_prose|hold_prose_npvi','prof|rate_no27|prose','T5|notecv|composite|all|prose','within_notecv|min']: print(k,round(out[k],3))
