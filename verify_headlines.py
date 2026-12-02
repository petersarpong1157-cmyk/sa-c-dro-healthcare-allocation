from pathlib import Path
import csv, math
ROOT = Path(__file__).resolve().parent

def rows(pattern):
    paths = sorted(ROOT.glob(pattern))
    assert len(paths) == 1, (pattern, paths)
    with paths[0].open(encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))
def get(data, **kwargs):
    matches = [r for r in data if all(r[k] == str(v) for k,v in kwargs.items())]
    assert len(matches) == 1, (kwargs, matches)
    return matches[0]
def val(r,k): return float(r[k])
def reduction(a,b): return 100*(1-a/b)
checks=[]
def check(name,actual,expected,digits):
    passed=abs(actual-expected)<=0.5*10**(-digits)+1e-9
    checks.append((name,actual,expected,digits,"PASS" if passed else "FAIL"))
t=rows('tables/T01_*'); p=get(t,model='QRF_ENDPOINT',method='POPULATION_CQR',nominal_level='0.9'); r=get(t,model='RF_LOG',method='SUPPRESSION_AWARE_MAX_ENDPOINT',nominal_level='0.9')
check('Population CQR containment (%)',100*val(p,'coverage'),90.66,2)
check('Interval score reduction vs RF (%)',reduction(val(p,'score'),val(r,'score')),32.64,2)
check('Principal test cohort',val(p,'n'),4366,0)
t=rows('tables/T07_*')
for policy,expected in [('DET_07',76.72),('DRO_01_R050',86.79),('EQ_01_F08',86.79)]:
    vals=[val(r,'quota_recomputed') for r in t if r['policy']==policy];assert len(vals)==7
    check(policy+' worst quota (%)',100*min(vals),expected,2)
t=rows('tables/T02_*');a=get(t,policy='EQ_01_F08');b=get(t,policy='EQ_01_F00')
check('Equity disparity reduction (%)',reduction(val(a,'gap'),val(b,'gap')),55.60,2)
t=rows('evidence/source_registers/GADCO_Policy_Register.csv');a=get(t,policy='EQ_01_F08');b=get(t,policy='EQ_01_F00')
check('Equity objective cost (%)',reduction(val(a,'objective'),val(b,'objective')),0.0493,4)
t=rows('tables/T04_*');a=get(t,policy='EQ_01_F08',reference='DET_07')
check('Equity vs deterministic gain lower',val(a,'gain_lower'),3037,0);check('Equity vs deterministic gain upper',val(a,'gain_upper'),4428,0)
t=rows('tables/T11_*');a=get(t,nominal_level='0.9',method='HISTORICAL_INTERVAL_CALIBRATED');b=get(t,nominal_level='0.9',method='CQR_SUPPRESSION_AWARE')
check('Historical matched test cohort',val(a,'n'),4273,0);check('Historical score reduction (%)',reduction(val(a,'mean_worst_score'),val(b,'mean_worst_score')),73.46,2)
t=rows('tables/T14_*');a=get(t,policy='HIST_EQ_DRO',reference='AI_EQ_DRO')
check('Historical equity gain lower',val(a,'gain_lower'),15101,0);check('Historical equity gain upper',val(a,'gain_upper'),17732,0)
t=rows('tables/T13_*');a=get(t,policy='HIST_EQ_DRO');b=get(t,policy='AI_EQ_DRO')
check('Unused capacity upper bound reduction (%)',reduction(val(a,'unused_upper'),val(b,'unused_upper')),97.64,2)
check('Historical equity mean distance (km)',val(a,'mean_distance_km'),9.527,3);check('AI equity mean distance (km)',val(b,'mean_distance_km'),2.563,3)
t=rows('evidence/source_registers/Final_Spatial_Partition_Summary.csv');assert len(t)==1
check('National populated ZCTAs',val(t[0],'national_zctas'),33043,0)
for x in checks: print(*x,sep=' | ')
with (ROOT/'verification_results.csv').open('w',newline='',encoding='utf-8') as f:
    w=csv.writer(f,lineterminator='\n');w.writerow(['metric','calculated','reported','decimal_places','status']);w.writerows(checks)
assert all(x[-1]=='PASS' for x in checks)
