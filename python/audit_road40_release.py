"""Post-run independent release checks (no prices read)."""
from pathlib import Path
import json,hashlib,sys
import pandas as pd,numpy as np
R=Path(sys.argv[1]);O=R/'outputs/road_distance_40km_v1'
def sha(p):return hashlib.file_digest(p.open('rb'),'sha256').hexdigest()
for fn in ['manifest.json','band_manifest.json']:
 m=json.loads((O/fn).read_text())
 for name,h in m['outputs'].items():assert sha(O/name)==h,name
b=pd.read_parquet(O/'annual_road_band_counts.parquet');e=pd.read_parquet(R/'outputs/distance_profile_preflight_v2/annual_fine_band_counts.parquet');keys=['research_site_id','fuel_id','year','threshold_name']
assert b[keys].equals(e[keys]);assert not b.duplicated(keys).any()
cols=[c for c in b if c.startswith('n_road_band_')];assert len(cols)==33;assert (b[cols]>=0).all().all();assert (b[cols].sum(axis=1)==b.n_road_cumulative_40000m).all()
caps=[500,1000,2000,2500,3000,5000,10000,20000,25000,30000,40000];assert (b[[f'n_road_cumulative_{v}m' for v in caps]].diff(axis=1).iloc[:,1:]>=0).all().all()
p=pd.read_parquet(O/'routed_pairs.parquet');assert not p.duplicated(['origin','destination']).any();assert (p.origin!=p.destination).all();rev=p[['origin','destination','distance_meters']].rename(columns={'origin':'destination','destination':'origin','distance_meters':'reverse_m'});q=p.merge(rev,on=['origin','destination'],how='left',validate='one_to_one')
report={'status':'PASS','annual_rows':len(b),'bands':33,'same_focal_keys_as_euclidean':True,'directed_pairs':len(p),'reverse_not_within_cap':int(q.reverse_m.isna().sum()),'bidirectional_distance_difference_over_1m':int((abs(q.distance_meters-q.reverse_m)>1).sum()),'output_hashes_verified':True}
(O/'release_audit.json').write_text(json.dumps(report,indent=2));print(json.dumps(report,indent=2))
