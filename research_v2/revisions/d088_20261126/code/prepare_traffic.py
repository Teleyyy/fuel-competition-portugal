"""Build D-076 traffic maximum/mean on corrected v2 coordinates; no prices read."""
import argparse
import hashlib
import json
from datetime import datetime, timezone
from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd
import shapely

p=argparse.ArgumentParser();p.add_argument("repository",type=Path);p.add_argument("version",type=Path);a=p.parse_args()
out=a.version/"data";out.mkdir(exist_ok=True,parents=True)
source=a.repository/"data/external/traffic_od_20261115/portugal.parquet"
site_path=a.repository/"outputs/labels/site_context_v2/site_context_v2.csv"
sites=pd.read_csv(site_path,usecols=["research_site_id","lat","lon","pttm06_e","pttm06_n"])
assert sites.research_site_id.is_unique
roads=gpd.read_parquet(source,columns=["id","LV_ADT","geometry"])
assert roads.id.is_unique
# GeoParquet without explicit CRS uses OGC:CRS84 by specification.
if roads.crs is None:
    roads=roads.set_crs("OGC:CRS84")
roads=roads.loc[roads.LV_ADT.notna() & roads.LV_ADT.ge(0) & ~roads.geometry.is_empty].to_crs(3763)
tree=shapely.STRtree(roads.geometry.array)
points=shapely.points(sites.pttm06_e.to_numpy(),sites.pttm06_n.to_numpy())
values=roads.LV_ADT.to_numpy()
result=sites[["research_site_id"]].copy()
for radius in [250,2500]:
    pairs=tree.query(points,predicate="dwithin",distance=radius)
    links=pd.DataFrame({"site_index":pairs[0],"road_index":pairs[1]})
    links["lv_adt"]=values[links.road_index]
    agg=links.groupby("site_index").lv_adt.agg(["max","mean","count"])
    result[f"traffic_max_lv_adt_{radius}m"]=agg["max"].reindex(result.index)
    result[f"traffic_mean_lv_adt_{radius}m"]=agg["mean"].reindex(result.index)
    result[f"traffic_links_{radius}m"]=agg["count"].reindex(result.index,fill_value=0)
    print(radius,len(links),int(result[f"traffic_links_{radius}m"].eq(0).sum()),flush=True)
old=pd.read_csv(a.repository/"data/derived/traffic_preflight_141/site_traffic_covariates.csv",
                usecols=["research_site_id","nilu_area_lv_adt_250m"])
result=result.merge(old,on="research_site_id",how="left",validate="one_to_one")
result.to_csv(out/"traffic_station_D076.csv",index=False)
def sha(path):
    with path.open("rb") as f:return hashlib.file_digest(f,"sha256").hexdigest()
manifest={"created_utc":datetime.now(timezone.utc).isoformat(),"specification_sha256":sha(a.version/"specification/design_D076_frozen.json"),
"inputs":{str(source):sha(source),str(site_path):sha(site_path)},
"code_sha256":sha(Path(__file__)),"crs":3763,"light_vehicle_unit":"modelled vehicles per day per road link",
"area_weight":"arithmetic mean over intersecting unique links, not length weighted","reference_year":"unresolved",
"old_250m":"length-weighted LV_ADT from legacy build on earlier coordinates, retained only for R9",
"site_count":len(result),"complete_new_traffic":int(result[["traffic_max_lv_adt_250m","traffic_mean_lv_adt_2500m"]].notna().all(axis=1).sum()),
"output_sha256":sha(out/"traffic_station_D076.csv")}
(a.version/"diagnostics/traffic_manifest.json").write_text(json.dumps(manifest,indent=2),encoding="utf8")

