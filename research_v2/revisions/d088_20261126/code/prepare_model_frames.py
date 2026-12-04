"""Save ready-to-fit model frames for Positron/CV; no regressions."""
import argparse,hashlib,json
from pathlib import Path
import duckdb
p=argparse.ArgumentParser();p.add_argument("version",type=Path);a=p.parse_args()
v=a.version.resolve();out=v/"data/model_frames";out.mkdir(exist_ok=True)
c=duckdb.connect();c.execute("SET threads=2")
def q(p):return "'"+str(p).replace("\\","/").replace("'","''")+"'"
c.execute("CREATE VIEW f AS SELECT * FROM read_parquet("+q(v/"data/annual_common_sample.parquet")+")")
c.execute("CREATE VIEW n AS SELECT * FROM read_parquet("+q(v/"data/rival_counts_unified.parquet")+")")
values=["n_total","n_same","n_other","n_unknown","n_other_supermarket","n_other_non_supermarket","n_unknown_extended",
        "cum_total","cum_same","cum_other","cum_unknown","cum_other_supermarket","cum_other_non_supermarket","cum_unknown_extended"]
columns=",".join(f"max({name}) FILTER(WHERE band={b}) AS {name}_{b}" for name in values for b in range(1,21))
outputs={}
for fuel in ["2101","3201","2105","3400"]:
    for metric in ["euclidean","directed_road","symmetric_road"]:
        query=f"""WITH wide AS(SELECT research_site_id,year,fuel_id,{columns}
        FROM n WHERE fuel_id='{fuel}' AND metric='{metric}' GROUP BY research_site_id,year,fuel_id)
        SELECT f.*,w.* EXCLUDE(research_site_id,year,fuel_id)
        FROM f JOIN wide w USING(research_site_id,year,fuel_id)
        WHERE f.fuel_id='{fuel}' ORDER BY research_site_id,year,fuel_id"""
        file=out/f"{fuel}_{metric}.parquet"
        c.execute(f"COPY ({query}) TO {q(file)} (FORMAT PARQUET,COMPRESSION ZSTD)")
        with file.open("rb") as stream:outputs[file.name]=hashlib.file_digest(stream,"sha256").hexdigest()
        print(file.name,flush=True)
(out/"manifest.json").write_text(json.dumps(outputs,indent=2),encoding="utf8")

