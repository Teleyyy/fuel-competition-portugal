"""D-086: parse INE TIPAU 2025 category export (UTF-16, hierarchical) to dicofre -> category; and export km-graph
edge midpoints (for counting edges inside FUA polygons). Run from repo root with the codex runtime Python (numpy)."""
import csv, hashlib, json
from pathlib import Path
import numpy as np
T = Path("research_v2/results/travel_time_v1")
src = Path("research_v2/data/external/tipau/Exportacao_de_categorias_TIPAU2025.csv")
rows = list(csv.reader(open(src, encoding="utf-16")))
cat = None; out = []
for r in rows:
    if len(r) >= 3 and r[0] == "1": cat = r[1]
    if len(r) >= 3 and r[0] == "3": out.append((r[1], cat, r[2]))
assert len(out) == 3092 and len({o[0] for o in out}) == 3092
with open(T / "tipau2025_freguesias.csv", "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f); w.writerow(["dicofre", "category", "name"]); w.writerows(out)
rv = np.load("outputs/road_network_v1/_work/raw_vertices.npz"); x, y = rv["x"], rv["y"]
ed = np.load("outputs/road_network_v1/_work/edges.npz"); va, vb, efc = ed["va"], ed["vb"], ed["efc"]
mid = (va + vb) // 2
np.savetxt(T / "graph_edge_midpoints.csv", np.column_stack([x[mid], y[mid], efc]), delimiter=",", header="lon,lat,fclass_code", comments="", fmt=["%.7f", "%.7f", "%d"])
json.dump({"tipau_source_sha256": hashlib.sha256(src.read_bytes()).hexdigest(), "rows": len(out),
           "header": [r for r in rows[:7]], "edges": int(len(mid))}, open(T / "tipau_parse_manifest.json", "w", encoding="utf-8"), indent=2, ensure_ascii=False)
print(len(out), len(mid))
