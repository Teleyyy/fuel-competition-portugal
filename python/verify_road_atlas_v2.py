import os,json,hashlib
from pathlib import Path
from qgis.core import *
ROOT=Path(__file__).resolve().parents[1];out=ROOT/'outputs/maps/road_markets_v2'
a=QgsApplication([],False);a.initQgis();p=QgsProject.instance();assert p.read(str(out/'fuel_competition_road_atlas.qgs'))
invalid=[l.name() for l in p.mapLayers().values() if not l.isValid()];maps=[i for layout in p.layoutManager().layouts() for i in layout.items() if isinstance(i,QgsLayoutItemMap)];empty=[m.id() for m in maps if not m.layers()]
manifest=json.loads((out/'qgis_manifest.json').read_text());hashes=all(hashlib.sha256((ROOT/r['pdf']).read_bytes()).hexdigest()==r['sha256'] for r in manifest['layouts'])
result={'layouts':len(p.layoutManager().layouts()),'map_items':len(maps),'invalid_layers':invalid,'empty_maps':empty,'all_crs_3763':all(m.crs().authid()=='EPSG:3763' for m in maps),'export_hashes_match':hashes};(out/'reopen_qa.json').write_text(json.dumps(result,indent=2));print(json.dumps(result),flush=True)
assert len(maps)==9 and not invalid and not empty and hashes
os._exit(0)
