"""Read-only persisted QGIS/geometry and shared-panel checks."""
import os,json,math,sys
from pathlib import Path
from qgis.core import *
sys.stdout.reconfigure(encoding='utf-8')
ROOT=Path(__file__).resolve().parents[1];OUT=ROOT/'outputs/maps/stations_q2_2026'
app=QgsApplication([],False);app.initQgis();p=QgsProject.instance()
assert p.read(str(OUT/'fuel_competition_portugal_circles_final.qgs')),p.error()
assert all(l.isValid() for l in p.mapLayers().values())
assert len(p.layoutManager().layouts())==4
layout=p.layoutManager().layoutByName('Methods - Real stations - 2.5 versus 5 km')
maps=[layout.itemById('real_panel_'+str(k)) for k in range(3)]
assert all(m.extent()==maps[0].extent() for m in maps)
for name,diameter in [('real_focal_2500',5000),('real_other_2500',5000),('real_threshold_5000',10000)]:
 l=next(l for l in p.mapLayers().values() if l.name()==name);fs=list(l.getFeatures());assert len(fs)==1
 g=fs[0].geometry();assert g.isGeosValid();b=g.boundingBox();assert abs(b.width()-diameter)<.01 and abs(b.height()-diameter)<.01
manifest=json.loads((OUT/'circles_final_manifest.json').read_text(encoding='utf-8'));e=manifest['real_example'];assert 2500<e['distance_m']<5000 and e['intersection_area_m2']>0
for k in 'ABC':assert len(manifest['circles_logo_placements'][k])==dict(A=20,B=25,C=30)[k]
# Independent ellipsoidal comparison; projected-distance status remains explicit.
points=next(l for l in p.mapLayers().values() if l.name()=='real_focus_points');coords=[f.geometry().asPoint() for f in points.getFeatures()]
measure=QgsDistanceArea();measure.setSourceCrs(points.crs(),p.transformContext());measure.setEllipsoid('GRS80')
ellipsoid=measure.measureLine(coords[0],coords[1]);err=e['distance_m']-ellipsoid
result={'persisted_layers_valid':True,'four_layouts':True,'identical_panel_extents':True,'exact_circle_diameters_m':[5000,5000,10000],'within_circle_logos':[20,25,30],'projected_pair_distance_m':e['distance_m'],'ellipsoidal_pair_distance_m':ellipsoid,'difference_m':err,'same_presence_overlap_classification':2500<ellipsoid<5000}
assert result['same_presence_overlap_classification']
(OUT/'circles_final_qa.json').write_text(json.dumps(result,indent=2),encoding='utf-8');print(json.dumps(result),flush=True);os._exit(0)
