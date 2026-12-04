"""Export owner-selected map panels, preserving original final project."""
import os,json
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QFontDatabase
ROOT=Path(__file__).resolve().parents[1];OUT=ROOT/'outputs/maps/stations_q2_2026';FIG=ROOT/'outputs/figures/maps'
app=QgsApplication([],False);app.initQgis();QFontDatabase.addApplicationFont('C:/Windows/Fonts/arial.ttf');p=QgsProject.instance()
assert p.read(str(OUT/'fuel_competition_portugal_circles_final.qgs'))
clips={}
for fid in 'ABC':
 l=next(l for l in p.layoutManager().layouts() if l.name().startswith('Circles '+fid))
 m=l.itemById('fixed_extent_A' if fid=='A' else 'full_circle_'+fid)
 if fid!='A':m.setLayers([v for v in m.layers() if not v.name().startswith('Detailed frame')])
 o=m.positionWithUnits();s=m.sizeWithUnits();clips[fid]=[o.x(),o.y(),o.x()+s.width(),o.y()+s.height()]
 sett=QgsLayoutExporter.PdfExportSettings();sett.dpi=300
 assert QgsLayoutExporter(l).exportToPdf(str(FIG/('circles_'+fid+'_selected_source.pdf')),sett)==QgsLayoutExporter.Success
 print('Exported '+fid,flush=True)
(OUT/'selected_panel_rectangles_mm.json').write_text(json.dumps(clips,indent=2))
os._exit(0)
