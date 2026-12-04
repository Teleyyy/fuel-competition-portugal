"""Export existing map compositions to PDF; crop furniture for LaTeX captions."""
import os,json,hashlib
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QFontDatabase
ROOT=Path(__file__).resolve().parents[1];MAP=ROOT/'outputs/maps/stations_q2_2026';OUT=ROOT/'outputs/figures/maps';OUT.mkdir(parents=True,exist_ok=True)
app=QgsApplication([],False);app.initQgis();QFontDatabase.addApplicationFont('C:/Windows/Fonts/arial.ttf')
p=QgsProject.instance();assert p.read(str(MAP/'fuel_competition_portugal_logos.qgs'))
rows=[]
for key,prefix in [('national','Logos National'),('porto','Logos Symbols A'),('lisbon','Logos Symbols B'),('douro','Logos Symbols C')]:
    layout=next(l for l in p.layoutManager().layouts() if l.name().startswith(prefix))
    # Export composition without changing its stored QGIS project.
    settings=QgsLayoutExporter.PdfExportSettings();settings.dpi=300;settings.exportMetadata=False
    path=OUT/(key+'_q2_2026.pdf')
    assert QgsLayoutExporter(layout).exportToPdf(str(path),settings)==QgsLayoutExporter.Success
    rows.append(dict(file=path.name,layout=layout.name(),crop_mm=[10,29,295 if key=='national' else 210,189]))
(OUT/'export_plan.json').write_text(json.dumps(rows,indent=2),encoding='utf-8')
print(json.dumps(rows),flush=True);os._exit(0)
