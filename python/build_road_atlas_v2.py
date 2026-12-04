"""Build a separate QGIS road-distance atlas from corrected v2 illustration layers."""
import os,json,hashlib,sys
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QColor,QFont,QFontDatabase
ROOT=Path(__file__).resolve().parents[1]; OUT=ROOT/'outputs/maps/road_markets_v2';FIG=ROOT/'outputs/figures/maps/road_v2';FIG.mkdir(parents=True,exist_ok=True)
app=QgsApplication([],False);app.initQgis();QFontDatabase.addApplicationFont('C:/Windows/Fonts/arial.ttf');p=QgsProject.instance();assert p.read(str(ROOT/'outputs/maps/stations_q2_2026/fuel_competition_portugal_circles_final.qgs'))
crs=QgsCoordinateReferenceSystem('EPSG:3763');base_layers=list(p.mapLayers().values());relief=[l for l in base_layers if l.name()=='Circle relief C']
for l in list(p.layoutManager().layouts()):p.layoutManager().removeLayout(l)
# The separate atlas does not alter the existing circle project.
gpkg=ROOT/'data/external/osm_20261028/portugal.gpkg'
def load(path,name):
 l=QgsVectorLayer(str(path),name,'ogr');assert l.isValid(),name;p.addMapLayer(l);return l
roads=load(str(gpkg)+'|layername=gis_osm_roads_free','Base roads');roads.setSubsetString("fclass IN ('motorway','trunk','primary','secondary','tertiary')");roads.renderer().setSymbol(QgsLineSymbol.createSimple({'line_color':'#a8afb4','line_width':'0.15'}))
water=load(str(gpkg)+'|layername=gis_osm_water_a_free','Water');water.renderer().setSymbol(QgsFillSymbol.createSimple({'color':'#dfedf0','outline_style':'no'}))
rivers=load(str(gpkg)+'|layername=gis_osm_waterways_free','Waterways');rivers.setSubsetString("fclass IN ('river','canal')");rivers.renderer().setSymbol(QgsLineSymbol.createSimple({'line_color':'#9fc3ce','line_width':'0.3'}))
land=next(l for l in base_layers if l.name().startswith('Mainland Portugal')).clone();land.setName('Mainland backdrop');land.renderer().setSymbol(QgsFillSymbol.createSimple({'color':'#f5f3ef','outline_style':'no'}));p.addMapLayer(land)
coast=[l for l in base_layers if l.name()=='Circle context B coastal_water']
records=[]
def label(layout,text,x,y,w,h,size=9):
 a=QgsLayoutItemLabel(layout);a.setText(text);a.setFont(QFont('Arial',size));layout.addLayoutItem(a);a.attemptMove(QgsLayoutPoint(x,y));a.attemptResize(QgsLayoutSize(w,h));return a
for sc,title in [('A','Porto'),('B','Lisbon–Almada'),('C','Douro: Régua–Lamego')]:
 for radius in [5,10,20]:
  net=load(OUT/f'scenario_{sc}_network.geojson',f'{sc} reachable roads {radius} km');net.setSubsetString(f'band_km <= {radius}');net.renderer().setSymbol(QgsLineSymbol.createSimple({'line_color':'#8b4056','line_width':'0.32'}))
  points=load(OUT/f'scenario_{sc}_stations.geojson',f'{sc} locations {radius} km');points.setSubsetString(f'euclid_m <= {radius*1000} OR road_m <= {radius*1000}')
  rr=QgsRuleBasedRenderer(QgsMarkerSymbol());rt=rr.rootRule();rt.removeChildAt(0)
  for expression,col,size,shape in [('focal = 1','#111111','3.5','star'),(f'focal = 0 AND road_m <= {radius*1000}','#176783','1.8','circle'),(f'focal = 0 AND (road_m IS NULL OR road_m > {radius*1000})','#92999e','1.5','circle')]:
   sym=QgsMarkerSymbol.createSimple({'name':shape,'color':col,'outline_color':'white','outline_width':'0.15','size':size});rule=QgsRuleBasedRenderer.Rule(sym);rule.setFilterExpression(expression);rt.appendChild(rule)
  points.setRenderer(rr)
  circles=load(OUT/f'scenario_{sc}_euclid_circles.geojson',f'{sc} circle {radius} km');circles.setSubsetString(f'radius_km = {radius}');circles.renderer().setSymbol(QgsFillSymbol.createSimple({'style':'no','outline_color':'#5b4f65','outline_width':'0.35','outline_style':'dash'}))
  focal=next(f for f in points.getFeatures() if f['focal']);center=QgsCoordinateTransform(points.crs(),crs,p).transform(focal.geometry().asPoint());extent=QgsRectangle(center.x()-radius*1080,center.y()-radius*1080,center.x()+radius*1080,center.y()+radius*1080)
  layout=QgsPrintLayout(p);layout.initializeDefaults();layout.setName(f'Road {sc} {radius}km');layout.pageCollection().pages()[0].setPageSize(QgsLayoutSize(180,205));p.layoutManager().addLayout(layout)
  label(layout,f'{title} | {radius} km',8,4,165,10,12)
  m=QgsLayoutItemMap(layout);layout.addLayoutItem(m);m.attemptMove(QgsLayoutPoint(8,18));m.attemptResize(QgsLayoutSize(164,164));m.setCrs(crs);m.zoomToExtent(extent);m.setLayers([points,circles,net,roads,rivers,water]+(relief if sc=='C' else coast+[land]));m.setKeepLayerSet(True);m.setBackgroundEnabled(True);m.setBackgroundColor(QColor('#f5f3ef' if sc=='C' else '#dfedf0'));m.setFrameEnabled(True)
  b=QgsLayoutItemScaleBar(layout);b.setStyle('Single Box');b.setLinkedMap(m);b.setUnits(Qgis.DistanceUnit.Kilometers);b.setUnitsPerSegment(max(1,radius/5));b.setNumberOfSegments(2);b.setNumberOfSegmentsLeft(0);b.setUnitLabel('km');tf=QgsTextFormat();tf.setFont(QFont('Arial',8));tf.setSize(8);b.setTextFormat(tf);layout.addLayoutItem(b);b.attemptMove(QgsLayoutPoint(12,172))
  label(layout,'Blue: road-reachable   Grey: circle only   Star: focal location',8,184,170,6,8)
  label(layout,'Dashed: Euclidean circle. Lines: directed road-distance reach. OSM 2026-10-28.',8,190,170,6,7)
  label(layout,'Registry locations, not an operating census. Simplified routes; display only.',8,196,170,6,7)
  pdf=FIG/f'road_{sc}_{radius}km.pdf';opts=QgsLayoutExporter.PdfExportSettings();opts.dpi=180;opts.rasterizeWholeImage=True;
  if "--project-only" not in sys.argv: assert QgsLayoutExporter(layout).exportToPdf(str(pdf),opts)==QgsLayoutExporter.Success
  img=QgsLayoutExporter.ImageExportSettings();img.dpi=140;
  if "--project-only" not in sys.argv: assert QgsLayoutExporter(layout).exportToImage(str(pdf.with_suffix('.png')),img)==QgsLayoutExporter.Success
  records.append({'scenario':sc,'radius_km':radius,'pdf':str(pdf.relative_to(ROOT)),'sha256':hashlib.sha256(pdf.read_bytes()).hexdigest()});print(f'Exported {sc} {radius}',flush=True)
used={layer.id() for layout in p.layoutManager().layouts() for item in layout.items() if isinstance(item,QgsLayoutItemMap) for layer in item.layers()}
for lid in list(p.mapLayers()):
 if lid not in used: p.removeMapLayer(lid)
p.setFileName(str(OUT/'fuel_competition_road_atlas.qgs'));assert p.write(),p.error()
(OUT/'qgis_manifest.json').write_text(json.dumps({'status':'display only','script_sha256':hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),'layouts':records,'relief':'Douro only; existing raster footprint','limitations':['no turn/access/toll restrictions','current graph historically','not dated active competitor population']},indent=2))
os._exit(0)
