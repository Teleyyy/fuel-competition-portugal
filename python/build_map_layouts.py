"""Three fixed print layouts sharing the atlas layers; no price/data recomputation."""
import csv,json,hashlib,zipfile,os
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QFont,QFontDatabase,QColor
ROOT=Path(__file__).resolve().parents[1]; OUT=ROOT/'outputs/maps/stations_q2_2026'
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
before=sha(OUT/'stations.gpkg')
app=QgsApplication([],False);app.initQgis()
# Offscreen Qt on this host does not discover system fonts automatically.
font_path=Path(os.environ.get('WINDIR','C:/Windows'))/'Fonts/arial.ttf'
assert QFontDatabase.addApplicationFont(str(font_path)) >= 0
p=QgsProject.instance();assert p.read(str(OUT/'fuel_competition_portugal_atlas.qgs'))
stations=next(x for x in p.mapLayers().values() if 'stations.gpkg' in x.source() and not x.name().startswith('Inset stations'))
stations.setName('Reporting locations — Q2 2026')
country=next(x for x in p.mapLayers().values() if x.name().startswith('Mainland Portugal'))
design=json.loads((ROOT/'analysis/inset_design_v3.json').read_text(encoding='utf-8'))
for old in list(p.mapLayers().values()):
    if old.name() in ('Inset stations v3','Municipal boundaries v3','Place labels v3'): p.removeMapLayer(old.id())
detail=QgsVectorLayer(stations.source(),'Inset stations v3','ogr');detail.setRenderer(stations.renderer().clone())
for i,category in enumerate(detail.renderer().categories()):
    symbol=category.symbol().clone();symbol.setSize(design['symbol_mm']);detail.renderer().updateCategorySymbol(i,symbol)
assert all(abs(c.symbol().size()-design['symbol_mm'])<1e-9 for c in detail.renderer().categories())
municipal=QgsVectorLayer(str(ROOT/'data/external/caop2025/extracted/Continente_CAOP2025.gpkg')+'|layername=cont_municipios','Municipal boundaries v3','ogr')
assert municipal.isValid() and municipal.featureCount()==278
municipal.setLabelsEnabled(False)
municipal.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple({'color':'transparent','outline_color':'#BAC0C5','outline_width':'0.10','outline_style':'dash'})))
place_path=OUT/'place_labels_v3.geojson'
place_path.write_text(json.dumps({'type':'FeatureCollection','features':[{'type':'Feature','geometry':{'type':'Point','coordinates':[x['lon'],x['lat']]},'properties':{'name':x['name'],'source':x['source']}} for x in design['places']]},ensure_ascii=False),encoding='utf-8')
places=QgsVectorLayer(str(place_path),'Place labels v3','ogr');assert places.isValid()
places.setRenderer(QgsSingleSymbolRenderer(QgsMarkerSymbol.createSimple({'name':'diamond','color':'transparent','outline_style':'no','size':'0'})))
pal=QgsPalLayerSettings();pal.fieldName='name';pal.dist=3;pal.priority=10
fmt=QgsTextFormat();font=QFont('Arial',11);font.setItalic(True);fmt.setFont(font);fmt.setSize(11);fmt.setColor(QColor('#59616A'))
buffer=QgsTextBufferSettings();buffer.setEnabled(True);buffer.setSize(0.45);buffer.setColor(QColor('white'));fmt.setBuffer(buffer)
pal.setFormat(fmt);places.setLabeling(QgsVectorLayerSimpleLabeling(pal));places.setLabelsEnabled(True)
for layer in (detail,municipal,places):
    p.addMapLayer(layer);p.layerTreeRoot().findLayer(layer.id()).setItemVisibilityChecked(False)
transform=QgsCoordinateTransform(stations.crs(),p.crs(),p)
points=[transform.transform(f.geometry().asPoint()) for f in stations.getFeatures()]
frames=[]
for f in design['frames']:
    center=transform.transform(QgsPointXY(f['lon'],f['lat']));w=f['width_km']*1000;h=f['height_km']*1000
    rect=QgsRectangle(center.x()-w/2,center.y()-h/2,center.x()+w/2,center.y()+h/2)
    frames.append(dict(f,xmin=rect.xMinimum(),ymin=rect.yMinimum(),xmax=rect.xMaximum(),ymax=rect.yMaximum(),station_count=sum(rect.contains(x) for x in points)))
with (ROOT/'analysis/inset_frames_v3.csv').open('w',encoding='utf-8-sig',newline='') as f:
    writer=csv.DictWriter(f,fieldnames=list(frames[0]));writer.writeheader();writer.writerows(frames)
assert len(frames)==3 and len({r['id'] for r in frames})==3
for b in p.bookmarkManager().bookmarks():
    if b.group()=='Fixed methodological insets v3':
        p.bookmarkManager().removeBookmark(b.id())
checks=[]
for r in frames:
    rect=QgsRectangle(*[float(r[k]) for k in ('xmin','ymin','xmax','ymax')])
    name='V3 Inset '+r['id']+' - '+r['name']
    old=p.layoutManager().layoutByName(name)
    if old: p.layoutManager().removeLayout(old)
    layout=QgsPrintLayout(p);layout.initializeDefaults();layout.setName(name)
    layout.pageCollection().pages()[0].setPageSize('A4',QgsLayoutItemPage.Landscape)
    def label(text,x,y,w,h,size):
        obj=QgsLayoutItemLabel(layout);obj.setText(text);obj.setFont(QFont('Arial',size));layout.addLayoutItem(obj)
        obj.attemptMove(QgsLayoutPoint(x,y));obj.attemptResize(QgsLayoutSize(w,h));return obj
    label(r['id']+' | '+r['name'],10,6,277,10,16)
    label(f"Q2 2026 reporting locations | {r['station_count']} locations | fixed frame {float(r['width_km']):g} x {float(r['height_km']):g} km",10,17,277,7,9)
    m=QgsLayoutItemMap(layout);layout.addLayoutItem(m)
    m.attemptMove(QgsLayoutPoint(10,29));m.attemptResize(QgsLayoutSize(200,160))
    m.setCrs(QgsCoordinateReferenceSystem('EPSG:3763'));m.setLayers([places,detail,municipal,country]);m.setKeepLayerSet(True)
    m.zoomToExtent(rect);m.setFrameEnabled(True);m.setId('fixed_extent_'+r['id'])
    assert abs(m.extent().width()-rect.width())<0.01 and abs(m.extent().height()-rect.height())<0.01
    legend=QgsLayoutItemLegend(layout);legend.setTitle('Station brand');layout.addLayoutItem(legend)
    legend.setAutoUpdateModel(False);legend.model().rootGroup().clear();legend.model().rootGroup().addLayer(detail)
    legend.setLinkedMap(m);legend.setLegendFilterByMapEnabled(False)
    # Remove national category counts from this regional legend, retaining the common palette.
    node=legend.model().rootGroup().findLayer(detail.id())
    cats=detail.renderer().categories()
    for i,cat in enumerate(cats): QgsMapLayerLegendUtils.setLegendNodeUserLabel(node,i,str(cat.value()))
    legend.model().refreshLayerLegend(node)
    legend.attemptMove(QgsLayoutPoint(216,30));legend.attemptResize(QgsLayoutSize(70,100))
    legend.setStyleFont(QgsLegendStyle.Title,QFont('Arial',10))
    legend.setStyleFont(QgsLegendStyle.SymbolLabel,QFont('Arial',9))
    legend.setStyleFont(QgsLegendStyle.Subgroup,QFont('Arial',8))
    # Layer heading is redundant with the title; use a short label for available QGIS versions.
    QgsLegendRenderer.setNodeLegendStyle(node,QgsLegendStyle.Hidden)
    label('North up\nETRS89 / Portugal TM06\n\nDashed: municipality limits\nItalic labels: towns/cities\n\nRoads and river network\nnot yet added.',216,135,70,50,8)
    bar=QgsLayoutItemScaleBar(layout);bar.setStyle('Single Box');bar.setLinkedMap(m)
    bar.setUnits(Qgis.DistanceUnit.Kilometers);bar.setUnitsPerSegment(1 if r['id']!='C' else 2)
    bar.setNumberOfSegments(2);bar.setNumberOfSegmentsLeft(0);bar.setUnitLabel('km');bar.setFont(QFont('Arial',8))
    layout.addLayoutItem(bar);bar.attemptMove(QgsLayoutPoint(14,178))
    label('Sources: DGEG working_v1; DGT CAOP2025. Brands are current register labels, with two web-reviewed cases.\nLocation proxies reporting during the quarter; not a census of continuously operating stations. Frame boundaries do not define markets.',10,193,277,13,8)
    p.layoutManager().addLayout(layout)
    bookmark=QgsBookmark();bookmark.setName(r['id']+' - '+r['name']);bookmark.setGroup('Fixed methodological insets v3')
    bookmark.setExtent(QgsReferencedRectangle(rect,p.crs()));p.bookmarkManager().addBookmark(bookmark)
    settings=QgsLayoutExporter.ImageExportSettings();settings.dpi=150;settings.exportMetadata=False
    path=OUT/('inset_'+r['id']+'_layout_v3.png')
    assert QgsLayoutExporter(layout).exportToImage(str(path),settings)==QgsLayoutExporter.Success
    assert {l.id() for l in m.layers()}=={places.id(),detail.id(),municipal.id(),country.id()}
    checks.append(dict(id=r['id'],extent=[rect.xMinimum(),rect.yMinimum(),rect.xMaximum(),rect.yMaximum()],scale=m.scale(),image_sha256=sha(path)))
assert p.write()
with zipfile.ZipFile(OUT/'fuel_competition_portugal_atlas.qgz','w',zipfile.ZIP_DEFLATED) as z:
    z.write(OUT/'fuel_competition_portugal_atlas.qgs','fuel_competition_portugal_atlas.qgs')
check=QgsProject();assert check.read(str(OUT/'fuel_competition_portugal_atlas.qgs'))
assert all(check.layoutManager().layoutByName('V3 Inset '+r['id']+' - '+r['name']) for r in frames)
assert sha(OUT/'stations.gpkg')==before
(OUT/'layout_manifest_v3.json').write_text(json.dumps(dict(design_sha256=sha(ROOT/'analysis/inset_design_v3.json'),frames=frames,frames_sha256=sha(ROOT/'analysis/inset_frames_v3.csv'),code_sha256=sha(Path(__file__)),stations_sha256=before,checks=checks),indent=2),encoding='utf-8')
print(json.dumps(checks),flush=True);os._exit(0)
