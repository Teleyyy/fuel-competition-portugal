"""Reproducible final display-only maps; no prices."""
import os,sys,json,math,hashlib,sqlite3,zipfile
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QFont,QColor,QFontDatabase,QImage
sys.stdout.reconfigure(encoding='utf-8')
ROOT=Path(__file__).resolve().parents[1];OUT=ROOT/'outputs/maps/stations_q2_2026';FIG=ROOT/'outputs/figures/maps'
def sha(f):return hashlib.sha256(f.read_bytes()).hexdigest()
def logical(f):
 with sqlite3.connect(f.as_uri()+'?mode=ro',uri=True) as db:return hashlib.sha256('\n'.join(db.iterdump()).encode()).hexdigest()
protected=OUT/'fuel_competition_portugal_circles_v2.qgz';before=sha(protected);data_before=logical(OUT/'stations.gpkg')
app=QgsApplication([],False);app.initQgis();QFontDatabase.addApplicationFont('C:/Windows/Fonts/arial.ttf')
p=QgsProject.instance()
with zipfile.ZipFile(protected) as z:xml=z.read(protected.stem+'.qgs')
base=OUT/'circles_final_source.qgs';base.write_bytes(xml);assert p.read(str(base)),p.error()
s=next(l for l in p.mapLayers().values() if l.name()=='Inset stations v3')
crs=QgsCoordinateReferenceSystem('EPSG:3763');tr=QgsCoordinateTransform(s.crs(),crs,p)
pts=[(f,tr.transform(f.geometry().asPoint())) for f in s.getFeatures()];brandfield=s.renderer().classAttribute()
if '--inspect' in sys.argv:
 target=tr.transform(QgsPointXY(-7.81,41.10083));fi,ci=min(pts,key=lambda v:v[1].distance(target))
 for f,q in sorted(pts,key=lambda v:v[1].distance(ci))[:20]:print(str(f['research_site_id']),str(f['name']),round(q.distance(ci)),round(q.x()-ci.x()),round(q.y()-ci.y()),flush=True)
 os._exit(0)
assetmeta=json.loads((OUT/'logo_atlas_manifest.json').read_text(encoding='utf-8'));logos={k:ROOT/v['path'] for k,v in assetmeta['logo_assets'].items()}
design=json.loads((ROOT/'analysis/inset_design_v4.json').read_text(encoding='utf-8'))
def text(l,txt,x,y,w,h,size=10):
 o=QgsLayoutItemLabel(l);o.setText(txt);o.setFont(QFont('Arial',size));o.setFontColor(QColor('#263746'));l.addLayoutItem(o);o.attemptMove(QgsLayoutPoint(x,y));o.attemptResize(QgsLayoutSize(w,h));o.setZValue(1000);return o
def xy(m,q):
 e=m.extent();o=m.positionWithUnits();z=m.sizeWithUnits()
 return o.x()+(q.x()-e.xMinimum())/e.width()*z.width(),o.y()+(e.yMaximum()-q.y())/e.height()*z.height()
def overlap(a,b,gap=.7):return a[0]<b[2]+gap and a[2]+gap>b[0] and a[1]<b[3]+gap and a[3]+gap>b[1]
def pictures(l,m,selected,width=8,limit=None,focus_labels=()):
 e=m.extent();o=m.positionWithUnits();z=m.sizeWithUnits();bounds=(o.x()+1,o.y()+1,o.x()+z.width()-1,o.y()+z.height()-1);used=[];rows=[];reserved=[]
 for place in design['places']:
  q=tr.transform(QgsPointXY(place['lon'],place['lat']))
  if not e.contains(q):continue
  x,y=xy(m,q);w=max(20,len(place['name'])*2);h=6
  x=min(max(x-w/2,bounds[0]+2),bounds[2]-w);y=min(max(y-10,bounds[1]+2),bounds[3]-h)
  town=text(l,place['name'],x,y,w,h,9);font=town.font();font.setItalic(True);town.setFont(font);reserved.append((x,y,x+w,y+h))
 reserved.append((bounds[0],bounds[3]-12,bounds[0]+40,bounds[3]))
 for name,q in focus_labels:
  x,y=xy(m,q);text(l,name,x+1,y-6,7,6,12);reserved.append((x-1,y-6,x+8,y+1))
 for f,q in sorted(selected,key=lambda v:str(v[0]['research_site_id'])):
  brand=str(f[brandfield]);path=logos[brand];im=QImage(str(path));w=width*(1.2 if brand=='INTERMARCHÉ' else 1);h=w*(48/180 if path.suffix=='.svg' else im.height()/im.width());x,y=xy(m,q)
  candidates=[(x,y)]
  for r in range(1,26):candidates.extend((x+r*math.cos(a*math.pi/12),y+r*math.sin(a*math.pi/12)) for a in range(24))
  chosen=None
  for cx,cy in candidates:
   box=(cx-w/2,cy-h/2,cx+w/2,cy+h/2)
   if box[0]<bounds[0] or box[1]<bounds[1] or box[2]>bounds[2] or box[3]>bounds[3]:continue
   if any(overlap(box,b) for b in used+reserved):continue
   if limit:
    cc,rr=limit;px,py=xy(m,cc);rm=rr/e.width()*z.width()
    if any(math.hypot(bx-px,by-py)>rm for bx,by in [(box[0],box[1]),(box[0],box[3]),(box[2],box[1]),(box[2],box[3])]):continue
   chosen=(cx,cy,box);break
  assert chosen is not None,('No space',str(f['research_site_id']))
  cx,cy,box=chosen;used.append(box);pic=QgsLayoutItemPicture(l);l.addLayoutItem(pic);pic.setPicturePath(str(path));pic.attemptMove(QgsLayoutPoint(box[0],box[1]));pic.attemptResize(QgsLayoutSize(w,h));pic.setZValue(m.zValue()+100)
  rows.append({'site_id':str(f['research_site_id']),'brand':brand,'anchor_mm':[x,y],'box_mm':box,'offset_mm':[cx-x,cy-y]})
 assert all(not overlap(a,b) for i,a in enumerate(used) for b in used[i+1:])
 return rows
gpkg=OUT/'circles_final_geometry.gpkg'
def layer(name,geometries,color,outline,dash=False,kind='Polygon'):
 mem=QgsVectorLayer(kind+'?crs=EPSG:3763',name,'memory')
 for g in geometries:
  f=QgsFeature();f.setGeometry(g);mem.dataProvider().addFeatures([f])
 mem.updateExtents();op=QgsVectorFileWriter.SaveVectorOptions();op.driverName='GPKG';op.layerName=name
 if gpkg.exists():op.actionOnExistingFile=QgsVectorFileWriter.CreateOrOverwriteLayer
 assert QgsVectorFileWriter.writeAsVectorFormatV3(mem,str(gpkg),p.transformContext(),op)[0]==0
 v=QgsVectorLayer(str(gpkg)+'|layername='+name,name,'ogr');assert v.isValid()
 if kind=='Polygon':sym=QgsFillSymbol.createSimple({'color':color,'outline_color':outline,'outline_width':'.55','outline_style':'dash' if dash else 'solid'})
 else:sym=QgsMarkerSymbol.createSimple({'name':'circle','size':'1.2','color':outline,'outline_color':'white','outline_width':'.15'})
 v.setRenderer(QgsSingleSymbolRenderer(sym));p.addMapLayer(v);return v
def export(l,stem):
 a=QgsLayoutExporter.ImageExportSettings();a.dpi=150;a.exportMetadata=False
 assert QgsLayoutExporter(l).exportToImage(str(OUT/(stem+'.png')),a)==QgsLayoutExporter.Success
 b=QgsLayoutExporter.PdfExportSettings();b.dpi=300
 assert QgsLayoutExporter(l).exportToPdf(str(FIG/(stem+'.pdf')),b)==QgsLayoutExporter.Success
def bar(l,m,x,y):
 b=QgsLayoutItemScaleBar(l);b.setStyle('Single Box');b.setLinkedMap(m);b.setUnits(Qgis.DistanceUnit.Kilometers);b.setUnitsPerSegment(1);b.setNumberOfSegments(2);b.setNumberOfSegmentsLeft(0);b.setUnitLabel('km');l.addLayoutItem(b);b.attemptMove(QgsLayoutPoint(x,y));b.setZValue(1001)
checks={}
for l in list(p.layoutManager().layouts()):
 if not l.name().startswith('Circles '):p.layoutManager().removeLayout(l)
scenarios=json.loads((OUT/'circular_benchmarks_v2_manifest.json').read_text(encoding='utf-8'))['scenarios']
for row in scenarios:
 fid=row['id'];l=p.layoutManager().layoutByName(row['layout']);m=l.itemById('full_circle_'+fid);m.setLayers([x for x in m.layers() if not x.name().startswith('Place labels')]);c=QgsPointXY(*row['center']);r=row['radius_m'];selected=[(f,q) for f,q in pts if q.distance(c)<=r];checks[fid]=pictures(l,m,selected,8,limit=(c,r));assert len(selected)==row['locations_within_circle']
 for item in l.items():
  if isinstance(item,QgsLayoutItemLabel):
   if item.text().startswith('Cross: exact'):item.setText('Logos: locations inside circle; small dots: exact coordinates.\nDashed rectangle: detail at left. Logos shifted for legibility.')
   elif item.text().startswith('Euclidean benchmark'):item.setText('Euclidean benchmark inspired by EC M.10652, paras. 32–34; the decision uses DRIVING distances.\n2.5 / 5 / 20 km are illustrative scenarios, not validated Portuguese market boundaries.\nMembership uses original coordinates; logos may be shifted. Q2 2026 reporting; current register brands.')
 if '--methods-only' not in sys.argv:export(l,'circles_'+fid+'_final')
 print('Prepared circle '+fid,flush=True)
target=tr.transform(QgsPointXY(-7.81,41.10083));fi,ci=min(pts,key=lambda v:(v[1].distance(target),str(v[0]['research_site_id'])));r=2500.
extent=QgsRectangle(ci.x()-7400,ci.y()-7400,ci.x()+7400,ci.y()+7400)
pool=[(f,q) for f,q in pts if 3000<q.distance(ci)<4500 and extent.contains(QgsRectangle(q.x()-r,q.y()-r,q.x()+r,q.y()+r))]
assert pool,'No eligible real pair'
fj,cj=min(pool,key=lambda v:(abs(v[1].distance(ci)-3500),str(v[0]['research_site_id'])));d=ci.distance(cj);assert 2500<d<5000
allpoints=[(f,q) for f,q in pts if extent.contains(q)]
context=[next(l for l in p.mapLayers().values() if l.name()=='Circle context C '+kind) for kind in ('roads','waterways','water','coastal_water')];context.append(next(l for l in p.mapLayers().values() if l.name()=='Circle relief C'))
coverage=json.loads((OUT/'circle_context_frames.json').read_text())['frames'][2]['extent'];assert QgsRectangle(*coverage).contains(extent)
gi=QgsGeometry.fromPointXY(ci).buffer(r,180);gj=QgsGeometry.fromPointXY(cj).buffer(r,180);g5=QgsGeometry.fromPointXY(ci).buffer(2*r,180)
vi=layer('real_focal_2500',[gi],'100,75,122,15','#644B7A');vj=layer('real_other_2500',[gj],'48,126,145,12','#307E91');vx=layer('real_intersection',[gi.intersection(gj)],'48,126,145,65','#307E91');v5=layer('real_threshold_5000',[g5],'100,75,122,13','#644B7A',True)
dots=layer('real_exact_points',[QgsGeometry.fromPointXY(q) for f,q in allpoints],'','#355166',kind='Point')
focus=layer('real_focus_points',[QgsGeometry.fromPointXY(ci),QgsGeometry.fromPointXY(cj)],'','#172E43',kind='Point');focus.renderer().symbol().setSize(2.1)
l=QgsPrintLayout(p);l.initializeDefaults();l.setName('Methods - Real stations - 2.5 versus 5 km');l.pageCollection().page(0).setPageSize(QgsLayoutSize(456,242));p.layoutManager().addLayout(l)
text(l,'LAMEGO | SAME STATIONS, DIFFERENT GEOMETRIC RULES',8,5,440,10,17)
text(l,'Q2 2026 reporting locations · Current register brands · Identical extent, scale and logo positions',8,17,440,8,10)
titles=['A | Station inside the circle','B | Two station circles overlap','C | Equivalent centre-distance rule'];subs=['Include j only if d(i,j) ≤ 2.5 km','Each circle has r = 2.5 km','Pairwise intersection allows d(i,j) ≤ 5 km'];placements=[]
for k in range(3):
 x=8+k*150;text(l,titles[k],x,28,144,9,12);text(l,subs[k],x,38,144,7,9)
 m=QgsLayoutItemMap(l);l.addLayoutItem(m);m.setId('real_panel_'+str(k));m.attemptMove(QgsLayoutPoint(x,48));m.attemptResize(QgsLayoutSize(144,144));m.setCrs(crs);m.zoomToExtent(extent)
 m.setLayers([focus,dots]+([vi] if k==0 else [vx,vi,vj] if k==1 else [vi,v5])+context);m.setKeepLayerSet(True);m.setBackgroundEnabled(True);m.setBackgroundColor(QColor('#F5F3EF'));m.setFrameEnabled(True)
 placements.append(pictures(l,m,allpoints,8,focus_labels=[('i',ci),('j',cj)]));bar(l,m,x+3,181)
 text(l,('j excluded' if k==0 else 'j included')+f'  |  d(i,j) = {d/1000:.2f} km',x,195,144,9,11)
 text(l,'Purple circle: i; teal circle: j' if k==1 else ('Purple outline: 2.5 km' if k==0 else 'Dashed outline: 5 km; inner circle: 2.5 km'),x,205,144,7,9)
relative=[[(a['site_id'],[round(t,5) for t in a['offset_mm']]) for a in b] for b in placements];assert relative[0]==relative[1]==relative[2]
text(l,f"i: {fi['name']} ({fi['research_site_id']})  |  j: {fj['name']} ({fj['research_site_id']})",8,214,440,7,9)
text(l,'Sources: DGEG; OSM contributors / Geofabrik (28 Oct 2026, ODbL); Copernicus GLO-30. No administrative borders.',8,223,440,6,8)
text(l,'A doubled centre-distance threshold is not evidence of a 5 km economic market. Dots show exact locations; logos may be shifted.',8,230,440,6,8)
export(l,'presence_vs_overlap_real')
targetfile=OUT/'fuel_competition_portugal_circles_final.qgs';p.setFileName(str(targetfile));assert p.write()
with zipfile.ZipFile(targetfile.with_suffix('.qgz'),'w',zipfile.ZIP_DEFLATED) as z:z.write(targetfile,targetfile.name)
assert len(p.layoutManager().layouts())==4;assert before==sha(protected) and data_before==logical(OUT/'stations.gpkg')
manifest={'date':'2026-10-31','scope':'display only; no economic market or model approval','crs':'EPSG:3763','source_project_hash':before,'station_logical_hash':data_before,'circles_logo_placements':checks,'real_example':{'area':'Lamego','focal_id':str(fi['research_site_id']),'focal_name':str(fi['name']),'other_id':str(fj['research_site_id']),'other_name':str(fj['name']),'distance_m':d,'radius_m':r,'extent':[extent.xMinimum(),extent.yMinimum(),extent.xMaximum(),extent.yMaximum()],'stations':len(allpoints),'selection':'Nearest to Lamego target; other closest to 3.5 km among 3–4.5 km with full circle in frame; no prices','placements':placements,'context_extent_contains_frame':True,'presence':False,'pairwise_intersection':True,'intersection_area_m2':gi.intersection(gj).area()},'code_hash':sha(Path(__file__)),'logo_hashes':{k:sha(v) for k,v in logos.items()},'layouts':[a.name() for a in p.layoutManager().layouts()]}
(OUT/'circles_final_manifest.json').write_text(json.dumps(manifest,ensure_ascii=False,indent=2),encoding='utf-8');print(json.dumps({k:v for k,v in manifest['real_example'].items() if k!='placements'},ensure_ascii=False),flush=True);os._exit(0)
