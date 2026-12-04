"""Rebuild the descriptive Q2 map register. Run with QGIS Python and DuckDB.

No prices are read as values; reporting presence selects the map population.
This map sample is not an economic competitor-eligibility rule.
"""
import csv
import hashlib
import json
import os
import sys
from collections import Counter, defaultdict
from pathlib import Path
import duckdb

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / 'outputs/maps/stations_q2_2026'
OUT.mkdir(parents=True, exist_ok=True)
pointer = json.loads((ROOT / 'analysis/ACTIVE_DATASET.json').read_text())
inputs = {k: ROOT / pointer[k] for k in ('prices', 'source_audit', 'station_metadata')}
inputs['brand_overrides'] = ROOT / 'data/manual/map_brand_overrides_2026-10-30.json'
inputs['map_style'] = ROOT / 'analysis/map_style_v1.json'
style = json.loads(inputs['map_style'].read_text(encoding='utf-8'))
review = json.loads(inputs['brand_overrides'].read_text(encoding='utf-8'))
overrides = {r['research_site_id']: r for r in review['overrides']}
assert len(overrides) == len(review['overrides'])
def sha(p):
    h = hashlib.sha256()
    with p.open('rb') as f:
        for b in iter(lambda: f.read(4194304), b''): h.update(b)
    return h.hexdigest()
hashes = {k: sha(p) for k,p in inputs.items()}
c = duckdb.connect()
c.execute("SET threads=2")
c.execute("SET memory_limit='1GB'")
def records(sql, args=[]):
    r=c.execute(sql,args)
    return [dict(zip([x[0] for x in r.description], row)) for row in r.fetchall()]
population = records("""select research_site_id, min(Date) first_date, max(Date) last_date,
 count(distinct Date) reporting_days, count(*) fuel_day_rows
 from read_parquet(?) where Date between DATE '2026-04-01' and DATE '2026-06-30'
 and FuelId in ('2101','2105','3201','3400') group by research_site_id order by research_site_id""", [str(inputs['prices'])])
metadata=list(csv.DictReader(inputs['station_metadata'].open(encoding='utf-8-sig',newline='')))
assert len({r['station_id'] for r in metadata}) == len(metadata)
groups=defaultdict(list)
for r in metadata: groups[r['research_site_id']].append(r)
# Full supplied register last_reporting_date includes all supplied fuel products.
# Exact shared-day check is bounded to focal-fuel records; it does not claim all-fuel simultaneity.
overlaps=records("""select distinct a.research_site_id, a.StationId a_id, b.StationId b_id
 from (select distinct research_site_id,StationId,Date from read_parquet(?)) a
 join (select distinct research_site_id,StationId,Date from read_parquet(?)) b
 on a.research_site_id=b.research_site_id and a.Date=b.Date and a.StationId<b.StationId""",
 [str(inputs['source_audit']),str(inputs['source_audit'])])
byid={r['station_id']:r for r in metadata}
conflicting={r['research_site_id'] for r in overlaps if byid[r['a_id']]['brand_norm'] != byid[r['b_id']]['brand_norm']}
rows=[]; queue=[]
for p in population:
    site=p['research_site_id']; candidates=groups[site]
    assert len({(r['analysis_latitude'],r['analysis_longitude']) for r in candidates})==1, site
    last=max(r['last_reporting_date'] for r in candidates)
    latest=[r for r in candidates if r['last_reporting_date']==last]
    ambiguous=site in conflicting or len({r['brand_norm'] for r in latest})>1
    selected=sorted(latest,key=lambda r:int(r['station_id']))[0]
    # Stable ID tie break is permitted only for equivalent brand labels, not conflicts.
    brand='Unresolved brand' if ambiguous else selected['brand_raw'].strip()
    if not brand or brand=='NA': brand='Unknown brand'
    lon=float(selected['analysis_longitude']);lat=float(selected['analysis_latitude'])
    assert -180<=lon<=180 and -90<=lat<=90
    row=dict(research_site_id=site,source_ids='|'.join(sorted(r['station_id'] for r in candidates)),
      selected_source_id='' if ambiguous else selected['station_id'],name=selected['station_name_raw'],
      brand=brand,brand_norm='' if ambiguous else selected['brand_norm'],
      latest_record_date=last,brand_basis='current register; latest reporting source record across full history',
      brand_status='needs_review' if ambiguous else 'selected_by_approved_rule',
      longitude=lon,latitude=lat,coordinate_decision=selected['coordinate_decision'],
      address=selected['address_raw'],district=selected['district'],municipality=selected['municipality'],
      period_start='2026-04-01',period_end='2026-06-30',**{k:str(v) for k,v in p.items() if k!='research_site_id'})
    row.update(brand_before_review=brand,brand_reviewed_on='',brand_sources='',secondary_brand_note='')
    if site in overrides:
        o=overrides[site]
        assert brand == o['old_value'], (site, brand)
        assert o['selected_source_id'] in {r['station_id'] for r in candidates}
        row.update({k:o[k] for k in ('brand','brand_norm','selected_source_id','name','secondary_brand_note')})
        row.update(brand_status='web_reviewed_current_label',brand_basis=o['temporal_basis'],
                   brand_reviewed_on=review['reviewed_on'],brand_sources=' | '.join(o['sources']))
    rows.append(row)
    if ambiguous: queue.append(dict(research_site_id=site,field='brand',source_ids=row['source_ids'],
      alternatives='|'.join(sorted({r['brand_raw'] for r in candidates})),status='resolved_current_map_label' if site in overrides else 'needs_review',
      reason='Different brands with shared focal reporting day or tied latest record date',
      evidence='data/manual/map_brand_overrides_2026-10-30.json' if site in overrides else 'working_v1/source_records.parquet; station_metadata.csv',consequence='Current map label: '+row['brand'] if site in overrides else 'Neutral map symbol; no brand assigned'))
assert set(overrides).issubset({r['research_site_id'] for r in rows})
assert len(rows)==len({r['research_site_id'] for r in rows})
counts=Counter(r['brand'] for r in rows if r['brand'] not in ('Unknown brand','Unresolved brand'))
palette=style['colors']
for r in rows: r['map_category']=r['brand'] if r['brand'] in palette else 'Other brands'
def write_csv(name, values, fields=None):
    with (OUT/name).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields or list(values[0]));w.writeheader();w.writerows(values)
write_csv('station_register.csv', rows)
write_csv('brand_review_queue.csv',queue,['research_site_id','field','source_ids','alternatives','status','reason','evidence','consequence'])
write_csv('brand_counts.csv',[dict(brand=k,locations=v) for k,v in counts.most_common()])
write_csv('brand_colors.csv',[dict(category=k,color=v,locations=sum(r['map_category']==k for r in rows)) for k,v in palette.items()])
features=[dict(type='Feature',geometry=dict(type='Point',coordinates=[r['longitude'],r['latitude']]),properties=r) for r in rows]
(OUT/'stations.geojson').write_text(json.dumps(dict(type='FeatureCollection',features=features),ensure_ascii=False),encoding='utf-8')

from qgis.core import (QgsApplication,QgsVectorLayer,QgsProject,QgsVectorFileWriter,
    QgsMarkerSymbol,QgsRendererCategory,QgsCategorizedSymbolRenderer,QgsCoordinateReferenceSystem)
from qgis.PyQt.QtGui import QColor
app=QgsApplication([],False);app.initQgis()
project=QgsProject.instance()
layer=QgsVectorLayer(str(OUT/'stations.geojson'),'Reporting locations — Q2 2026','ogr')
assert layer.isValid() and layer.featureCount()==len(rows)
options=QgsVectorFileWriter.SaveVectorOptions();options.driverName='GPKG';options.layerName='stations'
options.actionOnExistingFile=QgsVectorFileWriter.CreateOrOverwriteFile
if '--style-only' not in sys.argv:
    result=QgsVectorFileWriter.writeAsVectorFormatV3(layer,str(OUT/'stations.gpkg'),project.transformContext(),options)
    assert result[0]==QgsVectorFileWriter.NoError, result
layer=QgsVectorLayer(str(OUT/'stations.gpkg')+'|layername=stations','Reporting locations — Q2 2026','ogr')
assert layer.isValid() and layer.featureCount()==len(rows)
actual={f['research_site_id']:f for f in layer.getFeatures()}
for r in rows:
    assert all(str(actual[r['research_site_id']][k])==str(r[k]) for k in ('brand','map_category','longitude','latitude'))
categories=[]
for name,color in palette.items():
    count=sum(r['map_category']==name for r in rows)
    if not count: continue
    symbol=QgsMarkerSymbol.createSimple({'name':'circle','color':color,'outline_color':'white','outline_width':str(style['outline_mm']),'size':str(style['symbol_mm'])})
    categories.append(QgsRendererCategory(name,symbol,f'{name} ({count:,})'))
layer.setRenderer(QgsCategorizedSymbolRenderer('map_category',categories))
layer.setDisplayExpression('"name" || \' — \' || "brand"')
project.addMapLayer(layer)
project.setCrs(QgsCoordinateReferenceSystem('EPSG:3763'))
project.viewSettings().setDefaultViewExtent(__import__('qgis.core',fromlist=['QgsReferencedRectangle']).QgsReferencedRectangle(layer.extent(),layer.crs()))
project.setTitle('Beyond Distance — reporting locations, Q2 2026')
project.setFileName(str(OUT/'fuel_competition_portugal.qgs'));assert project.write(), project.error()
# Package the standard project XML as QGZ without relying on QGIS temporary-directory access.
import zipfile
with zipfile.ZipFile(OUT/'fuel_competition_portugal.qgz','w',zipfile.ZIP_DEFLATED) as z:
    z.write(OUT/'fuel_competition_portugal.qgs','fuel_competition_portugal.qgs')
layer.saveNamedStyle(str(OUT/'stations.qml'))
from qgis.core import QgsMapSettings,QgsMapRendererParallelJob
from qgis.PyQt.QtCore import QSize
settings=QgsMapSettings();settings.setLayers([layer]);settings.setDestinationCrs(project.crs())
extent=settings.layerExtentToOutputExtent(layer,layer.extent());extent.scale(1.08)
settings.setExtent(extent);settings.setOutputSize(QSize(900,1200));settings.setBackgroundColor(QColor('white'))
job=QgsMapRendererParallelJob(settings);job.start();job.waitForFinished()
assert job.renderedImage().save(str(OUT/'inspection_preview.png'))
check=QgsProject();assert check.read(str(OUT/'fuel_competition_portugal.qgs'))
assert len(check.mapLayers())==1 and next(iter(check.mapLayers().values())).featureCount()==len(rows)
assert all(sha(inputs[k])==v for k,v in hashes.items())
manifest=dict(period=['2026-04-01','2026-06-30'],locations=len(rows),review_cases=len(queue),unresolved_review_cases=sum(r['status']=='needs_review' for r in queue),
    coordinate_crs='EPSG:4326 interpretation of supplied longitude/latitude; not surveyed entrances',
    display_crs='EPSG:3763',inputs=hashes,code_sha256=sha(Path(__file__)),duckdb=duckdb.__version__,
    checks=['Unique site key','Complete metadata join','Consistent within-site coordinates','Coordinate ranges',
      'Exact focal shared-day brand conflict check','GPKG feature count','QGIS project reopen','Rendered preview','Source hashes unchanged'],
    limitations=['Current record brands are not historical brand observations','Reporting is not operation',
      'No official boundary layer yet; project is an inspection map, not a final publication figure'])
manifest['outputs']={p.name:sha(p) for p in OUT.iterdir() if p.is_file() and p.name!='manifest.json'}
(OUT/'manifest.json').write_text(json.dumps(manifest,indent=2),encoding='utf-8')
print(json.dumps(manifest,indent=2),flush=True)
# QGIS/Qt shutdown is managed by process exit on this standalone runner.
os._exit(0)
