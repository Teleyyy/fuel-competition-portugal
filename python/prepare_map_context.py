"""Extract buffered inset context from immutable dated Geofabrik GeoPackage."""
import json,hashlib,zipfile,os
from pathlib import Path
from qgis.core import *
from osgeo import ogr
ROOT=Path(__file__).resolve().parents[1]
SRC=ROOT/'data/external/osm_20261028'
OUT=ROOT/'outputs/maps/stations_q2_2026'
archive=SRC/'portugal-261028-free.gpkg.zip'
def sha(path):
    h=hashlib.sha256()
    with path.open('rb') as f:
        for b in iter(lambda:f.read(4194304),b''):h.update(b)
    return h.hexdigest()
with zipfile.ZipFile(archive) as z:
    assert z.testzip() is None
    members=[n for n in z.namelist() if n.endswith('.gpkg')]
    assert len(members)==1,members
    destination=SRC/Path(members[0]).name
    if not destination.exists():
        with z.open(members[0]) as source,destination.open('wb') as target:
            import shutil
            shutil.copyfileobj(source,target)
ds=ogr.Open(str(destination));names=[ds.GetLayer(i).GetName() for i in range(ds.GetLayerCount())]
print(names,flush=True)
app=QgsApplication([],False);app.initQgis();p=QgsProject.instance()
frames=json.loads((OUT/'logo_atlas_manifest.json').read_text(encoding='utf-8'))['frames']
target_crs=QgsCoordinateReferenceSystem('EPSG:3763')
result=[]
for output,needle in [('water','water_a'),('waterways','waterways'),('roads','roads')]:
    matches=[n for n in names if needle in n]
    assert len(matches)==1,(needle,matches)
    layer=QgsVectorLayer(str(destination)+'|layername='+matches[0],output,'ogr');assert layer.isValid()
    tr=QgsCoordinateTransform(target_crs,layer.crs(),p)
    ids=set()
    for frame in frames:
        rect=QgsRectangle(*frame['extent']);rect.grow(2000)
        request=QgsFeatureRequest().setFilterRect(tr.transformBoundingBox(rect))
        ids.update(f.id() for f in layer.getFeatures(request))
    assert ids
    layer.selectByIds(list(ids))
    options=QgsVectorFileWriter.SaveVectorOptions();options.driverName='GPKG';options.layerName=output
    options.onlySelectedFeatures=True
    options.ct=QgsCoordinateTransform(layer.crs(),target_crs,p)
    options.actionOnExistingFile=QgsVectorFileWriter.CreateOrOverwriteFile if output=='water' else QgsVectorFileWriter.CreateOrOverwriteLayer
    status=QgsVectorFileWriter.writeAsVectorFormatV3(layer,str(OUT/'map_context.gpkg'),p.transformContext(),options)
    assert status[0]==QgsVectorFileWriter.NoError,status
    check=QgsVectorLayer(str(OUT/'map_context.gpkg')+'|layername='+output,output,'ogr')
    assert check.isValid() and check.featureCount()==len(ids) and check.crs().authid()=='EPSG:3763'
    invalid=sum(not f.geometry().isGeosValid() for f in check.getFeatures())
    result.append(dict(layer=output,source_layer=matches[0],source_crs=layer.crs().authid(),features=len(ids),invalid_geometries=invalid))
    assert invalid==0,(output,invalid)
manifest=dict(source_url='https://download.geofabrik.de/europe/portugal-261028-free.gpkg.zip',retrieved_on='2026-10-30',snapshot='2026-10-28',license='ODbL 1.0',attribution='OpenStreetMap contributors / Geofabrik',archive_sha256=sha(archive),source_sha256=sha(destination),derived_sha256=sha(OUT/'map_context.gpkg'),selection='features intersecting each inset rectangle buffered by 2000 m; whole features retained',purpose='cartographic context only, not historical network or routing graph',layers=result)
(OUT/'map_context_manifest.json').write_text(json.dumps(manifest,indent=2),encoding='utf-8')
print(json.dumps(manifest),flush=True);os._exit(0)
