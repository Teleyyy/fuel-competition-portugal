"""Extended context for circle overview panels; preserve original context files."""
import sys,json,math,urllib.request,hashlib
from pathlib import Path
ROOT=Path(__file__).resolve().parents[1];OUT=ROOT/'outputs/maps/stations_q2_2026'
phase=sys.argv[1]
rows=json.loads((OUT/'circular_benchmarks_manifest.json').read_text(encoding='utf-8'))['scenarios']
frames=[]
for row in rows:
 x,y=row['center'];r=row['radius_m']
 frames.append({'id':row['id'],'extent':[x-r*1.42,y-r*1.14,x+r*1.42,y+r*1.14]})
cfg=OUT/'circle_context_frames.json';cfg.write_text(json.dumps({'frames':frames},indent=2))
if phase in ('roads','coast'):
 original=ROOT/'python'/('prepare_map_context.py' if phase=='roads' else 'prepare_coastal_water.py')
 code=original.read_text(encoding='utf-8-sig').replace("logo_atlas_manifest.json","circle_context_frames.json")
 code=code.replace("map_context.gpkg","circle_context.gpkg").replace("map_context_manifest.json","circle_context_manifest.json")
 code=code.replace("coastal_water.geojson","circle_coastal_water.geojson").replace("coastal_water_manifest.json","circle_coastal_water_manifest.json")
 exec(compile(code,str(original),'exec'),{'__file__':str(original),'__name__':'__main__'})
elif phase=='terrain':
 import numpy as np
 from osgeo import gdal
 from pyproj import Transformer
 gdal.UseExceptions()
 src=ROOT/'data/external/copernicus_dem';src.mkdir(exist_ok=True)
 tolon=Transformer.from_crs(3763,4326,always_xy=True)
 manifest=[]
 for f in frames:
  a,b,c,d=f['extent'];bounds=[a-300,b-300,c+300,d+300]
  corners=[tolon.transform(x,y) for x,y in [(a,b),(a,d),(c,b),(c,d)]]
  sources=[];origins=[]
  for lat in range(math.floor(min(y for x,y in corners)),math.floor(max(y for x,y in corners))+1):
   for lon in range(math.floor(min(x for x,y in corners)),math.floor(max(x for x,y in corners))+1):
    name=f"Copernicus_DSM_COG_10_N{lat:02d}_00_W{abs(lon):03d}_00_DEM"
    path=src/(name+'.tif');url='https://copernicus-dem-30m.s3.amazonaws.com/'+name+'/'+name+'.tif'
    if not path.exists():
     print('Downloading '+name,flush=True)
     tmp=path.with_suffix('.download');urllib.request.urlretrieve(url,str(tmp));tmp.replace(path)
    sources.append(str(path));origins.append({'url':url,'sha256':hashlib.sha256(path.read_bytes()).hexdigest()})
  vrt=gdal.BuildVRT('',sources)
  dem=OUT/('circle_elevation_'+f['id']+'.tif');shade=OUT/('circle_hillshade_'+f['id']+'.tif')
  ds=gdal.Warp(str(dem),vrt,dstSRS='EPSG:3763',outputBounds=bounds,xRes=30,yRes=30,resampleAlg='bilinear',dstNodata=-9999,creationOptions=['COMPRESS=DEFLATE'])
  arr=ds.ReadAsArray();missing=int((arr==-9999).sum())
  # Ocean-edge nodata, if any, is explicitly counted, never treated as terrain.
  ds=None
  out=gdal.DEMProcessing(str(shade),str(dem),'hillshade',multiDirectional=True,altitude=45,zFactor=1,scale=1,computeEdges=True,creationOptions=['COMPRESS=DEFLATE']);assert out;out=None
  manifest.append({'id':f['id'],'bounds':bounds,'missing_pixels':missing,'sources':origins,'sha256':hashlib.sha256(shade.read_bytes()).hexdigest()})
 (OUT/'circle_hillshade_manifest.json').write_text(json.dumps({'source':'Copernicus GLO-30 DSM','pixel_m':30,'z_factor':1,'frames':manifest},indent=2))
 print(json.dumps(manifest),flush=True)