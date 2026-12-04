"""Dated OSM cartographic context; never a routing graph or historical network."""
from pathlib import Path
from qgis.core import *
from qgis.PyQt.QtGui import QColor

ROOT=Path(__file__).resolve().parents[1]
DATA=ROOT/'outputs/maps/stations_q2_2026/map_context.gpkg'

def add_context(project):
    if not DATA.exists(): return []
    layers=[]
    for name in ('coastal_water','water','waterways','roads'):
        layer=QgsVectorLayer(str(DATA)+'|layername='+name,'OSM '+name+' | 2026-10-28','ogr')
        assert layer.isValid(),name
        if name in ('water','coastal_water'):
            layer.renderer().setSymbol(QgsFillSymbol.createSimple({'color':'#DCEBF0','outline_style':'no'}))
        elif name=='waterways':
            layer.renderer().setSymbol(QgsLineSymbol.createSimple({'line_color':'#B5D0DB','line_width':'0.11'}))
        else:
            root=QgsRuleBasedRenderer.Rule(None)
            for classes,color,width in [(['motorway','motorway_link','trunk','trunk_link'],'#88969C',0.42),(['primary','primary_link','secondary','secondary_link'],'#A3ACAE',0.27),(['tertiary','tertiary_link'],'#BAC1C1',0.18),(['residential','unclassified','living_street','service'],'#D1D5D3',0.10)]:
                rule=QgsRuleBasedRenderer.Rule(QgsLineSymbol.createSimple({'line_color':color,'line_width':str(width),'line_style':'solid'}))
                rule.setFilterExpression('"fclass" IN ('+','.join("'"+c+"'" for c in classes)+')')
                rule.setLabel('/'.join(classes[:2]));root.appendChild(rule)
            layer.setRenderer(QgsRuleBasedRenderer(root))
        project.addMapLayer(layer);layers.append(layer)
    # Draw roads above water; source bridge geometries remain continuous.
    result=list(reversed(layers))
    for frame in ('A','B','C'):
        path=DATA.parent/('hillshade_'+frame+'.tif')
        if path.exists():
            raster=QgsRasterLayer(str(path),'Relief '+frame+' | Copernicus GLO-30 DSM')
            assert raster.isValid()
            renderer=QgsSingleBandGrayRenderer(raster.dataProvider(),1)
            contrast=QgsContrastEnhancement(raster.dataProvider().dataType(1))
            contrast.setContrastEnhancementAlgorithm(QgsContrastEnhancement.StretchToMinimumMaximum)
            contrast.setMinimumValue(0);contrast.setMaximumValue(255)
            renderer.setContrastEnhancement(contrast);renderer.setOpacity(0.22)
            raster.setRenderer(renderer);project.addMapLayer(raster);result.append(raster)
    return result

def apply_context(layout,map_item,layers):
    if not layers:return
    base=[x for x in map_item.layers() if not any(word in x.name().lower() for word in ('municip','district','nuts','boundary','boundaries')) and 'OSM ' not in x.name() and not x.name().startswith('Mainland Portugal')]
    map_item.setLayers(layers+base);map_item.setKeepLayerSet(True)
    map_item.setBackgroundEnabled(True);map_item.setBackgroundColor(QColor('#F5F3EF'))
    for item in layout.items():
        if isinstance(item,QgsLayoutItemLabel) and 'Roads and river network' in item.text():
            item.setText('North up\nETRS89 / Portugal TM06\n\nGray lines: roads\nBlue: water\nShading: surface relief\nNo administrative borders\n\nIllustrative context; not a\nvalidated routing graph.')
        if isinstance(item,QgsLayoutItemLabel) and ('Sources:' in item.text() or 'Source:' in item.text()):
            item.setText('Sources: DGEG; OpenStreetMap contributors / Geofabrik (ODbL), 28 Oct 2026; Copernicus DEM GLO-30.\nQ2 reporting locations; current roads. Shading: surface model, 1x vertical scale. Logos are illustrative.')
