"""Build two descriptive thesis plates using the QGIS print layout engine."""
import hashlib
import json
import math
import os
from pathlib import Path

import geopandas as gpd
import shapely
from qgis.PyQt.QtCore import QVariant
from qgis.PyQt.QtGui import QColor, QFont, QFontDatabase
from qgis.core import (
    Qgis, QgsApplication, QgsCoordinateReferenceSystem, QgsCoordinateTransform,
    QgsFeature, QgsField, QgsFillSymbol, QgsGeometry, QgsLayoutExporter,
    QgsLayoutItemLabel, QgsLayoutItemMap, QgsLayoutItemScaleBar, QgsLayoutItemShape, QgsLayoutPoint,
    QgsLayoutSize, QgsLineSymbol, QgsMarkerSymbol, QgsPointXY, QgsPrintLayout,
    QgsProject, QgsRectangle, QgsRuleBasedRenderer, QgsSingleSymbolRenderer, QgsTextFormat,
    QgsVectorFileWriter, QgsVectorLayer,
)

ROOT = Path(__file__).resolve().parents[1]
ATLAS = ROOT / "outputs/maps/stations_q2_2026"
OUT = ROOT / "outputs/maps/traffic_atlas_142"
FIG = ROOT / "Latex - master thesis/figures/traffic"
BASE = ATLAS / "fuel_competition_portugal_circles_final.qgz"
NILU = ROOT / "data/external/traffic_od_20261115/portugal.parquet"
INE = ROOT / "data/derived/traffic_preflight_141/traffic_cartography.gpkg"
NOVA = "https://run.unl.pt/server/api/core/bitstreams/446b6e04-c32e-48ad-9c73-b8d5bcf44b1b/content"
CRS = QgsCoordinateReferenceSystem("EPSG:3763")
BLUES = ["#c1ced8", "#83a7bf", "#3b789e", "#123e66"]
BREAKS = [1000, 5000, 15000]
WIDTHS = [0.12, 0.21, 0.34, 0.53]
LABELS = ["<1,000", "1,000–4,999", "5,000–14,999", "15,000+"]
INK = "#253b4b"
WATER = "#dde8ed"
PAIR = {"Almada to Lisbon": 26879, "Lisbon to Almada": 3214}


def digest(path):
    with path.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def add_label(layout, value, x, y, w, h, size=9, color=INK, bold=False):
    item = QgsLayoutItemLabel(layout)
    item.setText(value)
    font = QFont("Arial")
    font.setPointSizeF(size)
    font.setBold(bold)
    fmt = QgsTextFormat()
    fmt.setFont(font)
    fmt.setSize(size)
    fmt.setColor(QColor(color))
    item.setTextFormat(fmt)
    item.setMargin(0)
    layout.addLayoutItem(item)
    item.attemptResize(QgsLayoutSize(w, h))
    item.attemptMove(QgsLayoutPoint(x, y))
    item.setZValue(100)
    return item


def add_swatch(layout, x, y, color, height):
    item = QgsLayoutItemShape(layout)
    item.setShapeType(QgsLayoutItemShape.Rectangle)
    item.setSymbol(QgsFillSymbol.createSimple({'color': color, 'outline_style': 'no'}))
    layout.addLayoutItem(item)
    item.attemptResize(QgsLayoutSize(7, height))
    item.attemptMove(QgsLayoutPoint(x, y - height / 2))
    return item


def add_map(layout, name, extent, layers, x, y, w, h, background="#f7f7f4"):
    item = QgsLayoutItemMap(layout)
    layout.addLayoutItem(item)
    item.setId(name)
    item.attemptMove(QgsLayoutPoint(x, y))
    item.attemptResize(QgsLayoutSize(w, h))
    item.setCrs(CRS)
    item.zoomToExtent(extent)
    item.setLayers(layers)
    item.setKeepLayerSet(True)
    item.setBackgroundEnabled(True)
    item.setBackgroundColor(QColor(background))
    item.setFrameEnabled(True)
    item.setFrameStrokeColor(QColor("#a4b1b9"))
    return item


def add_scale(layout, item, x, y, km):
    bar = QgsLayoutItemScaleBar(layout)
    bar.setStyle("Single Box")
    bar.setLinkedMap(item)
    bar.setUnits(Qgis.DistanceUnit.Kilometers)
    bar.setUnitsPerSegment(km)
    bar.setNumberOfSegments(2)
    bar.setNumberOfSegmentsLeft(0)
    bar.setUnitLabel("km")
    txt = QgsTextFormat()
    txt.setFont(QFont("Arial"))
    txt.setSize(7)
    bar.setTextFormat(txt)
    bar.setHeight(1.1)
    layout.addLayoutItem(bar)
    bar.attemptMove(QgsLayoutPoint(x, y))
    bar.setZValue(101)


def point_label(layout, item, point, value, dx, dy, size=8, color=INK):
    extent = item.extent()
    pos = item.positionWithUnits()
    size_mm = item.sizeWithUnits()
    x = pos.x() + (point.x() - extent.xMinimum()) / extent.width() * size_mm.width()
    y = pos.y() + (extent.yMaximum() - point.y()) / extent.height() * size_mm.height()
    return add_label(layout, value, x + dx, y + dy, 39, 4, size, color, True)


def new_layout(project, name, width, height):
    layout = QgsPrintLayout(project)
    layout.initializeDefaults()
    layout.setName(name)
    layout.pageCollection().page(0).setPageSize(QgsLayoutSize(width, height))
    assert project.layoutManager().addLayout(layout)
    return layout


def export(layout, stem):
    exporter = QgsLayoutExporter(layout)
    settings = QgsLayoutExporter.PdfExportSettings()
    settings.dpi = 300
    settings.exportMetadata = False
    assert exporter.exportToPdf(str(FIG / (stem + ".pdf")), settings) == QgsLayoutExporter.Success


def clone_layer(project, name, find):
    layer = find(name).clone()
    project.addMapLayer(layer)
    return layer


def traffic_style(layer):
    root = QgsRuleBasedRenderer.Rule(None)
    tests = ['"LV_ADT" < 1000', '"LV_ADT" >= 1000 AND "LV_ADT" < 5000',
             '"LV_ADT" >= 5000 AND "LV_ADT" < 15000', '"LV_ADT" >= 15000']
    for test, color, width, label in zip(tests, BLUES, WIDTHS, LABELS):
        rule = QgsRuleBasedRenderer.Rule(QgsLineSymbol.createSimple(
            {"line_color": color, "line_width": str(width), "capstyle": "round"}))
        rule.setFilterExpression(test)
        rule.setLabel(label)
        root.appendChild(rule)
    layer.setRenderer(QgsRuleBasedRenderer(root))


def write_arrow_layer(project, path, positions):
    mem = QgsVectorLayer("Polygon?crs=EPSG:3763", "Lisbon commuter directions", "memory")
    provider = mem.dataProvider()
    provider.addAttributes([QgsField("residence_to_destination", QVariant.String), QgsField("commuters", QVariant.Int)])
    mem.updateFields()
    a, b = positions
    for origin, dest, count, shaft in [
        (a, b, PAIR["Almada to Lisbon"], 108),
        (b, a, PAIR["Lisbon to Almada"], 33),
    ]:
        dx, dy = dest.x() - origin.x(), dest.y() - origin.y()
        n = math.hypot(dx, dy)
        ux, uy = dx / n, dy / n
        ox, oy = -uy, ux

        def point(fraction, offset):
            return QgsPointXY(origin.x() + fraction * dx + offset * ox,
                              origin.y() + fraction * dy + offset * oy)

        gap, head = 355, 300 if count > 10000 else 170
        shape = [point(.13, gap - shaft), point(.73, gap - shaft), point(.73, gap - head),
                 point(.86, gap), point(.73, gap + head), point(.73, gap + shaft), point(.13, gap + shaft)]
        feature = QgsFeature(mem.fields())
        feature.setAttributes(["Almada to Lisbon" if count > 10000 else "Lisbon to Almada", count])
        feature.setGeometry(QgsGeometry.fromPolygonXY([shape + shape[:1]]))
        assert provider.addFeatures([feature])[0]
    opts = QgsVectorFileWriter.SaveVectorOptions()
    opts.driverName = "GPKG"
    opts.layerName = "lisbon_directions"
    assert QgsVectorFileWriter.writeAsVectorFormatV3(mem, str(path), project.transformContext(), opts)[0] == 0
    v = QgsVectorLayer(str(path) + "|layername=lisbon_directions", "INE census 2021 | directional example", "ogr")
    assert v.isValid() and v.featureCount() == 2
    v.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
        {"color": "#8d4d36", "outline_style": "no"})))
    project.addMapLayer(v)
    return v


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    FIG.mkdir(parents=True, exist_ok=True)
    qgis = QgsApplication([], False)
    qgis.initQgis()
    for font in ("arial.ttf", "arialbd.ttf"):
        assert QFontDatabase.addApplicationFont(str(Path(os.environ["WINDIR"]) / "Fonts" / font)) >= 0
    project = QgsProject.instance()
    assert project.read(str(BASE)), project.error()
    find = lambda name: next(layer for layer in project.mapLayers().values() if layer.name() == name)
    frames = {
        f: next(l for l in project.layoutManager().layouts() if l.name().startswith("Circles " + f))
        .itemById("fixed_extent_" + f).extent() for f in "ABC"
    }
    for layout in list(project.layoutManager().layouts()):
        project.layoutManager().removeLayout(layout)
    stations = clone_layer(project, "Inset stations v3", find)
    stations.setName("DGEG reporting locations | Q2 2026")
    stations.setRenderer(QgsSingleSymbolRenderer(QgsMarkerSymbol.createSimple(
        {"name": "circle", "size": "1.35", "color": "#162f43", "outline_color": "white", "outline_width": "0.22"})))
    admin = clone_layer(project, "Municipal boundaries v3", find)
    admin.setName("Mainland municipalities | CAOP 2025")
    admin.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
        {"color": "#f0eee8", "outline_color": "#dad6cd", "outline_width": "0.085"})))
    commutes = QgsVectorLayer(str(INE) + "|layername=ine_major_municipal_links", "INE 2021 | selected two-way ties", "ogr")
    assert commutes.isValid() and commutes.featureCount() == 625
    line = QgsLineSymbol.createSimple({"line_color": "#86503f", "line_width": "0.11"})
    from qgis.core import QgsProperty
    line.setDataDefinedWidth(QgsProperty.fromExpression(
        'clamp(0.10, 0.10 + 0.13 * log10("interactions_2021_both_directions" / 500.0), 0.38)'))
    line.setOpacity(.72)
    commutes.setRenderer(QgsSingleSymbolRenderer(line))
    project.addMapLayer(commutes)
    transform = QgsCoordinateTransform(QgsCoordinateReferenceSystem("EPSG:4326"), CRS, project)
    places = json.loads((ROOT / "analysis/inset_design_v4.json").read_text(encoding="utf-8"))["places"]
    coordinates = {p["name"]: transform.transform(QgsPointXY(p["lon"], p["lat"])) for p in places}

    roads = gpd.read_parquet(NILU, columns=["id", "LV_ADT", "geometry"]).to_crs(3763)
    road_path = OUT / "nilu_atlas_roads.gpkg"
    road_stage = OUT / ".nilu_atlas_roads_build.gpkg"
    if road_stage.exists():
        raise FileExistsError(road_stage)
    counts = {}
    for f, e in frames.items():
        bounds = (e.xMinimum(), e.yMinimum(), e.xMaximum(), e.yMaximum())
        panel = roads.iloc[roads.sindex.query(shapely.box(*bounds), predicate="intersects")].copy()
        assert len(panel) and panel.id.is_unique and panel.LV_ADT.ge(0).all()
        counts[f] = len(panel)
        panel.to_file(road_stage, layer="nilu_" + f.lower(), driver="GPKG", index=False)
    road_stage.replace(road_path)
    arrow_path = OUT / "lisbon_census_directions.gpkg"
    arrow_stage = OUT / ".lisbon_census_directions_build.gpkg"
    arrows = write_arrow_layer(project, arrow_stage, [coordinates["Almada"], coordinates["Lisboa"]])
    project.removeMapLayer(arrows.id())
    arrow_stage.replace(arrow_path)
    arrows = QgsVectorLayer(str(arrow_path) + "|layername=lisbon_directions", "INE 2021 | directional example", "ogr")
    arrows.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple({"color": "#8d4d36", "outline_style": "no"})))
    assert arrows.isValid()
    project.addMapLayer(arrows)

    context = {f: [find("Circle context " + f + " " + v) for v in ("waterways", "water", "coastal_water")]
               + [find("Circle relief " + f)] for f in "ABC"}
    tagus_roads = clone_layer(project, "Circle context B roads", find)
    tagus_roads.setName("Tagus | OSM road context")
    tagus_roads.setOpacity(0.4)
    kept = [stations, admin, commutes, arrows, tagus_roads, *(l for group in context.values() for l in group)]
    l = new_layout(project, "Road traffic | Porto, Tagus and Douro", 190, 76)
    for i, (f, name) in enumerate(zip("ABC", ["Porto", "Lisbon–Almada", "Peso da Régua–Lamego"])):
        x = 2 + 63 * i
        add_label(l, name, x, 2, 61, 6, 11, bold=True)
        layer = QgsVectorLayer(str(road_path) + "|layername=nilu_" + f.lower(), "NILU | " + name, "ogr")
        assert layer.isValid() and layer.featureCount() == counts[f]
        traffic_style(layer)
        project.addMapLayer(layer)
        kept.append(layer)
        m = add_map(l, "nilu_" + f, frames[f], [stations, layer] + context[f], x, 10, 60, 48)
        add_scale(l, m, x + 1.5, 46, 1)
    add_label(l, "Light vehicles per day", 2, 62, 45, 5, 9, bold=True)
    for i, (color, label) in enumerate(zip(BLUES, LABELS)):
        x = 46 + 34 * i
        add_swatch(l, x, 64.3, color, 2 * WIDTHS[i])
        add_label(l, label, x + 9, 62, 29, 5, 8.5)
    add_label(l, "NILU / KNMI G-SWIFT model  •  ●  DGEG reporting location, Q2 2026", 2, 69, 183, 5, 8)
    export(l, "nilu_road_intensity")

    n = new_layout(project, "Commuting | national ties and Tagus directions", 190, 106)
    add_label(n, "Mainland Portugal", 2, 2, 67, 6, 11, bold=True)
    add_label(n, "Lisbon–Almada", 76, 2, 111, 6, 11, bold=True)
    add_map(n, "ine_mainland", QgsRectangle(admin.extent().xMinimum() - 8000, admin.extent().yMinimum() - 8000, admin.extent().xMaximum() + 8000, admin.extent().yMaximum() + 8000), [commutes, admin], 2, 10, 68, 84)
    b = frames["B"]
    scale = 1.06
    local = QgsRectangle(b.center().x() - b.width() * scale / 2, b.center().y() - b.height() * scale / 2,
                         b.center().x() + b.width() * scale / 2, b.center().y() + b.height() * scale / 2)
    m = add_map(n, "ine_tagus", local, [arrows, tagus_roads] + context["B"][:3] + [admin], 76, 10, 111, 82, WATER)
    add_scale(n, m, 78, 80, 1)
    point_label(n, m, coordinates["Lisboa"], "Lisbon", -5, 1)
    point_label(n, m, coordinates["Almada"], "Almada", 2, 1)
    add_label(n, "Top three ties per municipality", 2, 96, 72, 7, 8)
    add_label(n, "Almada → Lisbon   26,879", 76, 96, 55, 7, 8, "#773f2d", True)
    add_label(n, "Lisbon → Almada   3,214", 133, 96, 55, 7, 8, "#773f2d", True)
    export(n, "ine_commuting_interactions")

    project.removeMapLayers([i for i in project.mapLayers() if i not in {v.id() for v in kept}])
    project.setFilePathStorage(Qgis.FilePathType.Relative)
    target = OUT / "portugal_traffic_atlas.qgz"
    project.setFileName(str(target))
    assert project.write(), project.error()
    assert project.read(str(target)), project.error()
    assert len(project.layoutManager().layouts()) == 2 and all(v.isValid() for v in project.mapLayers().values())
    assert all(len([item for item in layout.items() if isinstance(item, QgsLayoutItemMap)]) in (2, 3)
               for layout in project.layoutManager().layouts())
    inputs = [BASE, NILU, INE, ROOT / "analysis/inset_design_v4.json",
              ATLAS / "stations.gpkg", ATLAS / "circle_context.gpkg",
              *(ATLAS / f"circle_hillshade_{f}.tif" for f in "ABC")]
    meta = {"crs": "EPSG:3763", "qgis": Qgis.QGIS_VERSION, "counts": counts, "breaks_lv_adt": BREAKS,
            "directions": PAIR, "directions_source": NOVA + " (Annex A.1, printed p. 101)",
            "input_sha256": {p.relative_to(ROOT).as_posix(): digest(p) for p in inputs},
            "code_sha256": digest(Path(__file__)),
            "output_sha256": {p.relative_to(ROOT).as_posix(): digest(p) for p in
                              [road_path, arrow_path, target, *sorted(FIG.glob("*.pdf"))]}}
    (OUT / "manifest.json").write_text(json.dumps(meta, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({"road_links": counts, "commuting_links": 625, "project": str(target)}), flush=True)
    os._exit(0)


if __name__ == "__main__":
    main()

