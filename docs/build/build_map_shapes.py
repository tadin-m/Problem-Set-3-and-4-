"""
Build docs/map-shapes.js: simplified SVG outlines of Brazil's 558 microregions (website only).

Sources (public, derived from IBGE boundaries):
  - Microregions: github.com/fititnt/gis-dataset-brasil (microrregiao/geojson/microrregiao.json),
    554 of the 558 microregions.
  - The 4 missing microregions (21007, 25023, 41023, 41039) are rebuilt by merging their
    municipalities from github.com/tbrugz/geodata-br (geojson/geojs-<UF>-mun.json), using the
    municipality list in docs/build/munic_to_microreg.csv (created by docs/build/website_data.R).

Run from the repository root:  python docs/build/build_map_shapes.py
Requires: shapely (pip install shapely). Only needed if the map shapes must be rebuilt;
docs/map-shapes.js is already included in the repository.
"""
import csv, json, math, os, urllib.request
from shapely.geometry import shape, mapping
from shapely.ops import unary_union

MICRO_URL = "https://raw.githubusercontent.com/fititnt/gis-dataset-brasil/master/microrregiao/geojson/microrregiao.json"
MUN_URL = "https://raw.githubusercontent.com/tbrugz/geodata-br/master/geojson/geojs-{uf}-mun.json"
CACHE = os.path.join("docs", "build", "cache")
TOLERANCE = 0.02          # simplification in degrees (~2 km)
LON0, LAT0, K = -74.5, 5.5, 20.0
COSLAT = math.cos(math.radians(-14))


def fetch(url, name, encoding="utf-8"):
    os.makedirs(CACHE, exist_ok=True)
    path = os.path.join(CACHE, name)
    if not os.path.exists(path):
        urllib.request.urlretrieve(url, path)
    return json.loads(open(path, "rb").read().decode(encoding))


def ibge_code(geocodigo):
    # "350835" = state 35, mesoregion 08, microregion 35  ->  IBGE microregion code 35035
    return int(geocodigo[:2]) * 1000 + int(geocodigo[4:])


def to_path(geom):
    parts = []
    polys = [geom] if geom.geom_type == "Polygon" else list(geom.geoms)
    for poly in polys:
        ring = poly.exterior.coords
        if len(ring) < 4:
            continue
        pts = [((lon - LON0) * COSLAT * K, (LAT0 - lat) * K) for lon, lat in ring]
        parts.append("M" + "L".join(f"{x:.1f},{y:.1f}" for x, y in pts[:-1]) + "Z")
    return "".join(parts)


def main():
    shapes = {}
    micro = fetch(MICRO_URL, "microrregiao.json", encoding="latin-1")
    for ft in micro["features"]:
        shapes[ibge_code(ft["properties"]["GEOCODIGO"])] = shape(ft["geometry"]).buffer(0)

    munic = {}
    with open(os.path.join("docs", "build", "munic_to_microreg.csv")) as f:
        for row in csv.DictReader(f):
            munic.setdefault(int(float(row["microreg"])), []).append(row["munic"].split(".")[0])
    needed = sorted(set(munic) - set(shapes))
    for uf in sorted({m // 1000 for m in needed}):
        mun = fetch(MUN_URL.format(uf=uf), f"mun_{uf}.json")
        geoms = {ft["properties"]["id"][:6]: shape(ft["geometry"]).buffer(0) for ft in mun["features"]}
        for m in [m for m in needed if m // 1000 == uf]:
            shapes[m] = unary_union([geoms[c] for c in munic[m] if c in geoms])

    assert len(shapes) == 558, len(shapes)
    out = {str(k): to_path(v.simplify(TOLERANCE, preserve_topology=True)) for k, v in sorted(shapes.items())}
    width = round((-34.0 - LON0) * COSLAT * K)
    height = round((LAT0 + 34.0) * K)
    with open(os.path.join("docs", "map-shapes.js"), "w") as f:
        f.write("// Created by docs/build/build_map_shapes.py - do not edit by hand.\n")
        f.write(f"window.MAP_VIEWBOX = '0 0 {width} {height}';\n")
        f.write("window.MAP_SHAPES = " + json.dumps(out, separators=(",", ":")) + ";\n")
    print(f"Wrote docs/map-shapes.js ({len(out)} microregions)")


if __name__ == "__main__":
    main()
