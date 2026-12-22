import rasterio
from rasterio.features import shapes
from shapely.geometry import shape

import whitebox_workflows as wbw
import geopandas as gpd

from pathlib import Path

# ------------------------------------------------------------
# PROJECT SETTINGS
# ------------------------------------------------------------

wbe = wbw.WbEnvironment()

import os
project_dir = Path(os.environ["BASINS_PROJECT_DIR"])

pour_file = (
    project_dir /
    "pour.gpkg"
)

flow_dir_file = (
    project_dir /
    "test" /
    "hydroProcess" /
    "test" /
    "flow_direction" /
    "FilledDEM_flow_dir.tif"
)

output_dir = (
    project_dir /
    "delineated_basins"
)

output_dir.mkdir(
    parents=True,
    exist_ok=True
)

# ------------------------------------------------------------
# READ POUR POINT
# ------------------------------------------------------------

pour_points_gdf = gpd.read_file(
    pour_file,
    layer="outlet_candidates_2500__candidate_outlets"
)

print(f"Pour points loaded: {len(pour_points_gdf)}")

if len(pour_points_gdf) != 1:
    raise ValueError(
        f"Expected exactly one pour point, found {len(pour_points_gdf)}"
    )

# ------------------------------------------------------------
# READ FLOW DIRECTION
# ------------------------------------------------------------

print("Reading flow direction raster...")

d8_pointer = wbe.read_raster(
    str(flow_dir_file)
)

# ------------------------------------------------------------
# READ POUR POINT AS WHITEBOX VECTOR
# ------------------------------------------------------------

pour_points = wbe.read_vector(
    str(pour_file)
)

# ------------------------------------------------------------
# DELINEATE WATERSHED
# ------------------------------------------------------------

print("Delineating watershed...")

watershed = wbe.hydrology.watersheds_basins.watershed(
    d8_pntr=d8_pointer,
    pour_pts=pour_points
)

# ------------------------------------------------------------
# SAVE WATERSHED RASTER
# ------------------------------------------------------------

watershed_raster = (
    output_dir /
    "watershed.tif"
)

wbe.write_raster(
    watershed,
    str(watershed_raster)
)

print(f"Saved raster: {watershed_raster.name}")

# ------------------------------------------------------------
# CONVERT TO POLYGON
# ------------------------------------------------------------

with rasterio.open(watershed_raster) as src:

    data = src.read(1, masked=True)

    valid_mask = ~data.mask

    polygons = []

    for geom, value in shapes(
        data.filled(0),
        mask=valid_mask,
        transform=src.transform
    ):

        # ignore background pixels
        if value == 0:
            continue

        polygons.append({
            "geometry": shape(geom),
            "value": int(value)
        })

watershed_gdf = gpd.GeoDataFrame(
    polygons,
    crs=src.crs
)

# ------------------------------------------------------------
# SAVE POLYGON
# ------------------------------------------------------------

watershed_polygon = (
    output_dir /
    "watershed.gpkg"
)

if watershed_polygon.exists():
    watershed_polygon.unlink()

watershed_gdf.to_file(
    watershed_polygon,
    driver="GPKG"
)

print(
    f"Saved polygon: {watershed_polygon.name}"
)

print("Watershed delineation complete.")