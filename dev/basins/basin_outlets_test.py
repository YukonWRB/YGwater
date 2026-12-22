import geopandas as gpd
import rasterio
import numpy as np

from pathlib import Path
from rasterio.features import geometry_mask
from shapely.geometry import Point

# ------------------------------------------------------------
# PROJECT SETTINGS
# ------------------------------------------------------------

import os
project_dir = Path(os.environ["BASINS_PROJECT_DIR"])

basin_file = project_dir / "test_basin.gpkg"

pour_file = project_dir / "manual_point.gpkg"

accum_file = (
    project_dir
    / "test"
    / "hydroProcess"
    / "test"
    / "flow_accumulation"
    / "FilledDEM_flow_accum.tif"
)

stream_file = (
    project_dir
    / "stream_networks"
    / "FilledDEM_streams_2500.tif"
)

output_dir = project_dir / "outlet_analysis"
output_dir.mkdir(parents=True, exist_ok=True)

output_file = (
    output_dir
    / "outlet_candidates_2500.gpkg"
)

# ------------------------------------------------------------
# PARAMETERS
# ------------------------------------------------------------

basin_name = "8050227070"

boundary_tolerance = 300

candidate_spacing = 1000

max_candidates = 20

target_crs = "EPSG:3979"

# ------------------------------------------------------------
# READ BASIN
# ------------------------------------------------------------

basin = gpd.read_file(
    basin_file,
    layer="hydrobasins_level5_buffered_30km__original_basins"
)

basin = basin.to_crs(target_crs)

print(f"Loaded {len(basin)} basin polygons")

# use first polygon only
basin_geometry = basin.geometry.iloc[0]

# ------------------------------------------------------------
# READ MANUAL POINT
# ------------------------------------------------------------

manual_points = gpd.read_file(pour_file)

manual_points = manual_points.to_crs(target_crs)

# ------------------------------------------------------------
# READ RASTERS
# ------------------------------------------------------------

with rasterio.open(accum_file) as accum_src, \
     rasterio.open(stream_file) as stream_src:

    if accum_src.shape != stream_src.shape:
        raise ValueError("Raster dimensions do not match")

    if accum_src.transform != stream_src.transform:
        raise ValueError("Raster transforms do not match")

    transform = accum_src.transform

    accum_data = accum_src.read(1, masked=True)

    stream_data = stream_src.read(1, masked=True)

# ------------------------------------------------------------
# PREP MASKS
# ------------------------------------------------------------

accum_values = accum_data.astype("float64").filled(np.nan)

stream_values = stream_data.filled(0)

accum_valid = (
    ~np.ma.getmaskarray(accum_data)
    & np.isfinite(accum_values)
)

stream_valid = (
    ~np.ma.getmaskarray(stream_data)
)

search_geometry = basin_geometry.boundary.buffer(
    boundary_tolerance
)

boundary_mask = geometry_mask(
    [search_geometry],
    out_shape=accum_data.shape,
    transform=transform,
    invert=True,
    all_touched=True
)

candidate_mask = (
    boundary_mask
    & accum_valid
    & stream_valid
    & (stream_values > 0)
)

rows, cols = np.where(candidate_mask)

print(f"Candidate stream cells found: {len(rows):,}")

if len(rows) == 0:
    raise RuntimeError(
        "No candidate outlet cells found."
    )

# ------------------------------------------------------------
# SORT BY ACCUMULATION
# ------------------------------------------------------------

values = accum_values[rows, cols]

sort_order = np.argsort(values)[::-1]

rows = rows[sort_order]

cols = cols[sort_order]

cell_area_km2 = 30 * 30 / 1_000_000

# ------------------------------------------------------------
# RETAIN SPATIALLY SEPARATED POINTS
# ------------------------------------------------------------

selected_locations = []

records = []

for row, col in zip(rows, cols):

    x, y = rasterio.transform.xy(
        transform,
        row,
        col,
        offset="center"
    )

    candidate_point = Point(x, y)

    if any(
        candidate_point.distance(existing)
        < candidate_spacing
        for existing in selected_locations
    ):
        continue

    selected_locations.append(candidate_point)

    accumulation = accum_values[row, col]

    manual_distance = (
        manual_points.geometry
        .distance(candidate_point)
        .min()
    )

    records.append({

        "rank": len(records) + 1,

        "acc_cells": int(accumulation),

        "area_km2": round(
            accumulation * cell_area_km2,
            2
        ),

        "manual_dist_m": round(
            manual_distance,
            1
        ),

        "row": int(row),

        "col": int(col),

        "geometry": candidate_point

    })

    if len(records) >= max_candidates:
        break

# ------------------------------------------------------------
# OUTPUT
# ------------------------------------------------------------

candidate_gdf = gpd.GeoDataFrame(
    records,
    geometry="geometry",
    crs=target_crs
)

if output_file.exists():
    output_file.unlink()

candidate_gdf.to_file(
    output_file,
    layer="candidate_outlets",
    driver="GPKG"
)

manual_points.to_file(
    output_file,
    layer="manual_outlets",
    driver="GPKG",
    mode="a"
)

print(candidate_gdf[
    ["rank", "acc_cells", "area_km2", "manual_dist_m"]
])

print(f"\nSaved: {output_file}")
