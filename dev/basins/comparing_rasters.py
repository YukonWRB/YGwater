import rasterio
import numpy as np
import matplotlib.pyplot as plt
from pathlib import Path


import os
project_dir = Path(os.environ["BASINS_PROJECT_DIR"])
tile_dir = project_dir / "code" / "basin_tiles" / "dem_tiles"
basin_success = (project_dir / "dtm_2.tif")
basin_fail = (tile_dir / "hb5_8050227070_dem.tif")

with rasterio.open(basin_success) as src:
    arr = src.read(1)

    print("Width:", src.width)
    print("Height:", src.height)
    print("Cells:", src.width * src.height)
    print("NoData:", src.nodata)

    print(
        "NoData fraction:",
        np.count_nonzero(arr == src.nodata) / arr.size
    )

    print("Min:", np.nanmin(arr[arr != src.nodata]))
    print("Max:", np.nanmax(arr[arr != src.nodata]))

with rasterio.open(basin_fail) as src:
    arr = src.read(1)

    print("Width:", src.width)
    print("Height:", src.height)
    print("Cells:", src.width * src.height)
    print("NoData:", src.nodata)

    print(
        "NoData fraction:",
        np.count_nonzero(arr == src.nodata) / arr.size
    )

    print("Min:", np.nanmin(arr[arr != src.nodata]))
    print("Max:", np.nanmax(arr[arr != src.nodata]))

with rasterio.open(basin_fail) as src:

    arr = src.read(1)

    arr = arr[arr != src.nodata]

    print(np.percentile(
        arr,
        [0, 1, 5, 25, 50, 75, 95, 99, 100]
    ))

with rasterio.open(basin_success) as src:

    arr = src.read(1)

    plt.figure(figsize=(8,8))
    plt.imshow(arr != src.nodata, cmap="gray")
    plt.title(tile.name)
    plt.show()

with rasterio.open(basin_fail) as src:

    arr = src.read(1)

    plt.figure(figsize=(8,8))
    plt.imshow(arr != src.nodata, cmap="gray")
    plt.title(tile.name)
    plt.show()