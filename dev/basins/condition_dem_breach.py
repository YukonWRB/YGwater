#condition

from pathlib import Path
import whitebox_workflows as wbw

wbe = wbw.WbEnvironment()

import os
project_dir = Path(os.environ["BASINS_PROJECT_DIR"])

tile_dir = project_dir / "basin_tiles_2" / "dem_tiles_2"

output_dir = project_dir / "basin_tiles_2"

breached_tiles = output_dir / "breached_tiles"

breached_tiles.mkdir(parents=True, exist_ok=True)

print("first success")

def cond_dem(dem_file):
    print(f"reading raster...{dem_file}")
    dem = wbe.read_raster(str(dem_file))
    print(f"raster {dem_file} read, breaching {dem_file} raster...")
    breached = wbe.hydrology.depressions_storage.breach_depressions_least_cost(
        dem=dem,
        max_dist=100,
        fill_deps=True,
        minimize_dist=True
    )
    print(f"{dem_file}raster breached")
    stem = dem_file.stem
    print(f"writing {dem_file} raster")
    wbe.write_raster(
        breached,
        str(breached_tiles / f"{stem}_breached.tif")
    )
    print(f"{dem_file} success!!!")
    # d8_pointer = wbe.hydrology.flow_routing.d8_pointer(
    #     dem=breached
    # )

    # flow_accum = wbe.hydrology.flow_routing.d8_flow_accum(
    #     input=d8_pointer,
    #     input_is_pointer=True,
    #     out_type="cells"
    # )
# #can I create a new folder here?
#     wbe.write_raster(
#         flow_accum,
#         str(project_dir / f"{stem}_flow_accum.tif")
#     )
# #can I create a new folder here?
#     wbe.write_raster(
#         d8_pointer,
#         str(project_dir / f"{stem}_flow_dir.tif")
#     )    

#can change this easily to hb5_
print("second success")
for dem_file in sorted(tile_dir.glob("tile_*.tif")):
    cond_dem(dem_file)
print("last success, one can only hope")


#just to take a look
# flow_file = project_dir / "dtm_1_flow_accum.tif"

# with rasterio.open(flow_file) as src:

#     data = src.read(
#         1,
#         out_shape=(1500, 1500)
#     )

#     nodata = src.nodata

# display = data.astype(float)

# display[data == nodata] = np.nan

# plt.figure(figsize=(10,10))

# plt.imshow(
#     np.log10(display),
#     cmap="Blues"
# )

# plt.colorbar()
# plt.title(flow_file.stem)

# plt.show()



