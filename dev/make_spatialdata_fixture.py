# =============================================================================
# Makes the small MADE-UP SpatialData test file (#20) from the made-up test
# files in tests/testthat/fixtures/ (image.png, rois.geojson, features.csv).
# Nothing here comes from real data.
#
# spatialdataR (R) can read SpatialData but not write it, so this script uses
# Python's spatialdata package. Python is needed only to make this test file,
# never by the app.
#
# Run from the package folder:
#   uv run --with spatialdata --with pillow python dev/make_spatialdata_fixture.py [out_dir]
# Makes <out_dir>/spatialdata.zarr.zip (default out_dir:
# tests/testthat/fixtures): the .zarr folder zipped, as the app will take it.
#
# What is in it:
# - image "image": a 3-level image (800, 400, 200 px), made from image.png
#   (200 px) enlarged 4x with the nearest pixel; spatialdata makes the
#   smaller levels. Transform to "global": Scale(5), as 800 px are the
#   4,000 px of the made-up full-resolution image.
# - shapes "rois": the 6 polygons of rois.geojson (roi_3 with its hole), in
#   full-resolution pixels; the ROI ID is the index. Transform: Identity.
# - table "table": features.csv, ROIs as rows. Number columns are the matrix
#   (X), "Grade" is a column of obs. It annotates "rois" (region), matched by
#   obs "roi_id" (instance key). roi_7 has no shape and roi_6 has no row, as
#   in the CSV and GeoJSON.
# The coordinate system "global" is in full-resolution pixels. The pixel
# size (0.225 um) is not stored: SpatialData has no standard place for it.
# =============================================================================

import shutil
import sys
import tempfile
from pathlib import Path

import anndata as ad
import geopandas as gpd
import numpy as np
import pandas as pd
from PIL import Image

from spatialdata import SpatialData
from spatialdata.models import Image2DModel, ShapesModel, TableModel
from spatialdata.transformations import Identity, Scale

fixtures = Path("tests/testthat/fixtures")
out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else fixtures
out_dir.mkdir(parents=True, exist_ok=True)

# ---- image: 3 levels, 800 / 400 / 200 px --------------------------------------
png = Image.open(fixtures / "image.png").convert("RGB")
big = png.resize((png.width * 4, png.height * 4), Image.NEAREST)
pixels = np.asarray(big).transpose(2, 0, 1)  # c, y, x
image = Image2DModel.parse(
    pixels,
    dims=("c", "y", "x"),
    c_coords=["r", "g", "b"],
    scale_factors=[2, 2],  # not method="nearest": it keeps only the first level (spatialdata 0.9.0)
    chunks=(3, 256, 256),
    transformations={"global": Scale([5.0, 5.0], axes=("x", "y"))},
)

# ---- ROI shapes: polygons only, ROI ID as the index ---------------------------
geo = gpd.read_file(fixtures / "rois.geojson")
geo = geo.set_crs(None, allow_override=True)  # pixels, not the world map (GeoJSON implies WGS 84)
geo = geo[geo.geometry.geom_type.isin(["Polygon", "MultiPolygon"])]
geo = gpd.GeoDataFrame({"geometry": geo.geometry.values}, index=pd.Index(geo["name"].values, name="roi_id"))
shapes = ShapesModel.parse(geo, transformations={"global": Identity()})

# ---- table: numbers in X, the category in obs --------------------------------
csv = pd.read_csv(fixtures / "features.csv")
numbers = ["Gls", "Gls.1", "Vim", "Actb"]
obs = pd.DataFrame(
    {
        "roi_id": csv["ROI"].astype(str).values,
        "region": pd.Categorical(["rois"] * len(csv)),
        "Grade": pd.Categorical(csv["Grade"]),
    },
    index=csv["ROI"].astype(str).values,
)
adata = ad.AnnData(
    X=csv[numbers].to_numpy(dtype="float64"),
    obs=obs,
    var=pd.DataFrame(index=numbers),
)
table = TableModel.parse(adata, region="rois", region_key="region", instance_key="roi_id")

# ---- write ---------------------------------------------------------------------
sdata = SpatialData(images={"image": image}, shapes={"rois": shapes}, tables={"table": table})
with tempfile.TemporaryDirectory() as tmp:
    sdata.write(Path(tmp) / "spatialdata.zarr")
    zip_path = shutil.make_archive(str(out_dir / "spatialdata.zarr"), "zip", root_dir=tmp, base_dir="spatialdata.zarr")
    print(sdata)  # inside: it reads the folder, which goes when the block ends
print("Wrote", zip_path)
