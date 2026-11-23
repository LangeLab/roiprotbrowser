# =============================================================================
# Makes the small MADE-UP SpatialData test files (#20) from the made-up test
# files in tests/testthat/fixtures/ (image.png, rois.geojson, features.csv).
# Nothing here comes from real data.
#
# R has no package that writes SpatialData, so this script uses Python's
# spatialdata package. Python is needed only to make these test files, never
# by the app.
#
# Run from the package folder:
#   uv run -p 3.12 --with spatialdata==0.9.0 --with pillow python dev/make_spatialdata_fixture.py [out_dir]
# Makes three zips in out_dir (default tests/testthat/fixtures), each a .zarr
# folder zipped, as the app takes it. The made-up scale is the one of the
# other test files: full-resolution image 4,000 x 4,000 px, 0.225 um per px.
#
# spatialdata.zarr.zip (zarr format 3, as spatialdata writes it today):
# - image "image": 3 levels (800, 400, 200 px), made from image.png (200 px)
#   enlarged 4x with the nearest pixel; spatialdata makes the smaller levels.
#   Transform to "global": Scale(5), as 800 px are the 4,000 px.
# - shapes "rois": the 6 polygons of rois.geojson (roi_3 with its hole), in
#   full-resolution pixels; the ROI ID ("roi_1" ...) is the index. Identity.
# - table "table": features.csv, ROIs as rows. Number columns are the matrix
#   (X), "Grade" is a category column of obs. It annotates "rois", matched by
#   obs "roi_id". roi_7 has no shape and roi_6 has no row, as in the CSV and
#   GeoJSON.
# - "global" is in full-resolution pixels; its unit is "unit", so the pixel
#   size is not known.
#
# spatialdata_v2.zarr.zip (zarr format 2, as older spatialdata wrote it):
# - image "image": 1 channel (grey: the mean of image.png's colors), 1 level,
#   200 px, Scale(20).
# - shapes "rois": the same 6 polygons, with Python's default index 0 to 5
#   (no ROI ID column in the file).
# - table "table": the same values, as a sparse matrix; obs "roi_id" holds
#   the whole numbers 0 to 4 (roi_1 to roi_5) and 99 (roi_7, no shape).
#
# spatialdata_variants.zarr.zip (zarr format 3):
# - "global" is in micrometers (the axes' unit is "micrometer"), so the pixel
#   size can be worked out.
# - image "fluo": 4 channels of 16-bit values, 1 level, the right half of the
#   image only (100 x 200 px). Transform: Scale(4.5 um), then Translation
#   (450 um in x), so it starts at x = 2,000 full-resolution px.
# - image "overview": 3 channels (RGB), 1 level, 100 x 100 px, Scale(9 um).
#   Two images, so one has to be chosen.
# - shapes "spots": circles at roi_1 to roi_5's centers, radius 150
#   full-resolution px, in full-resolution px, Scale(0.225) to "global".
# - table "table": the same values (dense), with "Grade" and a whole-number
#   column "Cells" in obs.
# =============================================================================

import json
import shutil
import sys
import tempfile
from pathlib import Path

import anndata as ad
import geopandas as gpd
import numpy as np
import pandas as pd
import scipy.sparse as sp
from PIL import Image

from spatialdata import SpatialData
from spatialdata._io.format import (
    RasterFormatV01,
    ShapesFormatV02,
    SpatialDataContainerFormatV01,
    TablesFormatV01,
)
from spatialdata.models import Image2DModel, ShapesModel, TableModel
from spatialdata.transformations import Identity, Scale, Sequence, Translation

fixtures = Path("tests/testthat/fixtures")
out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else fixtures
out_dir.mkdir(parents=True, exist_ok=True)
PIXEL_UM = 0.225


def write_zip(sdata, name, formats=None, after=None):
    """Writes sdata as <name>.zarr, zipped into out_dir; `after` edits the folder first."""
    with tempfile.TemporaryDirectory() as tmp:
        folder = Path(tmp) / f"{name}.zarr"
        sdata.write(folder, sdata_formats=formats)
        if after is not None:
            after(folder)
        zip_path = shutil.make_archive(str(out_dir / f"{name}.zarr"), "zip", root_dir=tmp, base_dir=folder.name)
        print(sdata)  # inside: it reads the folder, which goes when the block ends
    print("Wrote", zip_path)


def table_from_csv(ids, dense=True):
    """features.csv as AnnData: numbers in X, Grade in obs, matched by obs 'roi_id'."""
    csv = pd.read_csv(fixtures / "features.csv")
    numbers = ["Gls", "Gls.1", "Vim", "Actb"]
    values = csv[numbers].to_numpy(dtype="float64")
    obs = pd.DataFrame(
        {
            "roi_id": ids,
            "region": pd.Categorical(["rois"] * len(csv)),
            "Grade": pd.Categorical(csv["Grade"]),
        },
        index=csv["ROI"].astype(str).values,
    )
    adata = ad.AnnData(
        X=values if dense else sp.csr_matrix(values),
        obs=obs,
        var=pd.DataFrame(index=numbers),
    )
    return adata, csv


png = Image.open(fixtures / "image.png").convert("RGB")
geo = gpd.read_file(fixtures / "rois.geojson")
geo = geo.set_crs(None, allow_override=True)  # pixels, not the world map (GeoJSON implies WGS 84)
geo = geo[geo.geometry.geom_type.isin(["Polygon", "MultiPolygon"])]
roi_names = list(geo["name"].values)
csv_ids = pd.read_csv(fixtures / "features.csv")["ROI"].astype(str).values

# ---- spatialdata.zarr.zip ---------------------------------------------------------
big = png.resize((png.width * 4, png.height * 4), Image.NEAREST)
image = Image2DModel.parse(
    np.asarray(big).transpose(2, 0, 1),  # c, y, x
    dims=("c", "y", "x"),
    c_coords=["r", "g", "b"],
    scale_factors=[2, 2],  # not method="nearest": it keeps only the first level (spatialdata 0.9.0)
    chunks=(3, 256, 256),
    transformations={"global": Scale([5.0, 5.0], axes=("x", "y"))},
)
named = gpd.GeoDataFrame({"geometry": geo.geometry.values}, index=pd.Index(roi_names, name="roi_id"))
shapes = ShapesModel.parse(named, transformations={"global": Identity()})
adata, csv = table_from_csv(csv_ids)
table = TableModel.parse(adata, region="rois", region_key="region", instance_key="roi_id")
write_zip(SpatialData(images={"image": image}, shapes={"rois": shapes}, tables={"table": table}), "spatialdata")

# ---- spatialdata_v2.zarr.zip ------------------------------------------------------
grey = np.asarray(png).mean(axis=2).round().astype("uint8")[np.newaxis, :, :]
image_v2 = Image2DModel.parse(
    grey, dims=("c", "y", "x"), c_coords=["grey"],
    transformations={"global": Scale([20.0, 20.0], axes=("x", "y"))},
)
unnamed = gpd.GeoDataFrame({"geometry": geo.geometry.values})  # index 0 to 5
shapes_v2 = ShapesModel.parse(unnamed, transformations={"global": Identity()})
whole_ids = np.array([roi_names.index(r) if r in roi_names else 99 for r in csv_ids], dtype="int64")
adata_v2, _ = table_from_csv(whole_ids, dense=False)
table_v2 = TableModel.parse(adata_v2, region="rois", region_key="region", instance_key="roi_id")
write_zip(
    SpatialData(images={"image": image_v2}, shapes={"rois": shapes_v2}, tables={"table": table_v2}),
    "spatialdata_v2",
    formats=[SpatialDataContainerFormatV01(), RasterFormatV01(), ShapesFormatV02(), TablesFormatV01()],
)

# ---- spatialdata_variants.zarr.zip -------------------------------------------------
right = np.asarray(png)[:, 100:, :].astype("uint16") * 257  # 0-255 to 0-65535
fluo = np.stack([right[:, :, 0], right[:, :, 1], right[:, :, 2], right.mean(axis=2).astype("uint16")])
image_fluo = Image2DModel.parse(
    fluo, dims=("c", "y", "x"), c_coords=["DAPI", "CD3", "PHOX2B", "GD2"],
    transformations={"global": Sequence([
        Scale([20 * PIXEL_UM, 20 * PIXEL_UM], axes=("x", "y")),
        Translation([2000 * PIXEL_UM, 0.0], axes=("x", "y")),
    ])},
)
small = png.resize((100, 100), Image.BILINEAR)
image_overview = Image2DModel.parse(
    np.asarray(small).transpose(2, 0, 1), dims=("c", "y", "x"), c_coords=["r", "g", "b"],
    transformations={"global": Scale([40 * PIXEL_UM, 40 * PIXEL_UM], axes=("x", "y"))},
)
centers = gpd.GeoSeries(geo.geometry.values).centroid
spots = gpd.GeoDataFrame(
    {"geometry": centers.values[:5], "radius": np.full(5, 150.0)},
    index=pd.Index(roi_names[:5], name="roi_id"),
)
shapes_spots = ShapesModel.parse(spots, transformations={"global": Scale([PIXEL_UM, PIXEL_UM], axes=("x", "y"))})
adata_v, _ = table_from_csv(csv_ids)
adata_v.obs["region"] = pd.Categorical(["spots"] * adata_v.n_obs)
adata_v.obs["Cells"] = np.array([112, 40, 87, 23, 150, 9], dtype="int64")
table_v = TableModel.parse(adata_v, region="spots", region_key="region", instance_key="roi_id")


def micrometers(folder):
    """Sets the unit of "global"'s space axes to micrometer in every element's zarr.json."""
    for meta in folder.glob("*/*/zarr.json"):
        text = json.loads(meta.read_text())
        attrs = text.get("attributes", {})
        lists = [attrs.get("coordinateTransformations", [])]
        for ms in attrs.get("ome", {}).get("multiscales", []):
            lists.append(ms.get("coordinateTransformations", []))
        for transforms in lists:
            for t in transforms:
                if t.get("output", {}).get("name") == "global":
                    for axis in t["output"]["axes"]:
                        if axis.get("type") == "space":
                            axis["unit"] = "micrometer"
        meta.write_text(json.dumps(text, indent=2))
    # the root keeps a copy of all metadata (consolidated); write it again
    import zarr
    zarr.consolidate_metadata(str(folder))


write_zip(
    SpatialData(
        images={"fluo": image_fluo, "overview": image_overview},
        shapes={"spots": shapes_spots},
        tables={"table": table_v},
    ),
    "spatialdata_variants",
    after=micrometers,
)
