# basal_area

Estimate average basal area per hectare from terrestrial LiDAR point clouds using breast-height (DBH) slices.

The main script builds a DTM, height-normalizes the scene, extracts DBH-height slices, clusters stem returns with DBSCAN, fits circles to accepted clusters, and writes diagnostics plus a per-slice basal-area summary.

## Requirements

- R 4.x with `Rscript` available on your `PATH`
- GDAL, PROJ, and GEOS (needed by `sf`, `terra`, and `lidR`)

## Installation

### Linux

Install R and spatial system libraries. Examples:

**Arch Linux**

```bash
sudo pacman -S r gdal proj geos udunits
```

**Debian / Ubuntu**

```bash
sudo apt install r-base r-base-dev gdal-bin libgdal-dev libproj-dev libgeos-dev libudunits2-dev
```

**Fedora**

```bash
sudo dnf install R gdal gdal-devel proj proj-devel geos geos-devel udunits2 udunits2-devel
```

Install R packages manually (optional; the script can install them on first run):

```bash
Rscript -e 'install.packages(c("lidR", "terra", "sf", "data.table", "dbscan"), repos = c("r-lidar" = "https://r-lidar.r-universe.dev", CRAN = "https://cloud.r-project.org"))'
```

### Windows

1. Install [R for Windows](https://cran.r-project.org/bin/windows/base/) (4.x).
2. Add R to your `PATH`, or run commands from the R installation directory (for example `C:\Program Files\R\R-4.6.1\bin\Rscript.exe`).
3. Install [Rtools](https://cran.r-project.org/bin/windows/Rtools/) if a package build prompts for a C/C++ toolchain.
4. Install [OSGeo4W](https://trac.osgeo.org/osgeo4w/) with GDAL and PROJ if `sf` or `terra` fail to load spatial libraries.

Install R packages manually (optional; the script can install them on first run). In **Command Prompt** or **PowerShell**:

```bat
Rscript -e "install.packages(c('lidR', 'terra', 'sf', 'data.table', 'dbscan'), repos = c('r-lidar' = 'https://r-lidar.r-universe.dev', CRAN = 'https://cloud.r-project.org'))"
```

### R packages

On first run, the script installs missing packages automatically (`--install-packages=true`, the default):

- `lidR`, `terra`, `sf`, `data.table`, `dbscan`
- `RCSF` (only when using CSF-based local classification)

Packages are pulled from CRAN and the [r-lidar R-universe](https://r-lidar.r-universe.dev).

## Usage

Run from the project directory (or pass absolute paths):

```bash
Rscript basal_area_estimate.R --input=2021-09-15-052857result_cropped.las --output-dir=basal_area_outputs_cropped_dtm
```

Minimal run using the built-in default input file:

```bash
Rscript basal_area_estimate.R
```

Unclassified input (classify ground and vegetation locally):

```bash
Rscript basal_area_estimate.R --input=plot.las --classify-if-needed=true --output-dir=outputs
```

Full help:

```bash
Rscript basal_area_estimate.R --help
```

On Windows, use the same commands in Command Prompt or PowerShell (with `Rscript` on your `PATH`).

### Common options

| Option | Default | Description |
| --- | --- | --- |
| `--input` | `2021-09-15-052857result_cropped.las` | Input LAS/LAZ file |
| `--output-dir` | input directory | Directory for default output paths |
| `--dtm-method` | `lower-envelope` | `lower-envelope` or `classified-tin` |
| `--dtm-resolution` | `0.5` | DTM cell size (metres) |
| `--classify-if-needed` | `false` | Run local classifier when no ground class exists |
| `--overwrite` | `true` | Overwrite existing outputs |

### Outputs

By default, outputs are named from the input stem inside `--output-dir`:

| File | Description |
| --- | --- |
| `*_dtm.las` | DTM as a terrain point cloud |
| `*_classified.las` | Classified point cloud (if classification ran) |
| `*_normalized.las` | Height-normalized point cloud |
| `*_dbh_1.25_1.35.las` | Narrow DBH slice |
| `*_dbh_1.20_1.40.las` | Wide DBH slice |
| `*_stems.csv` | Per-cluster stem fit diagnostics |
| `*_detected_basal_areas.gpkg` | Circular polygons for accepted stems |
| `*_basal_area_summary.csv` | Ground area and basal area per hectare for each slice |

The summary CSV and console output report `basal_area_m2_per_ha` for narrow (1.25–1.35 m) and wide (1.20–1.40 m) slices.

## Other scripts

**DTM only** — generate a DTM without basal-area estimation:

```bash
Rscript generate_dtm_only.R --input=plot.las --dtm-out=plot_dtm.las
```

**DTM diagnostics** — compare classified ground vs DTM heights (expects prior pipeline outputs):

```bash
Rscript diagnose_dtm.R input.las classified.las dtm.las out_dir
```

**Standalone classification** — batch classification from a manifest:

```bash
Rscript classify_lidar_from_manifest.R --help
```

## Notes

- Input should be pre-classified (ground class 2, vegetation 3/4/5) unless you use `--classify-if-needed=true`.
- Stem detection is heuristic: DBSCAN clusters in XY at breast height, then algebraic least-squares circle fits. Results depend on point density, occlusion, and classification quality.
- Plausible DBH range defaults to 0.03–2.0 m; tune with `--min-dbh`, `--max-dbh`, and `--cluster-eps` if needed.
