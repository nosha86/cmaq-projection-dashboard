# CMAQ projection dashboard (R Shiny)

Air quality and emissions projections for DEFRA's 2030, 2035 and 2040 scenario years, with a 2025 concentration baseline. This repository follows the compliance dashboard's workflow: run R preparation on HX1, generate each application's `processed_data/`, test with R Shiny, then deploy the individual apps with `rsconnect`. It does not contain model evaluation, measurements or performance statistics.

## What is included

| Application directory | Purpose |
|---|---|
| `shinyapp_cmaq_maps_projection` | UK10 and UK2 total concentration, ISAM source contribution, absolute change and percentage change against the matching 2025 grid. |
| `shinyapp_emep_emissions_projection` | EMEP annual emissions by country, pollutant, GNFR sector and year, with a fixed 2025 reference. |
| `shinyapp_naei_emission_maps_projection` | NAEI area and point emissions with actual 2025 references, SNAP sectors and subsectors, country totals, projection factors and year comparisons. |
| `shinyapp_main_projection` | Portal with links to the three deployed Shiny applications. |

Each map page uses a common colour scale across available years, comparable side-by-side maps and synchronized pan/zoom. Missing layers are identified, not replaced by zero. All calculations use the source grid or annual emissions values, not the Web Mercator display image.

```text
cmaq-projection-dashboard/
  config.R
  s03.prepare/
    common.R
    prepare_cmaq_maps_projection.R
    prepare_emep_emissions_projection.R
    prepare_naei_emission_maps_projection.R
  shinyapp_cmaq_maps_projection/
    app.R
    app_helpers.R
    deploy.R
    processed_data/           # generated locally
  shinyapp_emep_emissions_projection/
    app.R
    app_helpers.R
    deploy.R
    processed_data/           # generated locally
  shinyapp_naei_emission_maps_projection/
    app.R
    app_helpers.R
    deploy.R
    processed_data/           # generated locally
  shinyapp_main_projection/
    app.R
    deploy.R
  shared/app_helpers.R        # canonical shared helper, copied into each app
  tests/test_projection.R
  prepare.sh
  prepare.csh
  run_local.sh
  deploy.sh
  deploy.csh
  setup_shinyapps.R
  check_packages.R
```

## 1. Clone onto HX1

Use your own shared DEFRA project data directory. The variable below is a placeholder, not a literal path. No private absolute HX1 paths are committed.

```bash
export CMAQ_DEFRA_ROOT=/path/to/your/defra
cd "$CMAQ_DEFRA_ROOT/cmaq_proj_2030/postproc"
git clone https://github.com/nosha86/cmaq-projection-dashboard.git s05.dashboard
cd s05.dashboard
```

If cloned in this location, the default project root is three directories above the repository; exporting `CMAQ_DEFRA_ROOT` explicitly is still recommended. If the repo already exists locally, use `git pull --ff-only` instead of cloning again. Authenticate to a private GitHub repo with your own configured SSH key or GitHub token. Never put a token in the clone URL, shell script or Git repository.

## 2. Activate the existing R environment

Use the same R environment as the spatial compliance dashboards.

```bash
conda activate Rnew
which Rscript
Rscript check_packages.R
```

Required packages: shiny, leaflet, terra, jsonlite, RColorBrewer, data.table, DT, htmlwidgets, htmltools, magrittr and rsconnect. If a package is unavailable, install it into an appropriate writable R library, or create a separate conda environment rather than changing the working compliance environment without checking dependencies:

```bash
conda create -n Rprojection -c conda-forge r-base r-shiny r-leaflet r-terra r-jsonlite r-rcolorbrewer r-data.table r-dt r-htmlwidgets r-htmltools r-magrittr r-rsconnect
conda activate Rprojection
Rscript check_packages.R
```

Use a compute or interactive node for heavy raster and EMEP preparation, according to HX1's local usage rules. Ensure your project has enough scratch and persistent disk space for three years of data plus staging. The same environment must be active when running the preparation, app and deployment scripts.

## 3. Confirm the data paths

The default `config.R` expects this layout relative to `CMAQ_DEFRA_ROOT`:

| Input | Relative path |
|---|---|
| 2025 total maps | `cmaq/postproc/s04.raster/s02.raster/out_2025/` |
| Projection total maps | `cmaq_proj_2030/postproc/s03.raster/s02.raster/out_{year}/` |
| Projection ISAM maps | `cmaq_proj_2030/postproc/s04.raster_isam/s02.raster/out_{year}/` |
| EMEP 2025 reference | `emission/emep/2025/s03.rearrange/emission_2025_dashboard.txt` |
| EMEP projections | `emission/emep/projection/s02.rearrange/emission_{year}.txt` |
| NAEI 2025 area reference | `emission/naei_area/s01.area_defra/s02.project/out_2025/` |
| NAEI projection area | `emission/naei_projections/s01.project_rearrange/{year}/` |
| NAEI points | `emission/naei_point_projection/s01.project/point_ems_all_meta_large_small_with_snapid_2025_2030_2035_2040_projected.csv` |
| NAEI point factors | `emission/naei_point_projection/s01.project/point_source_projection_factors_2030_2035_2040.csv` |
| Optional UK country polygons | `gis_new/uk_gis/uk_by_conuntry.shp` (NAME field) |

Total files follow `defra_no2_cmaq_uk10_2030.tif`; ISAM files follow `defra_no2_PNT_sa_uk2_2030.tif`. Both domain codes are discovered. NAEI area files follow the original compliance convention `a07_nox_2030.tif` or `subsector_species_YYYY.tif`, directly under each annual directory. The preparation records unexpected or unreadable layers; review the log before deploying. If your actual NAEI names are different, update the parser or correct the filenames first. EMEP is a headerless whitespace-separated file with columns pollutant, sector, country, longitude, latitude and annual emission in tonnes. A missing final emission field is accepted; by default the blank record contributes no numeric value (excluded, not set to zero) and the omitted record is counted in QC. The point CSV is expected to contain `short_poll_name`, `snapid`, `Easting`, `Northing` and the projected `EmsToUse_YYYY` columns.

You can make a private copy of `config.R` as `config.local.R` and use `export CMAQ_PROJ_CONFIG="$PWD/config.local.R"` to change paths or options without committing private details. `CMAQ_PROJ_OUTPUT_ROOT` optionally redirects all app-specific prepared-data directories (for tests or staging only; apps normally read their own local processed_data).

## 4. Prepare the data

From the repository root:

```bash
bash prepare.sh all
```

Or prepare the apps separately:

```bash
bash prepare.sh cmaq
bash prepare.sh emep
bash prepare.sh naei
```

These commands are equivalent to running the three `Rscript s03.prepare/prepare_*_projection.R` files individually. The `prepare.csh` wrapper is also available.

The scripts create complete staging directories before replacing each application's prepared data. Run preparation when users are not actively using the local apps, then restart the apps. If a fatal error occurs before publication, the previous prepared directory remains intact. Missing planned years are normal; malformed files and mismatched grids appear in `quality.csv`. Set `strict=TRUE` in the local config if you want any QC error to prevent publication.

Check the output and storage:

```bash
du -sh shinyapp_*/processed_data
head -n 5 shinyapp_cmaq_maps_projection/processed_data/index.csv
cat shinyapp_cmaq_maps_projection/processed_data/quality.csv
cat shinyapp_emep_emissions_projection/processed_data/quality.csv
cat shinyapp_naei_emission_maps_projection/processed_data/quality.csv
```

For 2040, neither placeholder rasters nor code changes are required. Its year label is already available. When maps arrive in the matching `out_2040` directories, rerun `bash prepare.sh cmaq`, inspect the index and QC messages, restart the local app or redeploy the existing CMAQ app name. EMEP and NAEI years are independent, so they may show 2040 emissions before CMAQ maps are ready.

## 5. Test the Shiny apps on HX1

First run the synthetic preparation test (no real source files needed):

```bash
Rscript tests/test_projection.R
```

Then run an app on a cluster node where interactive Shiny is permitted. Use separate terminals for separate apps.

```bash
bash run_local.sh cmaq 3838
bash run_local.sh emep 3839
bash run_local.sh naei 3840
```

Each listens only on 127.0.0.1 for safety. Use your authorised HX1 SSH access and site-defined connection method to forward a local port to the actual host running R. For example, **if** the app is running on the SSH endpoint itself, from your laptop:

```bash
ssh -N -L 3838:127.0.0.1:3838 YOUR_USER@YOUR_HX1_HOST
```

Open `http://127.0.0.1:3838` in your laptop browser. For an allocated compute node, use the site-approved SSH jump or port forwarding method rather than binding the app to a public network interface. Change the port if already taken. Use Ctrl+C in the Shiny terminal to stop the app. The main portal links to the deployed apps, so for local testing use each local port directly. Make sure the same year selections, coordinate queries, units and source types agree with your raw input.

## 6. Deploy to shinyapps.io from HX1

The deployment approach matches the separate R Shiny apps in the compliance workflow. You need permission to deploy to your account, a working rsconnect registration, a supported hosting plan, and authorisation to send the projected datasets to that service. The private GitHub setting does not make a Shiny deployment private. Set access restrictions in the hosting account before sharing sensitive project results.

Check existing account configuration:

```bash
Rscript -e 'rsconnect::accounts()'
```

If already configured, just choose the account:

```bash
export SHINYAPPS_ACCOUNT=YOUR_ACCOUNT_NAME
```

If not configured, create a new token and secret in your shinyapps.io account settings. Enter them in the local shell without placing them in shell history:

```bash
export SHINYAPPS_ACCOUNT=YOUR_ACCOUNT_NAME
read -rsp "Shinyapps token: " SHINYAPPS_TOKEN; echo
read -rsp "Shinyapps secret: " SHINYAPPS_SECRET; echo
export SHINYAPPS_TOKEN SHINYAPPS_SECRET
Rscript setup_shinyapps.R
unset SHINYAPPS_TOKEN SHINYAPPS_SECRET
```

Do not paste these credentials into any GitHub file. The rsconnect registration stays on HX1. To deploy all three data apps and then the portal:

```bash
bash deploy.sh all
```

Or, after testing each:

```bash
bash deploy.sh cmaq
bash deploy.sh emep
bash deploy.sh naei
bash deploy.sh main
```

You can also `cd shinyapp_cmaq_maps_projection && Rscript deploy.R`. The `deploy.csh` wrapper uses the same scripts. Applications have the names `cmaq_maps_projection`, `emep_emissions_projection`, `naei_emission_maps_projection` and `cmaq_projection_dashboard`. The portal links to sibling applications in the same account. The deployed application URLs are printed by rsconnect; check them and the hosting access settings before distribution. The script uses an explicit file list and will not upload raw datasets, local credentials or the project config.

Important: NAEI original GeoTIFFs can be very large. The full default bundle contains exact native rasters and preview rasters. Compare its size, projected runtime memory and the number of files against your hosting account limits before deployment. If the full bundle is too large, use a preview-only NAEI deployment:

```bash
CMAQ_NAEI_DEPLOY_PREVIEWS_ONLY=1 bash deploy.sh naei
```

This includes the downsampled display maps, annual point-source maps and precomputed exact native-grid totals. Native area maps and exact native-cell coordinate queries are explicitly unavailable on that deployed instance; the local HX1 app still has them. If the preview bundle is still too large, use an approved institutional Shiny host or a hosting plan that can accommodate it. Neither script promises that a hosting plan will accept the bundle. Avoid forcing larger upload limits without checking hosting rules.

## Scientific definitions and outputs

### CMAQ

`index.csv` and `index.json` list each total, SA and difference layer. `*_original.tif` keeps native CRS and cell values. `*_meta.json` contains layer metadata. `summary_totals.csv` holds grid statistics (the sum field is not a meaningful mass or exposure estimate for concentrations). The app reports native grid means, range, 95th percentile and cell coverage, plus selected-coordinate values. The 2025 grid is matched by pollutant and domain. Differences are calculated before reprojection:

Absolute = future concentration − 2025 concentration.

Percentage = 100 × (future − 2025) / 2025, only where both are finite and 2025 exceeds the configured minimum (zero by default). No resampling is applied to mismatched model grids; the difference is omitted and logged. Missing data remains missing. A positive difference is red, a negative difference blue, with symmetric common colour breaks. ISAM is displayed as supplied, not rescaled to make the tags sum to totals. BCO = boundary conditions; PNT = point; S7 = SNAP 7 road transport; SEA = sea salt; OTH = other. ISAM NO is included even when no matching total NO map exists.

Concentration units are inherited from the original compliance map configuration: µg/m³ for NO2, NO, NOx, PM10, PM2.5, O3, SO2, CO and benzene; ng/m³ for As, Cd, Ni, Pb and BaP. These are labels, not conversions. Check source metadata for the exact CO units and O3 metric before scientific interpretation. Each domain is compared only against its own baseline. Default map scales use the largest per-year 98th percentile of absolute cell values for the selection; a full-range or manual option is available. Saturation affects display only.

### EMEP

`map_totals.csv`, `country_sector_totals.csv`, `country_pollutant_totals.csv`, `summary_table.csv` and `country_points.csv` contain aggregated annual emissions. Each country's location is the centre of its unique grid coordinates across available years. These maps show country totals, not grid cells. ALL_SECTORS is calculated from individual sectors where present and uses a provided aggregate only when no constituents exist. Annual emissions are tonnes, as in compliance. If an explicit aggregate sector appears, it is not counted a second time. The real 2025 compliance EMEP file is required as the fixed reference. The EMEP app displays 2025 alongside 2030, 2035 and 2040, and optionally maps absolute and percentage changes against 2025. The independent emissions table always includes the reference column, with optional change columns. A missing reference record is not replaced by the first available projection, and a zero or negative reference has no percentage change. For combined-country rows, changes are reported only if the country code coverage matches the reference. Country, pollutant and sector code coverage differences are recorded in quality.csv; no aliases are guessed. Both NAEI area and point emissions now use the actual 2025 reference.

### NAEI

`index.csv`, `index.json`, original TIFFs, Web Mercator (EPSG:3857) display previews and layer metadata follow the existing preparation approach. The preview averages neighbouring cells (when needed), then reprojects directly to EPSG:3857 with nearest neighbour for display only; exact statistics and coordinate queries use native TIFFs. Native totals sum supplied annual per-cell values without another scaling or density-to-mass conversion. Check the actual raster metadata and units before interpretation. The sector-specific area totals are in `summary_totals.csv`; `all_main_totals.csv` computes total a01–a11 only when all 11 layers are available. Never sum main sectors alongside overlapping subsectors. Country totals use cell-centre assignment to country polygons. Cells outside polygons are not assigned. `scaling_factors.csv` is a descriptive ratio of area totals to the actual 2025 reference, not a second projection factor. It also reports absolute and percentage change. The 2025 area maps use the actual reference TIFFs; point emissions use the existing EmsToUse_2025 column. Both map tabs and independent emissions tables compare all available years against 2025. Cell-level changes require matching native grids. Annual totals use the original annual rasters. No extra area-difference GeoTIFF copies are generated.

`point_sources.csv` contains locations grouped by species, year, SNAP and location. `point_totals.csv` retains total emissions (including rows without usable coordinates), mapped and unmapped emissions, and record counts. The annual `EmsToUse_YYYY` columns are already projected; do not multiply by the separate factors again. Coordinates are transformed from British National Grid (EPSG:27700). `point_factors.csv` retains the source/activity identifiers, factor status, species and factor for each year. Factor rows are for inspection, not mapped emissions.

NAEI units follow compliance: tonnes for NOx, VOC, PM10, PM2.5, CO, SO2 and NH3; kg for As, BaP, benzene, Cd, Ni and Pb. Unknown species retain source-unit labels.

## Maintenance

After adding 2040, normally only re-run preparation and deploy the changed app. Do not commit large generated `processed_data/` or raw GeoTIFFs. Git tracks source code only; deployment carries the prepared data separately.

When modifying shared helpers, copy `shared/app_helpers.R` to the three data app folders so each remains deployable standalone. Test the actual data on HX1; this repository includes synthetic preparation checks but cannot establish that the cluster's data paths, raster CRS, exact emissions naming, data sizes or hosting settings are correct without running there.

## Dashboard interface update

The portal now uses absolute URLs under the deployment account's domain. For this deployment the default is `https://erg-modelling.shinyapps.io/`, with each data app at its own top-level path. No app is nested under the portal. To configure another hosting account, set `CMAQ_PROJECTION_APP_BASE` in the main application's runtime environment (or change the default in its app.R).

All Leaflet maps start with OpenStreetMap street tiles and offer Esri street, satellite, topographic and grey backgrounds. Carto is not used, avoiding the Carto API-key screen. Google Maps itself is not included because its official map tiles require an API key and session authentication. Switching background tiles preserves the map view and scientific raster layer.

Click any CMAQ or NAEI area map, or use its longitude/latitude query controls. A popup on the clicked map and a comparison table give the original native-grid value at the same coordinates for every applicable year, including years whose maps are not displayed. The same location is marked on the other visible maps. Missing files, cells outside the grid and NoData are reported as unavailable, not zero. The NAEI area app must be deployed with the original TIFFs for exact cell queries; preview-only deployments explicitly report that the native raster is unavailable.

On the NAEI point-source maps, click a marker to compare annual point-source emissions at that exact source coordinate for all years. Clicking a location without a source record reports this explicitly. EMEP markers continue to represent country totals, consistent with the compliance workflow; click a country marker to show its annual totals in the popup and the country comparison table.

Both emissions apps have an independent **Emissions table** tab. Select one species/sector or all, with years displayed as columns and downloadable CSVs. In NAEI the area table includes unavailable rows for attempted but failed area rasters recorded in quality.csv; those values remain blank and are not converted to zero. Area, country, all-main-sector and point-source tables are separate; overlapping main SNAP, subsector and aggregate rows must not be added together. The EMEP table supports individual country rows or an explicit combined-country view. CMAQ **Statistics** has its own domain, map type, pollutant, ISAM sector, year and chart-statistic controls, independent of the map tab. Statistics for different species or units are not averaged together.

### Update an existing HX1 checkout

From the existing dashboard repository (do not clone again):

```bash
git pull --ff-only
conda activate Rnew
Rscript check_packages.R
export SHINYAPPS_ACCOUNT=erg-modelling
bash deploy.sh all
```

The interface changes use the existing prepared datasets; re-preparation is not required. For exact NAEI area-cell queries, do not use the preview-only deployment option:

```bash
unset CMAQ_NAEI_DEPLOY_PREVIEWS_ONLY
bash deploy.sh naei
```

Check that the full NAEI bundle fits the hosting plan. If it does not, keeping a preview-only deployment means that exact cell-level area queries are unavailable on that hosted app; the full local HX1 app can still perform them.

After deployment, refresh the portal and all data apps. Verify a street/satellite basemap toggle, a clicked location on more than one year, independent emissions-table selectors and independent CMAQ statistics selectors. The update does not modify the current prepared raster values or invent data for missing years.


### EMEP: add the actual 2025 reference

The reference file is `emission/emep/2025/s03.rearrange/emission_2025_dashboard.txt`, relative to the configured project root, and uses the compliance six-column format. The EMEP preparation reads it directly, not from generated or substituted data. If the required reference file cannot be read, preparation stops without replacing the previous prepared dataset. Future years can still be added when their files become available.

After pulling the update on HX1, regenerate and redeploy EMEP only:

```bash
git pull --ff-only
conda activate Rnew
bash prepare.sh emep
cat shinyapp_emep_emissions_projection/processed_data/years.csv
cat shinyapp_emep_emissions_projection/processed_data/quality.csv
bash deploy.sh emep
```

If using a private `CMAQ_PROJ_CONFIG` override, add the new `emep_baseline_input` field pointing to the real 2025 file. The other prepared data apps and portal need not be redeployed for an EMEP-only update. Use the annual-emissions map mode for the reference and projection years side by side, or select absolute/percentage change modes to compare future years against 2025. A country with no matching baseline code is unavailable in a difference map. No missing emissions are set to zero. The independent emissions table and country popups report the same fixed reference.

### EMEP blank-field correction and 2025 NAEI area reference

Some compliance reference rows end after latitude with a blank emission field. Following the original compliance workflow, the reader accepts five-field rows, treats the final emission as missing, and excludes that record from sums. It still validates the pollutant, sector, country, latitude and longitude; unexpected nonnumeric nonblank emissions are errors. Real numerical zeroes are retained. This avoids dropping the entire 2025 dataset because of blank records. The `metadata.csv`, `blank_emission_records.csv`, and `quality.csv` files report the read/used records and omitted counts; the EMEP Data availability tab exposes those summaries and a download. Known-record totals may be incomplete, and the app displays a warning. `emep_blank_as_zero=FALSE` is the default and should remain false for this project.

The actual 2025 NAEI area reference is in `emission/naei_area/s01.area_defra/s02.project/out_2025/`, using `sector_species_2025.tif` names. It is required, with no second projection or conversion. The area and point maps now show 2025 and all scenario years. Their location comparisons, whole-grid and point totals, independent wide emissions tables, and descriptive area ratios use 2025 as the fixed reference. A missing baseline value remains unavailable; a non-positive baseline suppresses percentage change. Cell-level difference values are available only when the projected and reference native grids match. Maps themselves show the original annual emissions, without additional difference rasters. If the reference directory is absent or contains no readable 2025 layers, preparation stops before replacing the old prepared data.

**HX1 update:** Back up local tracked edits before pulling if needed. After inspecting `git status --short`, use `git stash push -m "Before emissions baseline update"` only when there are local tracked changes that should be saved. Do not indiscriminately pop the stash over the new code. Reapply necessary local settings selectively; the repository's new config fields are required.

```bash
git pull --ff-only
conda activate Rnew
bash prepare.sh emep
cat shinyapp_emep_emissions_projection/processed_data/metadata.csv
cat shinyapp_emep_emissions_projection/processed_data/quality.csv
bash prepare.sh naei
cat shinyapp_naei_emission_maps_projection/processed_data/years.csv
cat shinyapp_naei_emission_maps_projection/processed_data/quality.csv
bash deploy.sh emep
unset CMAQ_NAEI_DEPLOY_PREVIEWS_ONLY
bash deploy.sh naei
```

For a private config override, also add the new `naei_baseline_area` path and keep `emep_blank_as_zero=FALSE`. These commands regenerate only the two emissions datasets. Exact NAEI area location queries require the full deployment and enough hosting capacity, especially now that it includes 2025 native rasters.


## Raster overlay alignment on the basemap

The geographic map and its raster image must use the same Web Mercator grid (EPSG:3857). Leaflet's automatic raster reprojection can calculate image bounds from the four native-grid corners before warping. For curved projected grid edges (such as CMAQ Lambert conformal conic or NAEI British National Grid), the actual warped raster extent can differ. This can shift or stretch the visual overlay relative to an otherwise correct coordinate query.

The shared map helper now warps the raster first with nearest-neighbour resampling and then calls `addRasterImage(..., project=FALSE)` on the projected SpatRaster. Leaflet derives the image bounds from that raster's actual extent. The native raster CRS, values, difference calculations, statistics and click queries remain unchanged. The map does not need a manual longitude/latitude offset. CMAQ uses its existing native TIFFs; re-preparation of CMAQ data is not required for this correction. NAEI preparation now saves direct EPSG:3857 previews (`*_mercator.tif`) instead of the previous intermediate WGS84 rasters. Existing indexed WGS84 previews also work with the revised placement helper, but regenerating them from native inputs avoids a second resampling.

After updating the source on HX1, test the corrected Leaflet bounds against the actual prepared CMAQ rasters before redeployment:

```bash
Rscript tests/check_overlay_alignment.R
bash deploy.sh cmaq
```

The diagnostic selects one prepared total raster per available domain. It prints the maximum difference between the old transformed-corner bounds and the correctly warped extent, and verifies that Leaflet's new serialized image bounds match the actual EPSG:3857 extent to within 0.1 m. To test a specific existing TIFF or several TIFFs, supply their paths as command-line arguments. The diagnostic uses real rasters, does not alter them, and does not generate dashboard data.

To update the NAEI area previews and deploy the emissions app:

```bash
bash prepare.sh naei
unset CMAQ_NAEI_DEPLOY_PREVIEWS_ONLY
bash deploy.sh naei
```

Display rasters are still resampled images: thin cell boundaries can differ from the native grid by a fraction of a displayed pixel, and the coarser NAEI preview can average multiple native cells. Click values always come from the unmodified original TIFF when included in the deployment. The EMEP country maps and point-emission markers do not use raster image overlays and do not require redeployment for this fix.


## ISAM source integrity and repeated sector maps

A correctly named ISAM TIFF can still contain another sector's data. The dashboard now checks original and prepared native rasters cell by cell, including the finite-cell mask and grid geometry. Each year/domain/pollutant/sector key must map to its own expected source and prepared file; ambiguous keys are excluded. Duplicate **nonzero** entire rasters across different sectors are treated as unverified, not silently presented as valid. All genuinely zero sectors remain valid even if several zero arrays are identical. An exact nonzero match to a matching total concentration raster is separately flagged for inspection; it is not by itself proof of an error.

The source and prepared checks are recorded in `shinyapp_cmaq_maps_projection/processed_data/isam_audit.csv`, including the source filename, minimum/mean/maximum, duplicate tags, total match and exact source-to-prepared status. The app withholds failed ISAM maps, click values, native plots and statistics, and shows a reason. Other valid layers remain available. There is no copying of a first tag, arbitrary division of a total, or invented contribution. The map heading and popup identify the actual selected tag; the all-sector location table includes the sector code and source file.

To diagnose the existing dataset before changing it, pull the updated code and run the following on HX1, with the same configured input root and output root used for preparation:

```bash
Rscript tests/check_isam_inputs.R no2 uk10 2030
```

Without the three filters, the diagnostic checks all available domains, pollutants and projection years:

```bash
Rscript tests/check_isam_inputs.R
```

The diagnostic is read-only and returns exit status 2 when an affected sector fails verification. If the `source_duplicate_with` column is populated, the original sector-specific GeoTIFFs already repeat a nonzero array. Go back to the ISAM combine/raster-export process and regenerate the affected sector TIFFs from their correct tagged variables. The dashboard cannot reconstruct missing sector information from a duplicated array. If source arrays are distinct but `prepared_check` reports a mismatch, the local prepared bundle is stale or incorrect; rebuild it and recheck. No reprocessing of emissions is needed.

```bash
bash prepare.sh cmaq
Rscript tests/check_isam_inputs.R
cat shinyapp_cmaq_maps_projection/processed_data/isam_audit.csv
bash deploy.sh cmaq
```

Rebuild before deploying the revised app, as earlier prepared bundles lack the source audit. The default non-strict preparation still publishes valid totals and valid sectors, while withholding suspect layers with an explicit status. Strict preparation (`strict=TRUE`) retains the previous bundle if there are errors. Never interpret blocked sectors as zero or use their values in source attribution.
