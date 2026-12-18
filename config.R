# Input locations relative to a project data root. Set CMAQ_DEFRA_ROOT on HX1,
# or clone at PROJECT_ROOT/cmaq_proj_2030/postproc/s05.dashboard.
# No private absolute paths or credentials belong in this repository.
project_root <- Sys.getenv("CMAQ_DEFRA_ROOT", unset="")
if(!nzchar(project_root)) project_root <- normalizePath(file.path(dashboard_root,"..","..",".."),mustWork=FALSE)
p <- function(...) file.path(project_root,...)
projection_config <- list(
  baseline_year = 2025L,
  years = c(2030L, 2035L, 2040L),
  domains = c("uk10", "uk2"),
  baseline_total = p("cmaq","postproc","s04.raster","s02.raster","out_2025"),
  projection_total = p("cmaq_proj_2030","postproc","s03.raster","s02.raster","out_{year}"),
  projection_isam = p("cmaq_proj_2030","postproc","s04.raster_isam","s02.raster","out_{year}"),
  emep_baseline_input = p("emission","emep","{year}","s03.rearrange","emission_{year}_dashboard.txt"),
  emep_input = p("emission","emep","projection","s02.rearrange","emission_{year}.txt"),
  emep_columns = c("pollutant","sector","country","lon","lat","emission_tonne"),
  emep_total_codes = c("ALL_SECTORS","ALL","TOTAL"),
  # FALSE matches the compliance preparation: omit missing emission records, report counts.
  # Only change to TRUE if the data owner confirms that a blank field means zero.
  emep_blank_as_zero = FALSE,
  naei_baseline_area = p("emission","naei_area","s01.area_defra","s02.project","out_{year}"),
  naei_area = p("emission","naei_projections","s01.project_rearrange","{year}"),
  naei_point = p("emission","naei_point_projection","s01.project","point_ems_all_meta_large_small_with_snapid_2025_2030_2035_2040_projected.csv"),
  naei_point_factors = p("emission","naei_point_projection","s01.project","point_source_projection_factors_2030_2035_2040.csv"),
  uk_country_shp = p("gis_new","uk_gis","uk_by_conuntry.shp"),
  country_field = "NAME",
  point_epsg = 27700L,
  percentage_baseline_min = 0,
  max_preview_cells = 250000L,
  strict = FALSE
)
