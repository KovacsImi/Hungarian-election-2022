# ==============================================================================
# Fidesz_tel_bw_per_model_LISA.R
# Local Moran's I (LISA) klaszter- és szignifikancia-térképek településszinten
# (N = 3 177, 2018 FIDESZ18_A és 2022 FIDESZ_LA, 999 permutáció)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(data.table)
  library(ggplot2)
})

if (!exists("find_project_root", mode = "function")) {
  curr <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 0:6) {
    if (file.exists(file.path(curr, "codes/utils/00_spatial_helpers.R"))) {
      source(file.path(curr, "codes/utils/00_spatial_helpers.R"), encoding = "UTF-8")
      break
    }
    curr <- dirname(curr)
  }
}
PROJECT_ROOT <- find_project_root()

if (!exists("run_lisa_export_suite", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/01_lisa_mapping.R"), encoding = "UTF-8")
}

#' Településszintű Fidesz–KDNP LISA futtatása (2018 és 2022)
run_fidesz_tel_bw_per_model_lisa <- function(
    nsim = 999,
    alpha = 0.05,
    seed = 2022,
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_per_model/Telepules/LISA")
) {
  out_dirs <- init_output_dirs(out_base)

  ld18 <- load_jaras_data(file.path(PROJECT_ROOT, "shape_file_telepules/2018/telepules.shp"))
  nb18 <- spdep::read.gal(
    file.path(PROJECT_ROOT, "shape_file_telepules/2018/telepules.gal"),
    region.id = as.character(ld18$data$POLY_ID)
  )
  lw18 <- spdep::nb2listw(nb18, style = "W", zero.policy = FALSE)
  lisa18 <- run_lisa_export_suite(
    geo_sf   = ld18$geo,
    var_name = "FIDESZ18_A",
    listw    = lw18,
    out_dirs = out_dirs,
    prefix   = "Fidesz_Telepules_2018",
    label_hu = "Fidesz–KDNP települési támogatottság (2018)",
    nsim     = nsim,
    alpha    = alpha,
    seed     = seed,
    id_col   = "TELEPULES"
  )

  ld22 <- load_jaras_data(file.path(PROJECT_ROOT, "shape_file_telepules/2022/telepules.shp"))
  nb22 <- spdep::read.gal(
    file.path(PROJECT_ROOT, "shape_file_telepules/2022/telepules.gal"),
    region.id = as.character(ld22$data$POLY_ID)
  )
  lw22 <- spdep::nb2listw(nb22, style = "W", zero.policy = FALSE)
  lisa22 <- run_lisa_export_suite(
    geo_sf   = ld22$geo,
    var_name = "FIDESZ_LA",
    listw    = lw22,
    out_dirs = out_dirs,
    prefix   = "Fidesz_Telepules_2022",
    label_hu = "Fidesz–KDNP települési támogatottság (2022)",
    nsim     = nsim,
    alpha    = alpha,
    seed     = seed,
    id_col   = "TELEPULES"
  )

  invisible(list(lisa18 = lisa18, lisa22 = lisa22, out_dirs = out_dirs))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_tel_bw_lisa <- run_fidesz_tel_bw_per_model_lisa()
}
