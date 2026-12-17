# ==============================================================================
# Fidesz_tel_bw_per_model_2022.R
# A 2022-es Fidesz–KDNP településszintű listás eredmények (FIDESZ_LA, N = 3 177)
# modellenkénti (OLS, SLX, SAR, SEM, SDEM, SDM) p-érték rangsor szerinti
# BIC backward elimination elemzése (Matrix + trW ritkamátrixos gyorsítással)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(spatialreg)
  library(Matrix)
  library(car)
  library(data.table)
  library(olsrr)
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

if (!exists("compute_model_impacts", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/02_reporting_tables.R"), encoding = "UTF-8")
}
if (!exists("run_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}
if (!exists("run_per_model_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
}

#' Fidesz–KDNP 2022-es településszintű modellenkénti backward elimination elemzés
run_fidesz_tel_bw_per_model_2022 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_per_model/Telepules/2022"),
    criterion = "bic",
    primary_model = "auto"
) {
  run_per_model_jaras_year_analysis(
    year               = 2022,
    endogen_var        = "FIDESZ_LA",
    topic_label        = "Fidesz–KDNP Település (Modellenkénti Backward) 2022",
    out_base           = out_base,
    candidate_vars     = get_telepules_backward_candidates(2022),
    criterion          = criterion,
    primary_model      = primary_model,
    convert_uni_to_pct = TRUE,
    convert_edu_to_pct = TRUE,
    shp_rel            = "shape_file_telepules/2022/telepules.shp",
    gal_rel            = "shape_file_telepules/2022/telepules.gal",
    use_gal_directly   = TRUE
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_tel_bw_22 <- run_fidesz_tel_bw_per_model_2022()
}
