# ==============================================================================
# Fidesz_backward_jaras_18_22.R
# A 2018-as (FIDESZ18_A) és 2022-es (FIDESZ_LA) Fidesz–KDNP backward elimination
# modellek összevetése (eltérő változószettre és évenkénti legjobb modellre is)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(spatialreg)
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

if (!exists("run_jaras_egyben_pair", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}
if (!exists("run_backward_variable_selection", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
}

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_elimination/Jaras/2018/Fidesz_backward_jaras_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_elimination/Jaras/2022/Fidesz_backward_jaras_2022.R"), encoding = "UTF-8")
})

#' Fidesz–KDNP backward elimination 2018 vs. 2022 összehasonlító futtatás
run_fidesz_backward_jaras_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    selection_mode = "backward_bic",
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_elimination/Jaras/Egyben")
) {
  res22 <- if (isTRUE(run_2022)) run_fidesz_backward_jaras_2022(selection_mode = selection_mode) else NULL
  res18 <- if (isTRUE(run_2018)) run_fidesz_backward_jaras_2018(selection_mode = selection_mode) else NULL

  run_jaras_egyben_pair(
    res18                   = res18,
    res22                   = res22,
    topic_label             = "Fidesz–KDNP (Backward Elimination)",
    out_base                = out_base,
    txt_prefix              = "Fidesz_backward_18_22",
    primary_model           = "per_year",
    rename_map_18           = default_year_pair_rename_map_18(),
    use_selected_exogen     = TRUE,
    allow_different_primary = TRUE
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_egyben <- run_fidesz_backward_jaras_egyben()
}
