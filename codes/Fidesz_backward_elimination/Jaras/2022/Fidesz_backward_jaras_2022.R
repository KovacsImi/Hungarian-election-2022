# ==============================================================================
# Fidesz_backward_jaras_2022.R
# A 2022-es országgyűlési választás Fidesz–KDNP járási eredményeinek (FIDESZ_LA)
# backward elimination változószelekciós térbeli regressziós elemzése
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

if (!exists("run_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}
if (!exists("run_backward_variable_selection", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
}

#' Fidesz–KDNP 2022-es járási backward elimination elemzés
run_fidesz_backward_jaras_2022 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_elimination/Jaras/2022"),
    selection_mode = "backward_bic",
    primary_model = "auto",
    candidate_vars = get_jaras_backward_candidates(2022),
    selection_opts = list()
) {
  run_jaras_year_analysis(
    year               = 2022,
    endogen_var        = "FIDESZ_LA",
    exogen_vars        = NULL,
    topic_label        = "Fidesz–KDNP (Backward Elimination) 2022",
    out_base           = out_base,
    primary_model      = primary_model,
    selection_mode     = selection_mode,
    candidate_vars     = candidate_vars,
    selection_opts     = selection_opts,
    convert_edu_to_pct = TRUE
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_22 <- run_fidesz_backward_jaras_2022()
}
