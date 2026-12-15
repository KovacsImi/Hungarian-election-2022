# ==============================================================================
# Fidesz_backward_jaras_2018.R
# A 2018-as országgyűlési választás Fidesz–KDNP járási eredményeinek (FIDESZ18_A)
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

#' Fidesz–KDNP 2018-as járási backward elimination elemzés
run_fidesz_backward_jaras_2018 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_elimination/Jaras/2018"),
    selection_mode = "backward_bic",
    primary_model = "auto",
    candidate_vars = get_jaras_backward_candidates(2018),
    selection_opts = list()
) {
  run_jaras_year_analysis(
    year               = 2018,
    endogen_var        = "FIDESZ18_A",
    exogen_vars        = NULL,
    topic_label        = "Fidesz–KDNP (Backward Elimination) 2018",
    out_base           = out_base,
    primary_model      = primary_model,
    selection_mode     = selection_mode,
    candidate_vars     = candidate_vars,
    selection_opts     = selection_opts,
    convert_edu_to_pct = TRUE
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_18 <- run_fidesz_backward_jaras_2018()
}
