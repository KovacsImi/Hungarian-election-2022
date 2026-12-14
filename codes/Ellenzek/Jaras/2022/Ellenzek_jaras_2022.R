# ==============================================================================
# Ellenzek_jaras_2022.R
# A 2022-es országgyűlési választás ellenzéki összefogása járási eredményeinek
# (ELLEN_LA) térbeli ökonometriai elemzése (UNI2 -> UNI_AR)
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

#' Ellenzéki összefogás 2022-es járási térbeli regressziós elemzése
run_ellenzek_jaras_2022 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras/2022"),
    primary_model = "auto"
) {
  run_jaras_year_analysis(
    year          = 2022,
    endogen_var   = "ELLEN_LA",
    exogen_vars   = c("N65_XAR21", "UNI_AR", "POP21", "SZJA_2020", "GZDSZRV21"),
    topic_label   = "Összefogás 2022",
    out_base      = out_base,
    primary_model = primary_model
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_ellenzek_22 <- run_ellenzek_jaras_2022()
}
