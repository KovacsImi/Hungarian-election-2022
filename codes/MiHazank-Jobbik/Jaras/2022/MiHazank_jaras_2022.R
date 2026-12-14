# ==============================================================================
# MiHazank_jaras_2022.R
# A 2022-es országgyűlési választás Mi Hazánk járási listás eredményeinek
# (MIHZNK_LA) térbeli ökonometriai elemzése (UNI2 -> UNI_AR)
# Megjegyzés: BIC alapján a SAR (lagsarlm) a kiválasztott modell (AIC-ben SDEM).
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

#' Mi Hazánk 2022-es járási térbeli regressziós elemzése (`primary_model = "auto"` -> `SAR`)
run_mihazank_jaras_2022 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/MiHazank-Jobbik/Jaras/2022"),
    primary_model = "auto",
    impacts_R = 500,
    seed = 2022
) {
  run_jaras_year_analysis(
    year          = 2022,
    endogen_var   = "MIHZNK_LA",
    exogen_vars   = c("N65_XAR21", "UNI_AR", "POP21", "SZJA_2020", "GZDSZRV21"),
    topic_label   = "Mi Hazánk 2022",
    out_base      = out_base,
    primary_model = primary_model,
    impacts_R     = impacts_R,
    seed          = seed
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_mihazank_22 <- run_mihazank_jaras_2022()
}
