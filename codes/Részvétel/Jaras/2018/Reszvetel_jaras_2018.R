# ==============================================================================
# Reszvetel_jaras_2018.R
# A 2018-as országgyűlési választás járási részvételi arányának (MGJL18_LA)
# térbeli ökonometriai elemzése (régi RESZVETEL_ -> MGJL18_LA, UNI2 -> UNI_AR)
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

#' Választási részvétel 2018-as járási térbeli regressziós elemzése
run_reszvetel_jaras_2018 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Részvétel/Jaras/2018"),
    primary_model = "auto"
) {
  run_jaras_year_analysis(
    year          = 2018,
    endogen_var   = "MGJL18_LA",
    exogen_vars   = c("N65_XAR18", "UNI_AR", "POP18", "SZJA_2018", "GZDSZRV18"),
    topic_label   = "Választási részvétel 2018",
    out_base      = out_base,
    primary_model = primary_model
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_reszvetel_18 <- run_reszvetel_jaras_2018()
}
