# ==============================================================================
# Reszvetel_jaras_18_22_SEM.R
# A 2018-as (MGJL18_LA) és 2022-es (MGJL_LA) választási részvétel
# összehasonlító OLS + SEM járási elemzése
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

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Részvétel/Jaras/2018/Reszvetel_jaras_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/Részvétel/Jaras/2022/Reszvetel_jaras_2022.R"), encoding = "UTF-8")
})

#' 2018-as és 2022-es választási részvétel összehasonlító futtatása
run_reszvetel_jaras_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    out_base = file.path(PROJECT_ROOT, "outputs/Részvétel/Jaras/Egyben")
) {
  res22 <- if (isTRUE(run_2022)) run_reszvetel_jaras_2022() else NULL
  res18 <- if (isTRUE(run_2018)) run_reszvetel_jaras_2018() else NULL

  run_jaras_egyben_pair(
    res18       = res18,
    res22       = res22,
    topic_label = "Választási részvétel",
    out_base    = out_base,
    txt_prefix  = "Reszvetel_18_22"
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_reszvetel_egyben <- run_reszvetel_jaras_egyben()
}
