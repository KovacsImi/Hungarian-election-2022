# ==============================================================================
# Ellenzek_jaras_18_22_SEM.R
# A 2018-as (ELLEN18_LA, valamint Jobbik nélküli OSSZF_JOBB) és a 2022-es
# (ELLEN_LA) ellenzéki összefogás összehasonlító OLS + SEM járási elemzése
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
  source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/2018/Ellenzek_jaras_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/2022/Ellenzek_jaras_2022.R"), encoding = "UTF-8")
})

#' Ellenzék 2018 vs. 2022 összehasonlító futtatása (Jobbikkal és Jobbik nélkül)
run_ellenzek_jaras_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    out_base = file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras/Egyben")
) {
  res22          <- if (isTRUE(run_2022)) run_ellenzek_jaras_2022() else NULL
  res18          <- if (isTRUE(run_2018)) run_ellenzek_jaras_2018() else NULL
  res18_nojobbik <- if (isTRUE(run_2018)) run_ellenzek_nojobbik_jaras_2018() else NULL

  main_pair <- run_jaras_egyben_pair(
    res18       = res18,
    res22       = res22,
    topic_label = "Ellenzéki összefogás",
    out_base    = out_base,
    txt_prefix  = "Ellenzek_18_22"
  )

  nojobbik_pair <- run_jaras_egyben_pair(
    res18         = res18_nojobbik,
    res22         = res22,
    topic_label   = "Ellenzéki összefogás (2018 Jobbik nélkül)",
    out_base      = out_base,
    txt_prefix    = "Ellenzek_NoJobbik_18_22",
    primary_model = main_pair$primary_model
  )

  invisible(list(
    main     = main_pair,
    nojobbik = nojobbik_pair,
    out_dirs = main_pair$out_dirs
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_ellenzek_egyben <- run_ellenzek_jaras_egyben()
}
