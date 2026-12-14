# ==============================================================================
# MiHazank_Jobbik_jaras_18_22_SAR.R
# A 2018-as Jobbik (JOBBIK18_A) és a 2022-es Mi Hazánk (MIHZNK_LA) járási
# eredményeinek összehasonlító OLS + SAR elemzése és spillover impacts() számítása
# (Javítja a régi szkript hibáját: a 2022-es standardizált impacts() a listw22-t használja.)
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
  source(file.path(PROJECT_ROOT, "codes/MiHazank-Jobbik/Jaras/2018/Jobbik_jaras_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/MiHazank-Jobbik/Jaras/2022/MiHazank_jaras_2022.R"), encoding = "UTF-8")
})

#' Jobbik (2018) vs. Mi Hazánk (2022) összehasonlító SAR futtatása
run_mihazank_jobbik_jaras_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    out_base = file.path(PROJECT_ROOT, "outputs/MiHazank-Jobbik/Jaras/Egyben"),
    impacts_R = 500,
    seed = 2022
) {
  res22 <- if (isTRUE(run_2022)) run_mihazank_jaras_2022(impacts_R = impacts_R, seed = seed) else NULL
  res18 <- if (isTRUE(run_2018)) run_jobbik_jaras_2018(impacts_R = impacts_R, seed = seed) else NULL

  run_jaras_egyben_pair(
    res18       = res18,
    res22       = res22,
    topic_label = "Jobbik (2018) – Mi Hazánk (2022)",
    out_base    = out_base,
    txt_prefix  = "MiHazank_Jobbik_18_22",
    impacts_R   = impacts_R,
    seed        = seed
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_mj_egyben <- run_mihazank_jobbik_jaras_egyben()
}
