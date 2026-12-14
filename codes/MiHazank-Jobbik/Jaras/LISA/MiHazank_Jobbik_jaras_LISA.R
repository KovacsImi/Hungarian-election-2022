# ==============================================================================
# MiHazank_Jobbik_jaras_LISA.R
# Local Moran's I (LISA) elemzés a 2018-as Jobbik (JOBBIK18_A) és a 2022-es
# Mi Hazánk (MIHZNK_LA) járási eredményeire (GeoDa összevetéssel)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(data.table)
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
if (!exists("run_lisa_export_suite", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/01_lisa_mapping.R"), encoding = "UTF-8")
}
if (!exists("run_jaras_lisa_specs", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}

#' Jobbik (2018) és Mi Hazánk (2022) járási LISA térképek és statisztikák
run_mihazank_jobbik_jaras_lisa <- function(
    nsim = 9999,
    alpha = 0.05,
    seed = 2022,
    out_base = file.path(PROJECT_ROOT, "outputs/MiHazank-Jobbik/Jaras/LISA")
) {
  specs <- list(
    list(
      year      = 2022,
      var_name  = "MIHZNK_LA",
      prefix    = "MiHazank_2022",
      label_hu  = "Mi Hazánk listás támogatottság (2022)",
      geoda_col = "MIHZNK_CL"
    ),
    list(
      year      = 2018,
      var_name  = "JOBBIK18_A",
      prefix    = "Jobbik_2018",
      label_hu  = "Jobbik listás támogatottság (2018)",
      geoda_col = "JOBBIK_CL"
    )
  )
  run_jaras_lisa_specs(specs = specs, out_base = out_base, nsim = nsim, alpha = alpha, seed = seed)
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_mj_lisa <- run_mihazank_jobbik_jaras_lisa()
}
