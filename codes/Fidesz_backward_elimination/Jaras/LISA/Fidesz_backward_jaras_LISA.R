# ==============================================================================
# Fidesz_backward_jaras_LISA.R
# Local Moran's I (LISA) klaszter- és szignifikancia-térképek a Fidesz–KDNP
# backward elimination kimeneti mappastruktúrájába (2018 és 2022)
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

#' Fidesz–KDNP járási LISA futtatása a `Fidesz_backward_elimination` mappába
run_fidesz_backward_jaras_lisa <- function(
    nsim = 9999,
    alpha = 0.05,
    seed = 2022,
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_elimination/Jaras/LISA")
) {
  specs <- list(
    list(
      year     = 2018,
      var_name = "FIDESZ18_A",
      prefix   = "Fidesz_2018",
      label_hu = "Fidesz–KDNP listás támogatottság (2018)"
    ),
    list(
      year      = 2022,
      var_name  = "FIDESZ_LA",
      prefix    = "Fidesz_2022",
      label_hu  = "Fidesz–KDNP listás támogatottság (2022)",
      geoda_col = "FIDESZ_CL"
    )
  )

  run_jaras_lisa_specs(
    specs    = specs,
    out_base = out_base,
    nsim     = nsim,
    alpha    = alpha,
    seed     = seed
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_lisa <- run_fidesz_backward_jaras_lisa()
}
