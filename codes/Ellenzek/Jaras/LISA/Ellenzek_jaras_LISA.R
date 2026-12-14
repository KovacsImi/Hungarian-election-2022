# ==============================================================================
# Ellenzek_jaras_LISA.R
# Local Moran's I (LISA) elemzés az ellenzéki összefogás járási eredményeire:
#   - 2022: ELLEN_LA (GeoDa összevetés: ELLEN_CL)
#   - 2018: ELLEN18_LA (GeoDa összevetés: ELLEN_CL)
#   - 2018 (Jobbik nélkül): OSSZF_JOBB (GeoDa összevetés: OSSZJOBBCL)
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

#' Ellenzéki összefogás járási LISA térképek és statisztikák
run_ellenzek_jaras_lisa <- function(
    nsim = 9999,
    alpha = 0.05,
    seed = 2022,
    out_base = file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras/LISA")
) {
  specs <- list(
    list(
      year      = 2022,
      var_name  = "ELLEN_LA",
      prefix    = "Ellenzek_2022",
      label_hu  = "Ellenzéki összefogás (2022)",
      geoda_col = "ELLEN_CL"
    ),
    list(
      year      = 2018,
      var_name  = "ELLEN18_LA",
      prefix    = "Ellenzek_2018",
      label_hu  = "Pszeudo Összefogás (2018)",
      geoda_col = "ELLEN_CL"
    ),
    list(
      year      = 2018,
      var_name  = "OSSZF_JOBB",
      prefix    = "Ellenzek_2018_NoJobbik",
      label_hu  = "Pszeudo Összefogás Jobbik nélkül (2018)",
      geoda_col = "OSSZJOBBCL",
      derive_fn = add_osszf_jobb_col
    )
  )
  run_jaras_lisa_specs(specs = specs, out_base = out_base, nsim = nsim, alpha = alpha, seed = seed)
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_ellenzek_lisa <- run_ellenzek_jaras_lisa()
}
