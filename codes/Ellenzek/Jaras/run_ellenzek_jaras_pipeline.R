# ==============================================================================
# run_ellenzek_jaras_pipeline.R
# Központi vezérlőscript az ellenzéki összefogás járási szintű elemzéséhez
# Futtatás: Rscript codes/Ellenzek/Jaras/run_ellenzek_jaras_pipeline.R
# ==============================================================================

curr <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
for (i in 0:6) {
  if (file.exists(file.path(curr, "codes/utils/00_spatial_helpers.R"))) {
    source(file.path(curr, "codes/utils/00_spatial_helpers.R"), encoding = "UTF-8")
    break
  }
  curr <- dirname(curr)
}
PROJECT_ROOT <- find_project_root()

options(spatial_reg.library_only = TRUE)
source(file.path(PROJECT_ROOT, "codes/utils/01_lisa_mapping.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/utils/02_reporting_tables.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/2018/Ellenzek_jaras_2018.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/2022/Ellenzek_jaras_2022.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/Egyben/Ellenzek_jaras_18_22_SEM.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/Egyben/Ellenzek_jaras_tables.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/LISA/Ellenzek_jaras_LISA.R"), encoding = "UTF-8")
options(spatial_reg.library_only = FALSE)

cat("======================================================================\n")
cat("Ellenzéki összefogás Járási Spatial Regression Pipeline indítása...\n")
cat("Projekt gyökér:", PROJECT_ROOT, "\n")
cat("======================================================================\n\n")

egyben_res <- run_ellenzek_jaras_egyben(run_2018 = TRUE, run_2022 = TRUE)
tables_res <- run_ellenzek_jaras_tables(egyben_res = egyben_res)
lisa_res   <- run_ellenzek_jaras_lisa(nsim = 9999, alpha = 0.05, seed = 2022)

cat("\n======================================================================\n")
cat("Pipeline sikeresen lefutott! Kimenetek helye:\n  ",
    file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras"), "\n")
cat("======================================================================\n")
