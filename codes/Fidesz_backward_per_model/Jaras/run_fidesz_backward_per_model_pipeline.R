# ==============================================================================
# run_fidesz_backward_per_model_pipeline.R
# Központi vezérlőscript a Fidesz–KDNP modellenkénti (OLS, SLX, SAR, SEM,
# SDEM, SDM) p-érték rangsor szerinti BIC backward elimination elemzéshez
#
# Futtatás:
#   Rscript codes/Fidesz_backward_per_model/Jaras/run_fidesz_backward_per_model_pipeline.R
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
source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/2018/Fidesz_bw_per_model_jaras_2018.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/2022/Fidesz_bw_per_model_jaras_2022.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/Egyben/Fidesz_bw_per_model_18_22.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/Egyben/Fidesz_bw_per_model_tables.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/LISA/Fidesz_bw_per_model_LISA.R"), encoding = "UTF-8")
options(spatial_reg.library_only = FALSE)

cat("======================================================================\n")
cat("Fidesz–KDNP Modellenkénti Backward Elimination Pipeline indítása...\n")
cat("Projekt gyökér:", PROJECT_ROOT, "\n")
cat("======================================================================\n\n")

# 1. Modellenkénti backward elimination (2018 + 2022) és diagnosztikák
egyben_res <- run_fidesz_bw_per_model_egyben(
  run_2018  = TRUE,
  run_2022  = TRUE,
  criterion = "bic"
)

# 2. Formázott publikációs táblázatok, szelekciós mátrixok és spillover impacts
tables_res <- run_fidesz_bw_per_model_tables(egyben_res = egyben_res)

# 3. Local Moran's I (LISA) térképek és GeoDa összevetés
lisa_res <- run_fidesz_bw_per_model_lisa(nsim = 9999, alpha = 0.05, seed = 2022)

cat("\n======================================================================\n")
cat("Modellenkénti backward elimination pipeline sikeresen lefutott!\nKimenetek helye:\n  ",
    file.path(PROJECT_ROOT, "outputs/Fidesz_backward_per_model/Jaras"), "\n")
cat("======================================================================\n")
