# ==============================================================================
# run_fidesz_jaras_pipeline.R
# Központi vezérlőscript a Fidesz–KDNP járási szintű elemzés teljes futtatásához
# ------------------------------------------------------------------------------
# Ez a belépési pont bemutatja a jövőbeni teljes automatizálás moduláris
# szerkezetét: egyetlen parancsra lefuttatja a 2018-as és 2022-es modelleket,
# az összehasonlító SEM elemzést, a formázott táblázatokat és a LISA térképeket.
#
# Futtatás konzolból (projekt gyökérből):
#   Rscript codes/Fidesz/Jaras/run_fidesz_jaras_pipeline.R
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

# Modulok betöltése automatikus mellékhatás nélkül
options(spatial_reg.library_only = TRUE)
source(file.path(PROJECT_ROOT, "codes/utils/01_lisa_mapping.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/utils/02_reporting_tables.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/2018/Fidesz_jaras_2018.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/2022/Fidesz_jaras_2022.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/Egyben/Fidesz_jaras_18_22_SEM.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/Egyben/Fidesz_jaras_tables.R"), encoding = "UTF-8")
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/LISA/Fidesz_jaras_LISA.R"), encoding = "UTF-8")
options(spatial_reg.library_only = FALSE)

cat("======================================================================\n")
cat("Fidesz–KDNP Járási Spatial Regression Pipeline indítása...\n")
cat("Projekt gyökér:", PROJECT_ROOT, "\n")
cat("======================================================================\n\n")

# 1. Összehasonlító (2018 + 2022) modellek és diagnosztikák futtatása
egyben_res <- run_fidesz_jaras_egyben(run_2018 = TRUE, run_2022 = TRUE)

# 2. Formázott publikációs táblázatok (HTML / TXT / CSV)
tables_res <- run_fidesz_jaras_tables(egyben_res = egyben_res)

# 3. Local Moran's I (LISA) térképek és statisztikák
lisa_res <- run_fidesz_jaras_lisa(nsim = 9999, alpha = 0.05, seed = 2022)

cat("\n======================================================================\n")
cat("Pipeline sikeresen lefutott! Kimenetek helye:\n  ",
    file.path(PROJECT_ROOT, "outputs/Fidesz/Jaras"), "\n")
cat("======================================================================\n")
