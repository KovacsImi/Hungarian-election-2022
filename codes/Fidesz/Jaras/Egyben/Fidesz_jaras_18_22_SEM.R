# ==============================================================================
# Fidesz_jaras_18_22_SEM.R
# A 2018-as és 2022-es Fidesz–KDNP járási eredmények összehasonlító
# (nem standardizált és standardizált) OLS + SEM elemzése
# ------------------------------------------------------------------------------
# Modernizáció a régi FIDESZ_jaras_18_22_SEM_0816.R helyett:
#   - rgdal::readOGR()    -> sf::read_sf() + sf::st_drop_geometry()
#   - UNI2                -> UNI_AR
#   - Javítja a régi kód `bptest.Sarlm(SEM)` / `listw1` hibás hivatkozásait
#   - Egységesíti a 2018-as és 2022-es exogén változóneveket az összehasonlításhoz
#   - Elegánsan kezeli, ha a 2018-as shapefile még nem áll rendelkezésre
#   - Minden kimenetet .txt fájlokba ment: outputs/Fidesz/Jaras/Egyben/txt/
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

# --- Segédmodulok és éves függvények betöltése --------------------------------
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

# Csak függvénydefiníciók betöltése az éves scriptekből (automatikus futtatás nélkül)
local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/2018/Fidesz_jaras_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/2022/Fidesz_jaras_2022.R"), encoding = "UTF-8")
})

#' 2018-as és 2022-es Fidesz–KDNP járási OLS + SEM modellek együttes futtatása
#'
#' @param run_2018 Logikai; megpróbálja-e lefuttatni a 2018-as modellt.
#' @param run_2022 Logikai; lefuttatja-e a 2022-es modellt.
#' @param out_base Kimeneti mappa az összehasonlító eredményeknek.
#' @return Lista a 2018-as és 2022-es (normál és standardizált) modellekkel.
run_fidesz_jaras_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz/Jaras/Egyben")
) {
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)

  # 1. Teljes éves munkafolyamatok futtatása (2022 és ha elérhető, 2018)
  res22 <- if (isTRUE(run_2022)) run_fidesz_jaras_2022() else NULL
  res18 <- if (isTRUE(run_2018)) run_fidesz_jaras_2018() else NULL

  # 2. Egységesített oszlopnevű modellek a 2018 vs. 2022 összehasonlító táblázathoz
  # (A 2018-as változókat a 2022-es közös nevekre képezzük le, hogy egyetlen
  #  táblázatban sorba rendezhetők legyenek.)
  aligned18 <- NULL
  if (!is.null(res18)) {
    rename_map_18 <- c(
      "N65_XAR18" = "N65_XAR21",
      "UNI_AR"    = "UNI_AR",
      "POP18"     = "POP21",
      "SZJA_2018" = "SZJA_2020",
      "GZDSZRV18" = "GZDSZRV21"
    )
    prep18_raw <- prepare_regression_data(
      attr_dt       = res18$data,
      endogen_var   = "FIDESZ18_A",
      exogen_vars   = names(rename_map_18),
      rename_exogen = rename_map_18,
      standardize   = FALSE
    )
    prep18_std <- prepare_regression_data(
      attr_dt       = res18$data,
      endogen_var   = "FIDESZ18_A",
      exogen_vars   = names(rename_map_18),
      rename_exogen = rename_map_18,
      standardize   = TRUE
    )
    aligned18 <- list(
      OLS     = stats::lm(prep18_raw$formula, data = prep18_raw$data),
      OLS_std = stats::lm(prep18_std$formula, data = prep18_std$data),
      SEM     = spatialreg::errorsarlm(prep18_raw$formula, data = prep18_raw$data, listw = res18$weights$listw),
      SEM_std = spatialreg::errorsarlm(prep18_std$formula, data = prep18_std$data, listw = res18$weights$listw)
    )
    aligned18$OLS$call$formula     <- prep18_raw$formula
    aligned18$OLS_std$call$formula <- prep18_std$formula
    aligned18$SEM$call$formula     <- prep18_raw$formula
    aligned18$SEM_std$call$formula <- prep18_std$formula
  }

  aligned22 <- NULL
  if (!is.null(res22)) {
    aligned22 <- list(
      OLS     = res22$ols$model,
      OLS_std = res22$ols_std,
      SEM     = res22$sem,
      SEM_std = res22$sem_std
    )
  }

  # 3. Összehasonlító konzol-kimenet mentése .txt fájlba
  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_Fidesz_18_22_SEM_osszegzes.txt"),
    title     = "Fidesz–KDNP (Járás) – 2018 vs. 2022 OLS és SEM modellek összehasonlítása",
    expr      = {
      if (is.null(res18)) {
        cat("MEGJEGYZÉS: A 2018-as shapefile hiánya miatt ebben a futásban csak a 2022-es modellek szerepelnek.\n\n")
      } else {
        cat("=== 2018-AS MODELLEK (FIDESZ18_A) ===\n")
        cat("--- OLS18 (nem standardizált) ---\n"); print(summary(aligned18$OLS))
        cat("\n--- OLS18 (standardizált) ---\n");   print(summary(aligned18$OLS_std))
        cat("\n--- SEM18 (nem standardizált) ---\n"); print(summary(aligned18$SEM, Nagelkerke = TRUE))
        cat("\n--- SEM18 (standardizált) ---\n");   print(summary(aligned18$SEM_std, Nagelkerke = TRUE))
      }

      if (!is.null(res22)) {
        cat("\n=== 2022-ES MODELLEK (FIDESZ_LA) ===\n")
        cat("--- OLS22 (nem standardizált) ---\n"); print(summary(aligned22$OLS))
        cat("\n--- OLS22 (standardizált) ---\n");   print(summary(aligned22$OLS_std))
        cat("\n--- SEM22 (nem standardizált) ---\n"); print(summary(aligned22$SEM, Nagelkerke = TRUE))
        cat("\n--- SEM22 (standardizált) ---\n");   print(summary(aligned22$SEM_std, Nagelkerke = TRUE))
      }
    }
  )

  # 4. Összehasonlító diagnosztika mentése .txt fájlba
  capture_to_txt(
    file_path = file.path(out_dirs$txt, "02_Fidesz_18_22_SEM_diagnosztika.txt"),
    title     = "Fidesz–KDNP (Járás) – SEM diagnosztikák összehasonlítása",
    expr      = {
      if (!is.null(res18)) {
        cat("--- 2018 SEM diagnosztikák ---\n")
        print(res18$diagnostics$summary_df, row.names = FALSE)
        cat("\n")
      } else {
        cat("2018-as diagnosztika kihagyva (hiányzó 2018 shapefile).\n\n")
      }
      if (!is.null(res22)) {
        cat("--- 2022 SEM diagnosztikák ---\n")
        print(res22$diagnostics$summary_df, row.names = FALSE)
      }
    }
  )

  invisible(list(
    res18     = res18,
    res22     = res22,
    aligned18 = aligned18,
    aligned22 = aligned22,
    out_dirs  = out_dirs
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_egyben <- run_fidesz_jaras_egyben()
}
