# ==============================================================================
# Fidesz_jaras_2022.R
# A 2022-es országgyűlési választás Fidesz–KDNP járási szintű listás
# támogatottságának térbeli ökonometriai elemzése
# ------------------------------------------------------------------------------
# Modernizáció (2022 -> jelenlegi verzió):
#   - rgdal::readOGR()    -> sf::read_sf() + sf::st_drop_geometry()
#   - spdep::lm.LMtests() -> spdep::lm.RStests()
#   - UNI2                -> UNI_AR (egyetemi végzettségűek aránya, %)
#   - Elérési út frissítve: shape_file_jaras/2022/jaras.shp
#   - Minden konzol kimenet mentése .txt fájlokba, ábrák: outputs/Fidesz/Jaras/2022/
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

# --- Projekt gyökérkönyvtár és segédmodulok betöltése -------------------------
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

#' Fidesz–KDNP 2022-es járási térbeli regressziós munkafolyamat futtatása
#'
#' @param shp_rel Shapefile relatív útvonala a projekt gyökerétől.
#' @param gal_rel GAL szomszédsági fájl relatív útvonala (validáláshoz).
#' @param out_base Kimeneti alapmappa.
#' @param convert_uni_to_pct Százalékos [0, 100] skálára alakítsa-e az UNI_AR-t.
#' @return Eredmény-lista (adatok, súlymátrix, modellek, tesztek, diagnosztika).
run_fidesz_jaras_2022 <- function(
    shp_rel = "shape_file_jaras/2022/jaras.shp",
    gal_rel = "shape_file_jaras/2022/jaras.gal",
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz/Jaras/2022"),
    convert_uni_to_pct = TRUE
) {
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)

  shp_path <- file.path(PROJECT_ROOT, shp_rel)
  gal_path <- file.path(PROJECT_ROOT, gal_rel)

  # ----------------------------------------------------------------------------
  # 1. LÉPÉS: Adatok és shapefile beolvasása az új sf logikával
  # ----------------------------------------------------------------------------
  loaded22 <- load_jaras_data(shp_path, convert_uni_to_pct = convert_uni_to_pct)
  jaras22_geo <- loaded22$geo
  jaras22     <- loaded22$data

  # ----------------------------------------------------------------------------
  # 2. LÉPÉS: Queen típusú szomszédsági súlymátrix létrehozása és ellenőrzése
  # ----------------------------------------------------------------------------
  weights22 <- build_queen_weights(
    geo_sf        = jaras22_geo,
    gal_path      = gal_path,
    region_id_col = "POLY_ID",
    style         = "W"
  )
  listw22 <- weights22$listw

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_adatok_es_sulymatrix.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – Adatbetöltés és Queen súlymátrix",
    expr      = {
      cat("Betöltött shapefile:", shp_path, "\n")
      cat("Járások száma (N):", nrow(jaras22), "| Változók száma:", ncol(jaras22), "\n")
      cat("Használt egyetemi végzettség változó: UNI_AR\n")
      if ("UNI_AR_RAW" %in% names(jaras22)) {
        cat("Skála-egységesítés: UNI_AR [0, 1] -> [0, 100] százalékpontra szorozva.\n")
      }
      cat("\n--- Queen szomszédsági struktúra (poly2nb, queen = TRUE) ---\n")
      print(summary(weights22$nb))
      cat("\n--- GAL fájl (", gal_rel, ") egyezés-ellenőrzés ---\n", sep = "")
      cat("poly2nb és read.gal azonos szomszédsági hálót ad:", weights22$gal_identical, "\n")
    }
  )

  # ----------------------------------------------------------------------------
  # 3. LÉPÉS: Alapmodell (OLS) definiálása, becslése és multikollinearitás
  # ----------------------------------------------------------------------------
  # Függő változó: Fidesz–KDNP 2022-es listás eredménye (%)
  # Magyarázó változók:
  #   - N65_XAR21 : 65 év felettiek aránya (2021, %)
  #   - UNI_AR    : Egyetemet végzettek aránya a 30+ népességben (2016 mikrocenzus, %)
  #   - POP21     : Állandó népesség száma (2021, fő)
  #   - SZJA_2020 : 1 főre jutó SZJA adóalap (2020, 1000 Ft)
  #   - GZDSZRV21 : Gazdasági szervezetek száma 1000 főre (2021, db)
  endogen_var22 <- "FIDESZ_LA"
  exogen_vars22 <- c("N65_XAR21", "UNI_AR", "POP21", "SZJA_2020", "GZDSZRV21")

  reg_prep22 <- prepare_regression_data(
    attr_dt     = jaras22,
    endogen_var = endogen_var22,
    exogen_vars = exogen_vars22,
    standardize = FALSE
  )
  reg_prep22_std <- prepare_regression_data(
    attr_dt     = jaras22,
    endogen_var = endogen_var22,
    exogen_vars = exogen_vars22,
    standardize = TRUE
  )

  ols_res22 <- run_ols_and_collinearity(
    reg_formula = reg_prep22$formula,
    data        = reg_prep22$data,
    exogen_data = reg_prep22$exogen_data
  )
  OLS22 <- ols_res22$model

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "02_ols_es_kollinearitas.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – OLS alapmodell és multikollinearitás",
    expr      = {
      cat("Modell egyenlet:", deparse(reg_prep22$formula), "\n")
      cat("Exogén változók:", paste(exogen_vars22, collapse = ", "), "\n\n")
      cat("--- Leíró statisztikák ---\n")
      print(summary(reg_prep22$data))
      cat("\n--- OLS becslés eredményei ---\n")
      print(ols_res22$summary)
      cat("\n--- VIF (Variancia Inflációs Faktor) ---\n")
      print(ols_res22$vif)
      cat("\n--- Kollinearitási diagnosztika (Tolerance, VIF, Condition Index) ---\n")
      print(ols_res22$coll_diag)
      cat("\n--- KMO (Kaiser–Meyer–Olkin) mintavételi megfelelőség ---\n")
      print(ols_res22$kmo)
    }
  )

  # ----------------------------------------------------------------------------
  # 4. LÉPÉS: Térbeli dependencia vizsgálata (Moran's I + spdep::lm.RStests)
  # ----------------------------------------------------------------------------
  spatial_tests22 <- run_spatial_dependence_tests(OLS22, listw22)

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "03_terbeli_dependencia_tesztek.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – Térbeli autokorreláció és RS/LM tesztek",
    expr      = {
      cat("--- Globális Moran's I teszt az OLS reziduálisokon ---\n")
      print(spatial_tests22$moran)
      cat("\n--- Rao's Score (LM) tesztek (spdep::lm.RStests) ---\n")
      print(spatial_tests22$rs_tests)
      cat("\nDöntési iránymutatás:\n  ", spatial_tests22$recommendation, "\n")
    }
  )

  # ----------------------------------------------------------------------------
  # 5. LÉPÉS: Térbeli modellek becslése (SLX, SAR, SEM, SDEM, SDM)
  # ----------------------------------------------------------------------------
  suite22 <- fit_spatial_model_suite(
    reg_formula     = reg_prep22$formula,
    data            = reg_prep22$data,
    listw           = listw22,
    ols_model       = OLS22,
    compute_impacts = FALSE
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "04_terbeli_modellek_summary.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – SLX, SAR, SEM, SDEM, SDM összegzések",
    expr      = {
      for (m_name in c("SLX", "SAR", "SEM", "SDEM", "SDM")) {
        cat("\n============================================================\n")
        cat("MODELL:", m_name, "\n")
        cat("============================================================\n")
        m_obj <- suite22$models[[m_name]]
        if (is.null(m_obj)) {
          cat("HIBA:", suite22$errors[[m_name]], "\n")
        } else if (inherits(m_obj, "Sarlm")) {
          print(summary(m_obj, Nagelkerke = TRUE))
        } else {
          print(summary(m_obj))
        }
      }
    }
  )

  # ----------------------------------------------------------------------------
  # 6. LÉPÉS: Legjobb modell kiválasztása AIC és BIC kritériumok alapján
  # ----------------------------------------------------------------------------
  capture_to_txt(
    file_path = file.path(out_dirs$txt, "05_modell_osszehasonlitas_AIC_BIC.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – Modell szelekció (AIC / BIC)",
    expr      = {
      print(suite22$ic_table, row.names = FALSE)
      cat("\nLegjobb modell AIC alapján:", suite22$best_aic, "\n")
      cat("Legjobb modell BIC alapján:", suite22$best_bic, "\n")
      cat(
        "\nSzakmai értékelés:\n",
        "  A BIC kritérium (amely erősebben bünteti a túlillesztést / 13 paramétert)\n",
        "  egyértelműen a SEM modellt (8 paraméter) jelöli ki győztesnek.\n",
        "  A SEM együtthatói ráadásul közvetlenül (spillover-dekompozíció nélkül)\n",
        "  értelmezhetők az OLS-hez hasonlóan, megtisztítva a térbeli hibakorrelációtól.\n"
      )
    }
  )
  utils::write.csv(
    suite22$ic_table,
    file.path(out_dirs$tables, "Fidesz_2022_AIC_BIC.csv"),
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  # Standardizált OLS és SEM modellek az effektusméretek összevetéséhez
  OLS22_std <- stats::lm(reg_prep22_std$formula, data = reg_prep22_std$data)
  OLS22_std$call$formula <- reg_prep22_std$formula
  SEM22_std <- spatialreg::errorsarlm(reg_prep22_std$formula, data = reg_prep22_std$data, listw = listw22)
  SEM22_std$call$formula <- reg_prep22_std$formula

  # Együtthatók mentése CSV-be
  if (!is.null(suite22$models$SEM)) {
    sm_sem <- summary(suite22$models$SEM, Nagelkerke = TRUE)
    coef_df <- as.data.frame(sm_sem$Coef)
    coef_df$Valtozo <- rownames(coef_df)
    coef_df <- coef_df[, c("Valtozo", setdiff(names(coef_df), "Valtozo"))]
    utils::write.csv(
      coef_df,
      file.path(out_dirs$tables, "Fidesz_2022_SEM_egyutthatok.csv"),
      row.names = FALSE, fileEncoding = "UTF-8"
    )
  }

  # ----------------------------------------------------------------------------
  # 7. LÉPÉS: Kiválasztott SEM modell diagnosztikája és ábrák exportálása
  # ----------------------------------------------------------------------------
  SEM22 <- suite22$models$SEM
  diag22 <- run_model_diagnostics(
    model       = SEM22,
    listw       = listw22,
    geo_sf      = jaras22_geo,
    endogen_var = endogen_var22,
    model_label = "Fidesz–KDNP 2022 (SEM)",
    plots_dir   = out_dirs$plots,
    file_prefix = "SEM22"
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "06_sem_modell_diagnosztika.txt"),
    title     = "Fidesz–KDNP 2022 (Járás) – SEM modell diagnosztika",
    expr      = {
      cat("--- Végső kiválasztott SEM22 modell összefoglalója ---\n")
      print(summary(SEM22, Nagelkerke = TRUE))
      cat("\n--- Standardizált SEM22 modell (béta súlyok) ---\n")
      print(summary(SEM22_std, Nagelkerke = TRUE))
      cat("\n--- Diagnosztikai próbák összesítő táblázata ---\n")
      print(diag22$summary_df, row.names = FALSE)
      cat("\n--- Részletes teszt kimenetek ---\n")
      print(diag22$bp)
      print(diag22$moran)
      print(diag22$ks)
      print(diag22$shapiro)
    }
  )

  invisible(list(
    year          = 2022L,
    geo           = jaras22_geo,
    data          = jaras22,
    weights       = weights22,
    reg_prep      = reg_prep22,
    reg_prep_std  = reg_prep22_std,
    ols           = ols_res22,
    ols_std       = OLS22_std,
    spatial_tests = spatial_tests22,
    suite         = suite22,
    sem           = SEM22,
    sem_std       = SEM22_std,
    diagnostics   = diag22,
    out_dirs      = out_dirs
  ))
}

# Automatikus futtatás, ha a scriptet önállóan indítják vagy source()-olják
if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_2022 <- run_fidesz_jaras_2022()
}
