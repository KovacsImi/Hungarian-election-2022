# ==============================================================================
# Fidesz_jaras_2018.R
# A 2018-as országgyűlési választás Fidesz–KDNP járási szintű listás
# támogatottságának térbeli ökonometriai elemzése
# ------------------------------------------------------------------------------
# Modernizáció (2022 -> jelenlegi verzió):
#   - rgdal::readOGR()    -> sf::read_sf() + sf::st_drop_geometry()
#   - spdep::lm.LMtests() -> spdep::lm.RStests()
#   - UNI2                -> UNI_AR (egyetemi végzettségűek aránya, %)
#   - Elérési út frissítve: shape_file_jaras/2018/jaras.shp
#   - Moduláris felépítés + minden konzol kimenet mentése .txt fájlokba
#   - Ábrák és táblák exportálása: outputs/Fidesz/Jaras/2018/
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

#' Fidesz–KDNP 2018-as járási térbeli regressziós munkafolyamat futtatása
#'
#' @param shp_candidates Lehetséges 2018-as shapefile útvonalak (relatívan a
#'   projekt gyökeréhez).
#' @param ref_2022_shp A 2022-es shapefile útja; ha a 2018-as shapefile-ban
#'   még hiányozna az UNI_AR (2016-os mikrocenzus), átemelhető innen.
#' @param out_base Kimeneti alapmappa.
#' @param convert_uni_to_pct Százalékos [0, 100] skálára alakítsa-e az UNI_ARANY-t.
#' @return Eredmény-lista (modellek, tesztek, diagnosztika) vagy NULL, ha a
#'   2018-as shapefile még nem érhető el a munkakönyvtárban.
run_fidesz_jaras_2018 <- function(
    shp_candidates = c(
      "shape_file_jaras/2018/jaras.shp",
      "shape_file_jaras/jaras_2018.shp",
      "shape_file_jaras_2018/jaras.shp"
    ),
    ref_2022_shp = "shape_file_jaras/2022/jaras.shp",
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz/Jaras/2018"),
    convert_uni_to_pct = TRUE
) {
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)

  # ----------------------------------------------------------------------------
  # 1. LÉPÉS: 2018-as shapefile keresése és beolvasása (sf logikával)
  # ----------------------------------------------------------------------------
  abs_candidates <- file.path(PROJECT_ROOT, shp_candidates)
  found_idx <- which(file.exists(abs_candidates))[1]

  if (is.na(found_idx)) {
    msg <- c(
      "FIGYELEM: A 2018-as járási shapefile még nem található ebben a munkaterületben.",
      "Keresett elérési utak:",
      paste0("  - ", shp_candidates),
      "",
      "A 2022-es 'shape_file_jaras/2022/jaras.shp' adatbázis csak a 2022-es választási",
      "és a 2019–2021-es exogén adatokat tartalmazza (hiányzik belőle pl. a",
      "FIDESZ18_A, N65_XAR18, POP18, SZJA_2018, GZDSZRV18 változó).",
      "",
      "Teendő a 2018-as elemzés futtatásához:",
      "  Helyezze el a 2018-as járási shapefile-t (pl. 'shape_file_jaras/2018/jaras.shp'),",
      "  majd futtassa újra ezt a scriptet."
    )
    capture_to_txt(
      file_path = file.path(out_dirs$txt, "00_hianyzo_2018_adatok.txt"),
      title     = "Fidesz–KDNP 2018 (Járás) – Hiányzó bemeneti adatjelzés",
      expr      = cat(paste(msg, collapse = "\n"), "\n")
    )
    return(invisible(NULL))
  }

  shp_2018_path <- abs_candidates[found_idx]
  gal_2018_path <- sub("\\.shp$", ".gal", shp_2018_path, ignore.case = TRUE)

  loaded18 <- load_jaras_data(shp_2018_path, convert_uni_to_pct = convert_uni_to_pct)
  jaras18_geo <- loaded18$geo
  jaras18     <- loaded18$data

  # Ha a 2018-as shapefile-ban esetleg még hiányozna az UNI_AR, a 2016-os
  # mikrocenzusból származó UNI_AR átemelhető a 2022-es shapefile-ból
  # (a dolgozat 4.4 pontja alapján mindkét évben ugyanaz a 2016-os végzettségi adat szerepel).
  if (!"UNI_AR" %in% names(jaras18)) {
    ref_path <- file.path(PROJECT_ROOT, ref_2022_shp)
    if (file.exists(ref_path)) {
      ref_loaded <- load_jaras_data(ref_path, convert_uni_to_pct = convert_uni_to_pct)
      ref_dt <- ref_loaded$data
      join_key <- intersect(c("POLY_ID", "JARASNEV", "JARASKOD"), intersect(names(jaras18), names(ref_dt)))[1]
      if (!is.na(join_key) && "UNI_AR" %in% names(ref_dt)) {
        lookup <- ref_dt[, c(join_key, "UNI_AR"), with = FALSE]
        jaras18_geo$UNI_AR <- lookup$UNI_AR[match(jaras18[[join_key]], lookup[[join_key]])]
        jaras18[, UNI_AR := jaras18_geo$UNI_AR]
        message("Megjegyzés: Az UNI_AR változó a 2016-os mikrocenzus alapján átemelve a 2022-es táblából (kulcs: ", join_key, ").")
      }
    }
  }

  # ----------------------------------------------------------------------------
  # 2. LÉPÉS: Queen típusú elsőfokú szomszédsági súlymátrix létrehozása
  # ----------------------------------------------------------------------------
  id_col_18 <- intersect(c("POLY_ID", "FIRST_JARA", "JARASNEV"), names(jaras18))[1]
  weights18 <- build_queen_weights(
    geo_sf        = jaras18_geo,
    gal_path      = if (file.exists(gal_2018_path)) gal_2018_path else NULL,
    region_id_col = id_col_18,
    style         = "W"
  )
  listw18 <- weights18$listw

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_adatok_es_sulymatrix.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – Adatbetöltés és Queen súlymátrix",
    expr      = {
      cat("Betöltött shapefile:", shp_2018_path, "\n")
      cat("Járások száma (N):", nrow(jaras18), "| Oszlopok száma:", ncol(jaras18), "\n")
      cat("Használt exogén egyetemi arány változó: UNI_AR\n\n")
      cat("--- Queen szomszédsági struktúra összegzése ---\n")
      print(summary(weights18$nb))
      if (!is.na(weights18$gal_identical)) {
        cat("\nGAL fájl ellenőrzés:", ifelse(weights18$gal_identical, "EGYEZIK a poly2nb(queen=TRUE) mátrixszal.", "ELTÉR!"), "\n")
      }
    }
  )

  # ----------------------------------------------------------------------------
  # 3. LÉPÉS: Alapmodell definiálása, OLS becslés és multikollinearitás
  # ----------------------------------------------------------------------------
  endogen_var18 <- "FIDESZ18_A"
  exogen_vars18 <- c("N65_XAR18", "UNI_AR", "POP18", "SZJA_2018", "GZDSZRV18")

  reg_prep18 <- prepare_regression_data(
    attr_dt     = jaras18,
    endogen_var = endogen_var18,
    exogen_vars = exogen_vars18,
    standardize = FALSE
  )
  reg_prep18_std <- prepare_regression_data(
    attr_dt     = jaras18,
    endogen_var = endogen_var18,
    exogen_vars = exogen_vars18,
    standardize = TRUE
  )

  ols_res18 <- run_ols_and_collinearity(
    reg_formula = reg_prep18$formula,
    data        = reg_prep18$data,
    exogen_data = reg_prep18$exogen_data
  )
  OLS18 <- ols_res18$model

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "02_ols_es_kollinearitas.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – OLS alapmodell és multikollinearitás",
    expr      = {
      cat("Modell egyenlet:", deparse(reg_prep18$formula), "\n")
      cat("Exogén változók:", paste(exogen_vars18, collapse = ", "), "\n\n")
      cat("--- Leíró statisztikák ---\n")
      print(summary(reg_prep18$data))
      cat("\n--- OLS becslés eredményei ---\n")
      print(ols_res18$summary)
      cat("\n--- VIF (Variancia Inflációs Faktor) ---\n")
      print(ols_res18$vif)
      cat("\n--- Kollinearitási diagnosztika (Tolerance, VIF, Condition Index) ---\n")
      print(ols_res18$coll_diag)
      cat("\n--- KMO (Kaiser–Meyer–Olkin) mutató ---\n")
      print(ols_res18$kmo)
    }
  )

  # ----------------------------------------------------------------------------
  # 4. LÉPÉS: Térbeli dependencia vizsgálata (Moran's I + lm.RStests)
  # ----------------------------------------------------------------------------
  spatial_tests18 <- run_spatial_dependence_tests(OLS18, listw18)

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "03_terbeli_dependencia_tesztek.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – Térbeli autokorreláció és LM/RS tesztek",
    expr      = {
      cat("--- Globális Moran's I teszt az OLS reziduálisokon ---\n")
      print(spatial_tests18$moran)
      cat("\n--- Rao's Score (LM) tesztek (spdep::lm.RStests) ---\n")
      print(spatial_tests18$rs_tests)
      cat("\nDöntési iránymutatás:\n  ", spatial_tests18$recommendation, "\n")
    }
  )

  # ----------------------------------------------------------------------------
  # 5. LÉPÉS: Mind az 5 térbeli modell becslése (SLX, SAR, SEM, SDEM, SDM)
  # ----------------------------------------------------------------------------
  suite18 <- fit_spatial_model_suite(
    reg_formula     = reg_prep18$formula,
    data            = reg_prep18$data,
    listw           = listw18,
    ols_model       = OLS18,
    compute_impacts = FALSE
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "04_terbeli_modellek_summary.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – SLX, SAR, SEM, SDEM, SDM összegzések",
    expr      = {
      for (m_name in c("SLX", "SAR", "SEM", "SDEM", "SDM")) {
        cat("\n============================================================\n")
        cat("MODELL:", m_name, "\n")
        cat("============================================================\n")
        m_obj <- suite18$models[[m_name]]
        if (is.null(m_obj)) {
          cat("HIBA:", suite18$errors[[m_name]], "\n")
        } else if (inherits(m_obj, "Sarlm")) {
          print(summary(m_obj, Nagelkerke = TRUE))
        } else {
          print(summary(m_obj))
        }
      }
    }
  )

  # ----------------------------------------------------------------------------
  # 6. LÉPÉS: Legjobb modell kiválasztása AIC és BIC alapján
  # ----------------------------------------------------------------------------
  capture_to_txt(
    file_path = file.path(out_dirs$txt, "05_modell_osszehasonlitas_AIC_BIC.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – Modell szelekció (AIC / BIC)",
    expr      = {
      print(suite18$ic_table, row.names = FALSE)
      cat("\nLegjobb modell AIC alapján:", suite18$best_aic, "\n")
      cat("Legjobb modell BIC alapján:", suite18$best_bic, "\n")
      cat("Választott fő modell (parszimónia és BIC szerint): SEM\n")
    }
  )
  utils::write.csv(
    suite18$ic_table,
    file.path(out_dirs$tables, "Fidesz_2018_AIC_BIC.csv"),
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  # Standardizált OLS és SEM modellek (összehasonlítható béta együtthatókhoz)
  OLS18_std <- stats::lm(reg_prep18_std$formula, data = reg_prep18_std$data)
  OLS18_std$call$formula <- reg_prep18_std$formula
  SEM18_std <- spatialreg::errorsarlm(reg_prep18_std$formula, data = reg_prep18_std$data, listw = listw18)
  SEM18_std$call$formula <- reg_prep18_std$formula

  # ----------------------------------------------------------------------------
  # 7. LÉPÉS: Kiválasztott SEM modell diagnosztikája és ábrák mentése
  # ----------------------------------------------------------------------------
  SEM18 <- suite18$models$SEM
  diag18 <- run_model_diagnostics(
    model       = SEM18,
    listw       = listw18,
    geo_sf      = jaras18_geo,
    endogen_var = endogen_var18,
    model_label = "Fidesz–KDNP 2018 (SEM)",
    plots_dir   = out_dirs$plots,
    file_prefix = "SEM18"
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "06_sem_modell_diagnosztika.txt"),
    title     = "Fidesz–KDNP 2018 (Járás) – SEM modell diagnosztika",
    expr      = {
      cat("--- Végső kiválasztott SEM18 modell összefoglalója ---\n")
      print(summary(SEM18, Nagelkerke = TRUE))
      cat("\n--- Standardizált SEM18 modell (béta súlyok) ---\n")
      print(summary(SEM18_std, Nagelkerke = TRUE))
      cat("\n--- Diagnosztikai próbák összesítő táblázata ---\n")
      print(diag18$summary_df, row.names = FALSE)
      cat("\n--- Részletes teszt kimenetek ---\n")
      print(diag18$bp)
      print(diag18$moran)
      print(diag18$ks)
      print(diag18$shapiro)
    }
  )

  invisible(list(
    year          = 2018L,
    geo           = jaras18_geo,
    data          = jaras18,
    weights       = weights18,
    reg_prep      = reg_prep18,
    reg_prep_std  = reg_prep18_std,
    ols           = ols_res18,
    ols_std       = OLS18_std,
    spatial_tests = spatial_tests18,
    suite         = suite18,
    sem           = SEM18,
    sem_std       = SEM18_std,
    diagnostics   = diag18,
    out_dirs      = out_dirs
  ))
}

# Automatikus futtatás, ha a scriptet önállóan indítják vagy source()-olják
if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_2018 <- run_fidesz_jaras_2018()
}
