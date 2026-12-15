# ==============================================================================
# 03_jaras_workflow.R
# Újrafelhasználható, paraméterezett járási térbeli ökonometriai munkafolyamat
# ------------------------------------------------------------------------------
# A Fidesz–KDNP véglegesített pipeline-ját általánosítja a többi endogén
# változócsoportra (Választási részvétel, Ellenzék, Mi Hazánk – Jobbik)
# kódduplikáció nélkül:
#   - Támogatja mind a `SEM` (`errorsarlm`), mind a `SAR` (`lagsarlm`) fő modellt
#   - Automatikusan választja ki a `BIC`-minimális modellt (`primary_model = "auto"`)
#   - Spillover-modell (pl. `SAR`) esetén szimulációs `spatialreg::impacts()`
#     számítást is végez a nyers és standardizált modellekre (helyes év-súlymátrixszal!)
#   - Minden kimenetet (TXT, CSV, PNG) a Fidesznél rögzített formátumban ment
# ==============================================================================

#' Egy adott év és endogén változó teljes járási elemzése
#'
#' @param year Évszám (`2018` vagy `2022`).
#' @param endogen_var Az endogén változó neve (pl. `"MGJL_LA"` vagy `"OSSZF_JOBB"`).
#' @param exogen_vars Exogén változónevek vektora.
#' @param topic_label Olvasható magyar témanév (pl. `"Választási részvétel 2022"`).
#' @param out_base Kimeneti alapmappa (alatta `txt/`, `tables/`, `plots/` jön létre).
#' @param file_prefix Fájlnév-előtag az ábrákhoz/CSV-khez (pl. `"SEM22"` vagy `"SAR18"`).
#' @param primary_model `"auto"` (BIC-alapú választás) vagy explicit `"SEM"`/`"SAR"`/`"SDM"`/`"SDEM"`.
#' @param derive_fn Opcionális függvény `function(geo_sf, attr_dt)` származtatott változókhoz (pl. `OSSZF_JOBB`).
#' @param shp_rel Relatív shapefile útvonal a projekt gyökerétől.
#' @param gal_rel Relatív GAL útvonal (validáláshoz).
#' @param convert_uni_to_pct Skálázza-e az `UNI_AR` [0, 1] arányt [0, 100] százalékpontra.
#' @param impacts_R `spatialreg::impacts()` szimulációs iterációk száma.
#' @param seed Véletlenszám-mag az `impacts()` szimulációhoz.
#' @param selection_mode `"fixed"` (alapértelmezett fix változószett), `"backward_bic"` vagy `"backward_aic"`.
#' @param candidate_vars Backward szelekcióhoz jelölt exogén változónevek vektora.
#' @param selection_opts Opcionális lista a `run_backward_variable_selection()` paramétereivel.
#' @param convert_edu_to_pct Skálázza-e az `ALT8_AR` és `KOZEP_AR` [0, 1] arányokat is [0, 100] skálára.
#' @return Strukturált lista az adatokkal, súlymátrixszal, modellekkel, tesztekkel, diagnosztikával.
run_jaras_year_analysis <- function(year,
                                    endogen_var,
                                    exogen_vars = NULL,
                                    topic_label,
                                    out_base,
                                    file_prefix = NULL,
                                    primary_model = "auto",
                                    derive_fn = NULL,
                                    shp_rel = NULL,
                                    gal_rel = NULL,
                                    convert_uni_to_pct = TRUE,
                                    impacts_R = 500,
                                    seed = 2022,
                                    selection_mode = c("fixed", "backward_bic", "backward_aic"),
                                    candidate_vars = NULL,
                                    selection_opts = list(),
                                    convert_edu_to_pct = FALSE) {
  selection_mode <- match.arg(selection_mode)
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)
  project_root <- find_project_root()

  if (is.null(shp_rel)) shp_rel <- sprintf("shape_file_jaras/%s/jaras.shp", year)
  if (is.null(gal_rel)) gal_rel <- sprintf("shape_file_jaras/%s/jaras.gal", year)
  shp_path <- file.path(project_root, shp_rel)
  gal_path <- file.path(project_root, gal_rel)

  # 1. Adatok beolvasása (sf logika) + opcionális származtatott változó
  loaded <- load_jaras_data(
    shp_path           = shp_path,
    convert_uni_to_pct = convert_uni_to_pct,
    convert_edu_to_pct = convert_edu_to_pct
  )
  geo_sf <- loaded$geo
  attr_dt <- loaded$data

  if (is.function(derive_fn)) {
    derived <- derive_fn(geo_sf, attr_dt)
    geo_sf  <- derived$geo
    attr_dt <- derived$data
  }

  # 1/b. Opcionális backward elimination változószelekció
  sel_res <- NULL
  if (!identical(selection_mode, "fixed")) {
    if (!exists("run_backward_variable_selection", mode = "function")) {
      stop("Backward szelekcióhoz be kell tölteni a 'codes/utils/04_backward_selection.R' modult.")
    }
    if (is.null(candidate_vars)) {
      candidate_vars <- get_jaras_backward_candidates(year)
    }
    crit <- if (identical(selection_mode, "backward_bic")) "bic" else "aic"
    sel_args <- c(
      list(
        attr_dt        = attr_dt,
        endogen_var    = endogen_var,
        candidate_vars = candidate_vars,
        criterion      = crit
      ),
      selection_opts
    )
    sel_res <- do.call(run_backward_variable_selection, sel_args)
    exogen_vars <- sel_res$selected_vars
    export_backward_selection_logs(
      sel_res = sel_res,
      out_txt = file.path(out_dirs$txt,    sprintf("00_backward_selection_log_%s.txt", year)),
      out_csv = file.path(out_dirs$tables, sprintf("backward_selection_log_%s.csv", year)),
      title   = paste0(topic_label, " – Backward elimination napló (", toupper(crit), ")")
    )
  } else if (is.null(exogen_vars) || length(exogen_vars) == 0L) {
    stop("Fix módban az `exogen_vars` paraméter megadása kötelező.")
  }

  # 2. Queen típusú szomszédsági súlymátrix és GAL-ellenőrzés
  id_col <- intersect(c("POLY_ID", "FIRST_JARA", "JARASNEV"), names(attr_dt))[1]
  weights <- build_queen_weights(
    geo_sf        = geo_sf,
    gal_path      = if (file.exists(gal_path)) gal_path else NULL,
    region_id_col = id_col,
    style         = "W"
  )
  listw <- weights$listw

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_adatok_es_sulymatrix.txt"),
    title     = paste0(topic_label, " (Járás) – Adatbetöltés és Queen súlymátrix"),
    expr      = {
      cat("Betöltött shapefile:", shp_path, "\n")
      cat("Járások száma (N):", nrow(attr_dt), "| Változók száma:", ncol(attr_dt), "\n")
      cat("Endogén változó:", endogen_var, "\n")
      cat("Exogén változók:", paste(exogen_vars, collapse = ", "), "\n")
      if ("UNI_AR_RAW" %in% names(attr_dt)) {
        cat("Skála-egységesítés: UNI_AR [0, 1] -> [0, 100] százalékpontra szorozva.\n")
      }
      cat("\n--- Queen szomszédsági struktúra (poly2nb, queen = TRUE) ---\n")
      print(summary(weights$nb))
      if (!is.na(weights$gal_identical)) {
        cat("\n--- GAL fájl (", gal_rel, ") egyezés-ellenőrzés ---\n", sep = "")
        cat("poly2nb és read.gal azonos szomszédsági hálót ad:", weights$gal_identical, "\n")
      }
    }
  )

  # 3. Alapmodell (OLS) és multikollinearitás (VIF, Condition Index, psych::KMO)
  reg_prep <- prepare_regression_data(
    attr_dt     = attr_dt,
    endogen_var = endogen_var,
    exogen_vars = exogen_vars,
    standardize = FALSE
  )
  reg_prep_std <- prepare_regression_data(
    attr_dt     = attr_dt,
    endogen_var = endogen_var,
    exogen_vars = exogen_vars,
    standardize = TRUE
  )

  ols_res <- run_ols_and_collinearity(
    reg_formula = reg_prep$formula,
    data        = reg_prep$data,
    exogen_data = reg_prep$exogen_data
  )
  ols_mod <- ols_res$model

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "02_ols_es_kollinearitas.txt"),
    title     = paste0(topic_label, " (Járás) – OLS alapmodell és multikollinearitás"),
    expr      = {
      cat("Modell egyenlet:", deparse(reg_prep$formula), "\n")
      cat("Exogén változók:", paste(exogen_vars, collapse = ", "), "\n\n")
      cat("--- Leíró statisztikák ---\n")
      print(summary(reg_prep$data))
      cat("\n--- OLS becslés eredményei ---\n")
      print(ols_res$summary)
      cat("\n--- VIF (Variancia Inflációs Faktor) ---\n")
      print(ols_res$vif)
      cat("\n--- Kollinearitási diagnosztika (Tolerance, VIF, Condition Index) ---\n")
      print(ols_res$coll_diag)
      cat("\n--- KMO (Kaiser–Meyer–Olkin) mintavételi megfelelőség ---\n")
      print(ols_res$kmo)
    }
  )

  # 4. Térbeli dependencia vizsgálata (Moran's I + spdep::lm.RStests)
  spatial_tests <- run_spatial_dependence_tests(ols_mod, listw)

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "03_terbeli_dependencia_tesztek.txt"),
    title     = paste0(topic_label, " (Járás) – Térbeli autokorreláció és RS/LM tesztek"),
    expr      = {
      cat("--- Globális Moran's I teszt az OLS reziduálisokon ---\n")
      print(spatial_tests$moran)
      cat("\n--- Rao's Score (LM) tesztek (spdep::lm.RStests) ---\n")
      print(spatial_tests$rs_tests)
      cat("\nDöntési iránymutatás:\n  ", spatial_tests$recommendation, "\n")
    }
  )

  # 5. Mind a 6 modell becslése (OLS, SLX, SAR, SEM, SDEM, SDM)
  suite <- fit_spatial_model_suite(
    reg_formula     = reg_prep$formula,
    data            = reg_prep$data,
    listw           = listw,
    ols_model       = ols_mod,
    compute_impacts = FALSE
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "04_terbeli_modellek_summary.txt"),
    title     = paste0(topic_label, " (Járás) – SLX, SAR, SEM, SDEM, SDM összegzések"),
    expr      = {
      for (m_nm in c("SLX", "SAR", "SEM", "SDEM", "SDM")) {
        cat("\n", paste(rep("=", 60), collapse = ""), "\n", sep = "")
        cat("MODELL:", m_nm, "\n")
        cat(paste(rep("=", 60), collapse = ""), "\n")
        m_obj <- suite$models[[m_nm]]
        if (is.null(m_obj)) {
          cat("HIBA:", suite$errors[[m_nm]], "\n")
        } else if (inherits(m_obj, "Sarlm")) {
          print(summary(m_obj, Nagelkerke = TRUE))
        } else {
          print(summary(m_obj))
        }
      }
    }
  )

  # 6. Legjobb modell kiválasztása AIC/BIC kritériumok alapján
  chosen_name <- if (identical(primary_model, "auto")) suite$best_bic else primary_model
  if (!chosen_name %in% names(suite$models) || is.null(suite$models[[chosen_name]])) {
    stop("A kiválasztott fő modell nem érhető el: ", chosen_name)
  }

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "05_modell_osszehasonlitas_AIC_BIC.txt"),
    title     = paste0(topic_label, " (Járás) – Modell szelekció (AIC / BIC)"),
    expr      = {
      print(suite$ic_table, row.names = FALSE)
      cat("\nLegjobb modell AIC alapján:", suite$best_aic, "\n")
      cat("Legjobb modell BIC alapján:", suite$best_bic, "\n")
      cat("Választott fő modell:", chosen_name, "\n")
    }
  )
  utils::write.csv(
    suite$ic_table,
    file.path(out_dirs$tables, paste0("AIC_BIC_", year, ".csv")),
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  # Standardizált OLS és választott fő térbeli modell becslése
  ols_std <- stats::lm(reg_prep_std$formula, data = reg_prep_std$data)
  ols_std$call$formula <- reg_prep_std$formula

  primary_mod <- suite$models[[chosen_name]]
  primary_std <- fit_spatial_by_name(chosen_name, reg_prep_std$formula, reg_prep_std$data, listw)

  # Spillover-modell (pl. SAR / SDM / SDEM / SLX) esetén direkt/indirekt/totál hatások
  imp_raw <- NULL
  imp_std <- NULL
  if (chosen_name %in% c("SAR", "SDM", "SDEM", "SLX")) {
    set.seed(seed)
    imp_raw <- spatialreg::impacts(primary_mod, listw = listw, R = impacts_R)
    set.seed(seed)
    imp_std <- spatialreg::impacts(primary_std, listw = listw, R = impacts_R)
  }

  # Együtthatók mentése CSV-be
  sm_primary <- if (inherits(primary_mod, "Sarlm")) {
    summary(primary_mod, Nagelkerke = TRUE)
  } else {
    summary(primary_mod)
  }
  coef_mat <- if (!is.null(sm_primary$Coef)) sm_primary$Coef else sm_primary$coefficients
  coef_df <- as.data.frame(coef_mat)
  coef_df$Valtozo <- rownames(coef_df)
  coef_df <- coef_df[, c("Valtozo", setdiff(names(coef_df), "Valtozo"))]
  utils::write.csv(
    coef_df,
    file.path(out_dirs$tables, paste0(chosen_name, "_", year, "_egyutthatok.csv")),
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  # 7. Kiválasztott fő modell diagnosztikája és külön mentett ábrák
  if (is.null(file_prefix)) {
    file_prefix <- paste0(chosen_name, substr(as.character(year), 3, 4))
  }
  diag_res <- run_model_diagnostics(
    model       = primary_mod,
    listw       = listw,
    geo_sf      = geo_sf,
    endogen_var = endogen_var,
    model_label = paste0(topic_label, " (", chosen_name, ")"),
    plots_dir   = out_dirs$plots,
    file_prefix = file_prefix
  )

  diag_txt <- paste0("06_", tolower(chosen_name), "_modell_diagnosztika.txt")
  capture_to_txt(
    file_path = file.path(out_dirs$txt, diag_txt),
    title     = paste0(topic_label, " (Járás) – ", chosen_name, " modell diagnosztika"),
    expr      = {
      cat("--- Végső kiválasztott ", chosen_name, " modell összefoglalója ---\n", sep = "")
      print(sm_primary)
      cat("\n--- Standardizált ", chosen_name, " modell (béta súlyok) ---\n", sep = "")
      print(if (inherits(primary_std, "Sarlm")) summary(primary_std, Nagelkerke = TRUE) else summary(primary_std))
      if (!is.null(imp_raw)) {
        cat("\n--- ", chosen_name, " hatások (direkt / indirekt / totál, R = ", impacts_R, ") – Nyers ---\n", sep = "")
        print(summary(imp_raw, zstats = TRUE, short = TRUE))
        cat("\n--- ", chosen_name, " hatások (direkt / indirekt / totál, R = ", impacts_R, ") – Standardizált ---\n", sep = "")
        print(summary(imp_std, zstats = TRUE, short = TRUE))
      }
      cat("\n--- Diagnosztikai próbák összesítő táblázata ---\n")
      print(diag_res$summary_df, row.names = FALSE)
      cat("\n--- Részletes teszt kimenetek ---\n")
      if (!is.null(diag_res$bp)) print(diag_res$bp)
      print(diag_res$moran)
      print(diag_res$ks)
      print(diag_res$shapiro)
    }
  )

  invisible(list(
    year          = year,
    endogen_var   = endogen_var,
    exogen_vars   = exogen_vars,
    selection     = sel_res,
    geo           = geo_sf,
    data          = attr_dt,
    weights       = weights,
    ols           = ols_res,
    ols_std       = ols_std,
    spatial_tests = spatial_tests,
    suite         = suite,
    primary_name  = chosen_name,
    primary       = primary_mod,
    primary_std   = primary_std,
    impacts_raw   = imp_raw,
    impacts_std   = imp_std,
    diagnostics   = diag_res,
    out_dirs      = out_dirs
  ))
}

#' Térbeli modell becslése típusnév szerint (`SEM`, `SAR`, `SDEM`, `SDM`, `SLX`)
#'
#' Biztosítja, hogy a visszaadott modell `$call$formula` mezője a kibontott
#' képletet tárolja (a `stargazer` kompatibilitásához).
fit_spatial_by_name <- function(model_name, reg_formula, data, listw) {
  switch(
    model_name,
    SEM  = run_spatial_fit_call("errorsarlm", reg_formula, data, listw),
    SAR  = run_spatial_fit_call("lagsarlm",   reg_formula, data, listw),
    SDEM = run_spatial_fit_call("errorsarlm", reg_formula, data, listw, list(etype = "emixed")),
    SDM  = run_spatial_fit_call("lagsarlm",   reg_formula, data, listw, list(type = "mixed")),
    SLX  = run_spatial_fit_call("lmSLX",      reg_formula, data, listw),
    stop("Ismeretlen térbeli modell típus: ", model_name)
  )
}

#' 2018 vs. 2022 összehasonlító modellpár (egységesített exogén névtérrel)
#'
#' @param res18 A 2018-as `run_jaras_year_analysis()` eredménye.
#' @param res22 A 2022-es `run_jaras_year_analysis()` eredménye.
#' @param topic_label Olvasható magyar témanév.
#' @param out_base Kimeneti alapmappa (`Egyben/`).
#' @param txt_prefix Kimeneti `.txt` fájlnév-előtag.
#' @param primary_model Opcionálisan kényszerített modellnév (`NULL` = `res22$primary_name`, `"per_year"` = évenkénti legjobb).
#' @param rename_map_18 A 2018 -> 2022 exogén átnevezési térkép.
#' @param impacts_R `spatialreg::impacts()` iterációszám spillover-modelleknél.
#' @param seed Véletlenszám-mag.
#' @param use_selected_exogen Ha TRUE, a 2018-as összevetés `res18$exogen_vars` változóit használja (eltérő változószettnél is).
#' @param allow_different_primary Ha TRUE, 2018 és 2022 külön fő modellt is használhat (`res18$primary_name` vs `res22$primary_name`).
#' @return Összehasonlító eredmény-lista (`aligned18`, `aligned22`, `impacts18_*`, `impacts22_*`, `out_dirs`).
run_jaras_egyben_pair <- function(res18,
                                  res22,
                                  topic_label,
                                  out_base,
                                  txt_prefix,
                                  primary_model = NULL,
                                  rename_map_18 = c(
                                    "N65_XAR18" = "N65_XAR21",
                                    "UNI_AR"    = "UNI_AR",
                                    "POP18"     = "POP21",
                                    "SZJA_2018" = "SZJA_2020",
                                    "GZDSZRV18" = "GZDSZRV21"
                                  ),
                                  impacts_R = 500,
                                  seed = 2022,
                                  use_selected_exogen = FALSE,
                                  allow_different_primary = FALSE) {
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)

  per_year_mode <- isTRUE(allow_different_primary) || identical(primary_model, "per_year")
  if (is.null(primary_model) || identical(primary_model, "per_year")) {
    primary_model <- if (!is.null(res22)) res22$primary_name else res18$primary_name
  }
  pm18 <- if (per_year_mode && !is.null(res18)) res18$primary_name else primary_model
  pm22 <- if (per_year_mode && !is.null(res22)) res22$primary_name else primary_model

  # 2018-as modellek közös (2022-es) exogén oszlopnevekre igazítva
  aligned18 <- NULL
  imp18_raw <- NULL
  imp18_std <- NULL
  if (!is.null(res18)) {
    exog18 <- if (isTRUE(use_selected_exogen)) res18$exogen_vars else names(rename_map_18)
    matched_keys <- intersect(names(rename_map_18), exog18)
    active_map18 <- if (length(matched_keys) > 0L) rename_map_18[matched_keys] else NULL

    prep18_raw <- prepare_regression_data(
      attr_dt       = res18$data,
      endogen_var   = res18$endogen_var,
      exogen_vars   = exog18,
      rename_exogen = active_map18,
      standardize   = FALSE
    )
    prep18_std <- prepare_regression_data(
      attr_dt       = res18$data,
      endogen_var   = res18$endogen_var,
      exogen_vars   = exog18,
      rename_exogen = active_map18,
      standardize   = TRUE
    )
    ols18_a <- stats::lm(prep18_raw$formula, data = prep18_raw$data)
    ols18_a$call$formula <- prep18_raw$formula
    ols18_as <- stats::lm(prep18_std$formula, data = prep18_std$data)
    ols18_as$call$formula <- prep18_std$formula
    sp18_a  <- fit_spatial_by_name(pm18, prep18_raw$formula, prep18_raw$data, res18$weights$listw)
    sp18_as <- fit_spatial_by_name(pm18, prep18_std$formula, prep18_std$data, res18$weights$listw)

    aligned18 <- list(OLS = ols18_a, OLS_std = ols18_as)
    aligned18[[pm18]]                <- sp18_a
    aligned18[[paste0(pm18, "_std")]] <- sp18_as
    aligned18$primary                <- sp18_a
    aligned18$primary_std            <- sp18_as
    aligned18$primary_name           <- pm18
    aligned18$exogen                 <- prep18_raw$exogen

    if (pm18 %in% c("SAR", "SDM", "SDEM", "SLX")) {
      set.seed(seed)
      imp18_raw <- spatialreg::impacts(sp18_a,  listw = res18$weights$listw, R = impacts_R)
      set.seed(seed)
      imp18_std <- spatialreg::impacts(sp18_as, listw = res18$weights$listw, R = impacts_R)
    }
  }

  # 2022-es modellek (saját res22$weights$listw súlymátrixszal!)
  aligned22 <- NULL
  imp22_raw <- NULL
  imp22_std <- NULL
  if (!is.null(res22)) {
    sp22_a <- if (identical(pm22, res22$primary_name)) {
      res22$primary
    } else {
      res22$suite$models[[pm22]]
    }
    sp22_as <- if (identical(pm22, res22$primary_name)) {
      res22$primary_std
    } else {
      prep22_std <- prepare_regression_data(res22$data, res22$endogen_var, res22$exogen_vars, standardize = TRUE)
      fit_spatial_by_name(pm22, prep22_std$formula, prep22_std$data, res22$weights$listw)
    }
    aligned22 <- list(OLS = res22$ols$model, OLS_std = res22$ols_std)
    aligned22[[pm22]]                <- sp22_a
    aligned22[[paste0(pm22, "_std")]] <- sp22_as
    aligned22$primary                <- sp22_a
    aligned22$primary_std            <- sp22_as
    aligned22$primary_name           <- pm22
    aligned22$exogen                 <- res22$exogen_vars

    if (identical(pm22, res22$primary_name)) {
      imp22_raw <- res22$impacts_raw
      imp22_std <- res22$impacts_std
    } else if (pm22 %in% c("SAR", "SDM", "SDEM", "SLX")) {
      set.seed(seed)
      imp22_raw <- spatialreg::impacts(sp22_a,  listw = res22$weights$listw, R = impacts_R)
      set.seed(seed)
      imp22_std <- spatialreg::impacts(sp22_as, listw = res22$weights$listw, R = impacts_R)
    }
  }

  model_tag <- if (identical(pm18, pm22)) pm18 else paste0(pm18, "_", pm22)
  title_tag <- if (identical(pm18, pm22)) pm18 else paste0(pm18, " (2018) és ", pm22, " (2022)")

  # Összegzés .txt
  capture_to_txt(
    file_path = file.path(out_dirs$txt, paste0("01_", txt_prefix, "_", model_tag, "_osszegzes.txt")),
    title     = paste0(topic_label, " (Járás) – 2018 vs. 2022 OLS és ", title_tag, " modellek összehasonlítása"),
    expr      = {
      if (!is.null(aligned18)) {
        cat("=== 2018-AS MODELLEK (", res18$endogen_var, ") ===\n", sep = "")
        cat("--- OLS18 (nyers) ---\n"); print(summary(aligned18$OLS))
        cat("\n--- OLS18 (standardizált) ---\n"); print(summary(aligned18$OLS_std))
        cat("\n--- ", pm18, "18 (nyers) ---\n", sep = "")
        print(summary(aligned18[[pm18]], Nagelkerke = TRUE))
        cat("\n--- ", pm18, "18 (standardizált) ---\n", sep = "")
        print(summary(aligned18[[paste0(pm18, "_std")]], Nagelkerke = TRUE))
      }
      if (!is.null(aligned22)) {
        cat("\n=== 2022-ES MODELLEK (", res22$endogen_var, ") ===\n", sep = "")
        cat("--- OLS22 (nyers) ---\n"); print(summary(aligned22$OLS))
        cat("\n--- OLS22 (standardizált) ---\n"); print(summary(aligned22$OLS_std))
        cat("\n--- ", pm22, "22 (nyers) ---\n", sep = "")
        print(summary(aligned22[[pm22]], Nagelkerke = TRUE))
        cat("\n--- ", pm22, "22 (standardizált) ---\n", sep = "")
        print(summary(aligned22[[paste0(pm22, "_std")]], Nagelkerke = TRUE))
      }
    }
  )

  # Diagnosztikai összevetés .txt
  capture_to_txt(
    file_path = file.path(out_dirs$txt, paste0("02_", txt_prefix, "_", model_tag, "_diagnosztika.txt")),
    title     = paste0(topic_label, " (Járás) – ", title_tag, " diagnosztikák összehasonlítása"),
    expr      = {
      if (!is.null(res18)) {
        cat("--- 2018 ", pm18, " diagnosztikák ---\n", sep = "")
        print(res18$diagnostics$summary_df, row.names = FALSE)
        cat("\n")
      }
      if (!is.null(res22)) {
        cat("--- 2022 ", pm22, " diagnosztikák ---\n", sep = "")
        print(res22$diagnostics$summary_df, row.names = FALSE)
      }
    }
  )

  invisible(list(
    primary_model    = primary_model,
    primary_model_18 = pm18,
    primary_model_22 = pm22,
    res18            = res18,
    res22            = res22,
    aligned18        = aligned18,
    aligned22        = aligned22,
    imp18_raw        = imp18_raw,
    imp18_std        = imp18_std,
    imp22_raw        = imp22_raw,
    imp22_std        = imp22_std,
    out_dirs         = out_dirs
  ))
}

#' Több LISA elemzés futtatása és GeoDa összevetés egyetlen témára
#'
#' @param specs Lista elem-listákból: `year`, `var_name`, `prefix`, `label_hu`,
#'   opcionálisan `geoda_col`, `derive_fn`.
#' @param out_base Kimeneti `LISA/` mappa.
#' @param nsim Permutációk száma.
#' @param alpha Szignifikanciaszint.
#' @param seed Véletlenszám-mag.
run_jaras_lisa_specs <- function(specs,
                                 out_base,
                                 nsim = 9999,
                                 alpha = 0.05,
                                 seed = 2022) {
  out_dirs <- init_output_dirs(out_base)
  project_root <- find_project_root()

  # Évenként csak egyszer olvassuk be a shapefile-t és építjük a súlymátrixot
  cache <- list()
  results <- list()

  for (sp in specs) {
    yr_key <- as.character(sp$year)
    if (is.null(cache[[yr_key]])) {
      shp_p <- file.path(project_root, sprintf("shape_file_jaras/%s/jaras.shp", yr_key))
      gal_p <- file.path(project_root, sprintf("shape_file_jaras/%s/jaras.gal", yr_key))
      ld <- load_jaras_data(shp_p, convert_uni_to_pct = TRUE)
      id_c <- intersect(c("POLY_ID", "JARASNEV", "FIRST_JARA"), names(ld$data))[1]
      wt <- build_queen_weights(
        geo_sf        = ld$geo,
        gal_path      = if (file.exists(gal_p)) gal_p else NULL,
        region_id_col = id_c,
        style         = "W"
      )
      cache[[yr_key]] <- list(loaded = ld, weights = wt)
    }

    geo_use <- cache[[yr_key]]$loaded$geo
    dt_use  <- cache[[yr_key]]$loaded$data
    if (is.function(sp$derive_fn)) {
      drv <- sp$derive_fn(geo_use, dt_use)
      geo_use <- drv$geo
      dt_use  <- drv$data
    }

    lisa_obj <- run_lisa_export_suite(
      geo_sf   = geo_use,
      var_name = sp$var_name,
      listw    = cache[[yr_key]]$weights$listw,
      out_dirs = out_dirs,
      prefix   = sp$prefix,
      label_hu = sp$label_hu,
      nsim     = nsim,
      alpha    = alpha,
      seed     = seed
    )

    if (!is.null(sp$geoda_col) && sp$geoda_col %in% names(dt_use)) {
      geoda_labels <- c("0" = "Not Significant", "1" = "High-High", "2" = "Low-Low",
                        "3" = "Low-High", "4" = "High-Low")
      geoda_orig <- factor(geoda_labels[as.character(dt_use[[sp$geoda_col]])],
                           levels = levels(lisa_obj$sf$lisa_cluster))
      conf_mat <- table(R_szamitas = lisa_obj$sf$lisa_cluster, GeoDa_orig = geoda_orig)
      egyezes_pct <- 100 * sum(diag(conf_mat)) / sum(conf_mat)

      capture_to_txt(
        file_path = file.path(out_dirs$txt, paste0(sp$prefix, "_LISA_geoda_osszevetes.txt")),
        title     = paste0(sp$label_hu, " LISA – R vs. eredeti GeoDa (", sp$geoda_col, ") összevetés"),
        expr      = {
          print(conf_mat)
          cat(sprintf("\nTeljes egyezés: %d / %d járás (%.2f%%)\n",
                      sum(diag(conf_mat)), sum(conf_mat), egyezes_pct))
          cat("Megjegyzés: Az esetleges határeseti eltérések a Monte Carlo permutáció\n",
              "véletlen szórásából fakadnak a p ≈ 0.05 határérték közelében.\n")
        }
      )
    }

    results[[sp$prefix]] <- lisa_obj
  }

  invisible(list(results = results, out_dirs = out_dirs))
}

#' Egységes magyar kovariát-címkék a publikációs táblázatokhoz (outReg_ver2)
default_jaras_covariate_labels <- function() {
  c(
    "(Intercept)" = "Constant",
    "N65_XAR21"   = "65 év felettiek aránya",
    "UNI_AR"      = "Felsőfokú végzettségűek aránya",
    "POP21"       = "Lakónépesség száma",
    "SZJA_2020"   = "1 főre jutó SZJA adóalap 1000 forintban",
    "GZDSZRV21"   = "Gazdasági szervezetek száma 1000 főre"
  )
}

#' 2018-as Jobbik nélküli pszeudo-összefogás (`OSSZF_JOBB`) számítása
#'
#' Az 5 ellenzéki párt 2018-as listás arányának összegéből képezve
#' (`MSZP18_LA + DK18_LA + LMP18_LA + MOMENT18_A + EGYUTT18_A`).
add_osszf_jobb_col <- function(geo_sf, attr_dt) {
  party_cols <- c("MSZP18_LA", "DK18_LA", "LMP18_LA", "MOMENT18_A", "EGYUTT18_A")
  missing <- setdiff(party_cols, names(attr_dt))
  if (length(missing) > 0) {
    stop("Hiányzó 2018-as pártoszlop(ok) az OSSZF_JOBB számításhoz: ", paste(missing, collapse = ", "))
  }
  vals <- rowSums(as.data.frame(attr_dt[, ..party_cols]), na.rm = FALSE)
  geo_sf$OSSZF_JOBB <- as.numeric(vals)
  dt_copy <- data.table::copy(attr_dt)
  dt_copy[, OSSZF_JOBB := as.numeric(vals)]
  list(geo = geo_sf, data = dt_copy)
}
