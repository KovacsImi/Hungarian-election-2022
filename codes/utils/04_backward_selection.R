# ==============================================================================
# 04_backward_selection.R
# Általános, többlépcsős backward elimination változószelekciós modul
# ------------------------------------------------------------------------------
# Feladata:
#   - Az előre rögzített 5 változó helyett adatvezérelt változószelekciót
#     végez a járási választási és KSH exogén jelöltlistákon (2018 és 2022 külön).
#   - Megőrzi a többi pipeline visszafelé kompatibilitását: a `03_jaras_workflow.R`
#     csak `selection_mode = "backward_bic" / "backward_aic"` esetén hívja meg.
#   - Automatikus adattisztítás és kollinearitás-feloldás:
#       1. Hiányzó, nem numerikus, NA-t tartalmazó vagy konstans oszlopok kizárása
#       2. Tökéletes lineáris függőség (`stats::alias()`) feloldása
#       3. Extrém korreláció (`|r| >= max_cor`, alapértelmezetten 0.98) feloldása
#       4. Numerikus kvázi-alias (`VIF > 1e4`, pl. kerekített faktorok) eltávolítása
#       5. Backward elimination (`stats::step`, BIC `k = log(n)` vagy AIC `k = 2`)
#       6. Iteratív VIF-szűrés (`VIF < 5`)
#       7. Iteratív szignifikancia-tisztítás (`p < 0.05`)
# ==============================================================================

#' Járási backward elimination tisztított exogén jelöltlisták (2018 és 2022)
#'
#' Kizárva: minden részvételi arány, minden más párt eredménye és a GeoDa LISA
#' klaszterkódok (`*_CL`, `LISA_CL`).
#'
#' @param year Évszám (`2018` vagy `2022`).
#' @return Karaktervektor a jelölt változónevekkel.
get_jaras_backward_candidates <- function(year) {
  yr <- as.character(year)
  if (identical(yr, "2018")) {
    return(c(
      "POP18", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR18", "N18_29AR18", "N30_39AR18", "N40_49AR18", "N50_64AR18", "N65_XAR18",
      "GZDSZRV18", "DOCTOR", "KORMABYN", "STADIONYN", "MUNKNEL18", "KOZFOG18",
      "DOCTOR1000", "SZJA_2018", "MUNKA180", "UNI", "ALT8", "KOZEP",
      "ALT8_AR", "KOZEP_AR", "UNI_AR", "TERULET_KM", "OSSZ_ADO", "IPAR_ADO",
      "IDEGFOR_AD", "JOV_ADO", "KIADAS", "SZOC_ADO", "KOLCSONTOR", "ONK_FIZETE",
      "GAZD_SZERV", "KORLATORT_", "RESZVENYTA", "VALLALKOZA", "ONALLO_VAL",
      "OSTERMELOK", "LIBRARY", "CINEMA", "MUSEUM", "THEATER", "ISM_PROG",
      "CULT_PROG", "HOSPITAL_B", "FAMILY_CEN", "NURSING_HO", "PSZICH_HOM",
      "ADDICT_HOM", "PHARMACY", "JAR_HIV_IN", "OKMANY_IR_", "FIREFIGHTE",
      "BANK_IN", "MENT__LL_I", "OSSZ_ADO_A", "OSSZ_ADO_2", "IPAR_ADO_A",
      "IDEGFOR_A2", "JOV_ADO_AR", "KIADAS_ARA", "SZOC_ADO_A", "KOLCSONTO2",
      "ONK_FIZET2", "FAC_ONKORM", "FAC_ONKOR2", "FAC_GAZDSZ", "FAC_OSTERM",
      "FAC_KULT1", "FAC_KULT2", "FAC_EGESZS", "FAC_EGESZ2", "FAC_INTEZ1",
      "FAC_INTEZ2", "ALLASKER", "KOZFOG", "SZJA_JOV_A", "SZJAMUNK", "CULT_1000",
      "KOZSEG2", "VAROS2", "VAROS3", "GASARANY", "KOZSEGARAN", "VAROSARANY"
    ))
  }
  if (identical(yr, "2022")) {
    return(c(
      "POP21", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR21", "N18_29AR21", "N30_39AR21", "N40_49AR21", "N50_64AR21", "N65_XAR21",
      "MUNKA180", "KORMABYN", "STADIONYN", "DOCTOR", "DOCTOR1000", "GZDSZRV21",
      "SZJA_2020", "KOZFOG21", "MUNKNEL21", "UNI", "ALT8", "KOZEP",
      "ALT8_AR", "KOZEP_AR", "UNI_AR", "KOZMUNKA", "MUNKA365", "GAZFUTES",
      "GAZFOGY", "USZODAYN", "ALLNEP19", "SZJA", "SZJA1000", "KULTREND10",
      "ISMRESZ100", "CIVIL", "NONPROFIT", "GZDSZRV100", "POPULATION"
    ))
  }
  stop("Ismeretlen év a jelöltlistához: ", year)
}

#' Kanonikus prioritási sorrend alias / |r| >= 0.98 döntetlenekhez
default_backward_priority_vars <- function() {
  c(
    "N65_XAR18", "N65_XAR21", "UNI_AR", "POP18", "POP21", "SZJA_2018", "SZJA_2020",
    "GZDSZRV18", "GZDSZRV21", "MUNKNEL18", "MUNKNEL21", "KOZFOG18", "KOZFOG21",
    "DOCTOR1000", "MUNKA180",
    "N0_17AR18", "N0_17AR21", "N18_29AR18", "N18_29AR21",
    "N50_64AR18", "N50_64AR21", "N30_39AR18", "N30_39AR21", "N40_49AR18", "N40_49AR21",
    "KOZEP_AR", "ALT8_AR", "KORMABYN", "STADIONYN", "DOCTOR", "UNI", "KOZEP", "ALT8"
  )
}

#' Évpáros változóátnevezési térkép (2018 -> egységesített 2022-es névtér)
default_year_pair_rename_map_18 <- function() {
  c(
    "N65_XAR18"  = "N65_XAR21",
    "UNI_AR"     = "UNI_AR",
    "POP18"      = "POP21",
    "SZJA_2018"  = "SZJA_2020",
    "GZDSZRV18"  = "GZDSZRV21",
    "MUNKNEL18"  = "MUNKNEL21",
    "KOZFOG18"   = "KOZFOG21",
    "N0_17AR18"  = "N0_17AR21",
    "N18_29AR18" = "N18_29AR21",
    "N30_39AR18" = "N30_39AR21",
    "N40_49AR18" = "N40_49AR21",
    "N50_64AR18" = "N50_64AR21"
  )
}

#' Átfogó magyar változócímke-szótár publikációs táblázatokhoz
jaras_full_covariate_labels <- function() {
  c(
    "(Intercept)" = "Constant",
    # Közös / egységesített évpárok (2018 és 2022)
    "N65_XAR21"   = "65 év felettiek aránya",
    "UNI_AR"      = "Felsőfokú végzettségűek aránya",
    "POP21"       = "Lakónépesség száma",
    "SZJA_2020"   = "1 főre jutó SZJA adóalap 1000 forintban",
    "GZDSZRV21"   = "Gazdasági szervezetek száma 1000 főre",
    "MUNKNEL21"   = "Nyilvántartott álláskeresők száma 1000 főre",
    "KOZFOG21"    = "Közfoglalkoztatottak száma 1000 főre",
    "MUNKA180"    = "180 napon túli álláskeresők száma 1000 főre",
    "DOCTOR1000"  = "Háziorvosok száma 1000 főre",
    "N0_17AR21"   = "0–17 évesek aránya",
    "N18_29AR21"  = "18–29 évesek aránya",
    "N30_39AR21"  = "30–39 évesek aránya",
    "N40_49AR21"  = "40–49 évesek aránya",
    "N50_64AR21"  = "50–64 évesek aránya",
    "KOZEP_AR"    = "Középfokú végzettségűek aránya",
    "ALT8_AR"     = "8 általános iskolát végzettek aránya",
    "KORMABYN"    = "Kormányablakok száma (db)",
    "STADIONYN"   = "Sportcsarnokok, sportlétesítmények száma (db)",
    "DOCTOR"      = "Háziorvosok száma (fő)",
    "UNI"         = "Egyetemet végzettek száma (fő)",
    "KOZEP"       = "Középiskolát végzettek száma (fő)",
    "ALT8"        = "8 általánost végzettek száma (fő)",
    # Csak 2018-as adatbázisban szereplő jelöltek
    "TERULET_KM"  = "Járás területe (km²)",
    "RESZVENYTA"  = "Részvénytársaságok száma (db)",
    "PHARMACY"    = "Közforgalmú gyógyszertárak száma (db)",
    "LIBRARY"     = "Települési könyvtárak száma (db)",
    "MUSEUM"      = "Múzeumok száma (db)",
    "CINEMA"      = "Mozik száma (db)",
    "FIREFIGHTE"  = "Tűzoltóságok száma (db)",
    "KOZFOG"      = "Közfoglalkoztatottak száma (fő)",
    "OSTERMELOK"  = "Mezőgazdasági őstermelők száma (db)",
    "SZOC_ADO"    = "Szociális adó",
    "OSSZ_ADO_2"  = "Önkormányzati összes adóbevétel / fő",
    "IPAR_ADO_A"  = "Iparűzési adóbevétel / fő",
    "FAC_KULT2"   = "Kulturális alapellátás faktor 2",
    "VAROS3"      = "Kisvárosok száma (db)",
    # Csak 2022-es adatbázisban szereplő jelöltek
    "CIVIL"       = "Civil szervezetek száma (db)",
    "NONPROFIT"   = "Nonprofit szervezetek száma (db)",
    "USZODAYN"    = "Uszoda, fürdő, gyógyfürdő száma (db)",
    "KULTREND10"  = "Kulturális rendezvények résztvevői 1000 főre",
    "ISMRESZ100"  = "Ismeretterjesztő rendezvények résztvevői 1000 főre",
    "GAZFUTES"    = "Gázfűtési fogyasztók száma (db)",
    "GAZFOGY"     = "Háztartási gázfogyasztók száma (db)",
    "MUNKA365"    = "Egy éven túli álláskeresők száma 1000 főre",
    "SZJA"        = "SZJA adóalapot képező jövedelem (Ft)",
    "SZJA1000"    = "1 főre jutó SZJA adóalap 1000 Ft-ban (2019)"
  )
}

#' Többlépcsős backward elimination változószelekció OLS alapon
#'
#' @param attr_dt Adattábla (`data.table` / `data.frame`).
#' @param endogen_var Az endogén változó neve.
#' @param candidate_vars Jelölt exogén változónevek vektora.
#' @param criterion `"bic"` (`k = log(n)`) vagy `"aic"` (`k = 2`).
#' @param max_cor Extrém korrelációs küszöb (`|r| >= max_cor`).
#' @param near_alias_vif Numerikus kvázi-alias küszöb (`VIF > near_alias_vif`).
#' @param max_vif Végső iteratív VIF-határ (`VIF < max_vif`).
#' @param alpha_prune Végső p-érték szűrési határ (`p < alpha_prune`; NULL = kihagyva).
#' @param priority_vars Védett változónevek sorrendje döntetlen esetére.
#' @param log_aic_comparison Készüljön-e AIC összehasonlító szelekció is naplózásra.
#' @return Strukturált lista a kiválasztott változókkal, naplóval és végső OLS-szel.
run_backward_variable_selection <- function(attr_dt,
                                            endogen_var,
                                            candidate_vars,
                                            criterion = c("bic", "aic"),
                                            max_cor = 0.98,
                                            near_alias_vif = 1e4,
                                            max_vif = 5,
                                            alpha_prune = 0.05,
                                            priority_vars = default_backward_priority_vars(),
                                            log_aic_comparison = TRUE) {
  criterion <- match.arg(criterion)
  dt <- data.table::as.data.table(data.table::copy(attr_dt))
  cands <- unique(candidate_vars)

  rank_var <- function(v) {
    p <- match(v, priority_vars)
    ifelse(is.na(p), 99999L, as.integer(p))
  }

  log_rows <- list()
  append_log <- function(stage, action, var_name, reason, metric = NA_real_) {
    log_rows[[length(log_rows) + 1L]] <<- data.frame(
      Stage    = stage,
      Action   = action,
      Variable = var_name,
      Metric   = round(as.numeric(metric), 4),
      Reason   = reason,
      stringsAsFactors = FALSE
    )
  }

  # 1. Alap tisztítás: hiányzó / nem numerikus / NA / konstans oszlopok kizárása
  keep <- character()
  for (v in cands) {
    if (!v %in% names(dt)) {
      append_log("1_alap_tisztitas", "dropped", v, "Nem szerepel az adatbázisban")
    } else if (!is.numeric(dt[[v]])) {
      append_log("1_alap_tisztitas", "dropped", v, paste0("Nem numerikus oszlop (", class(dt[[v]])[1], ")"))
    } else if (anyNA(dt[[v]])) {
      n_na <- sum(is.na(dt[[v]]))
      append_log("1_alap_tisztitas", "dropped", v, sprintf("Hiányzó (NA) értékek: %d / %d", n_na, nrow(dt)), n_na)
    } else if (length(unique(dt[[v]])) <= 1L) {
      append_log("1_alap_tisztitas", "dropped", v, "Konstans (zéró variancia)")
    } else {
      keep <- c(keep, v)
    }
  }
  if (length(keep) == 0L) stop("Nem maradt használható numerikus jelölt változó!")

  # Kanonikus prioritási sorrend: a védett változók állnak elöl, hogy alias-szűrésnél megmaradjanak
  keep <- keep[order(rank_var(keep), seq_along(keep))]
  n_after_clean <- length(keep)

  # 2. Tökéletes lineáris függőség (stats::alias) feloldása
  repeat {
    m_tmp <- stats::lm(stats::reformulate(keep, response = endogen_var), data = dt)
    al <- stats::alias(m_tmp)$Complete
    if (is.null(al) || nrow(al) == 0L) break
    drop_v <- rownames(al)[nrow(al)]
    append_log("2_alias", "dropped", drop_v, "Tökéletes lineáris függőség (stats::alias)")
    keep <- setdiff(keep, drop_v)
  }
  n_after_alias <- length(keep)

  # 3. Extrém páronkénti korreláció (|r| >= max_cor) feloldása
  repeat {
    if (length(keep) <= 1L) break
    cm <- abs(stats::cor(as.data.frame(dt[, ..keep])))
    diag(cm) <- 0
    mx <- max(cm, na.rm = TRUE)
    if (!is.finite(mx) || mx < max_cor) break
    idx <- which(cm == mx, arr.ind = TRUE)[1, ]
    v1 <- colnames(cm)[idx[1]]
    v2 <- colnames(cm)[idx[2]]
    r1 <- rank_var(v1)
    r2 <- rank_var(v2)
    drop_v <- if (r1 != r2) {
      if (r1 > r2) v1 else v2
    } else if (mean(cm[v1, ]) >= mean(cm[v2, ])) {
      v1
    } else {
      v2
    }
    other_v <- if (identical(drop_v, v1)) v2 else v1
    append_log(
      "3_korrelacio", "dropped", drop_v,
      sprintf("Extrém páronkénti korreláció %s változóval (|r| = %.4f >= %.2f)", other_v, mx, max_cor),
      mx
    )
    keep <- setdiff(keep, drop_v)
  }
  n_after_cor <- length(keep)

  # 4. Numerikus kvázi-alias feloldása (pl. kerekített faktorok, 6. korcsoport-arány)
  repeat {
    if (length(keep) <= 1L) break
    m_tmp <- stats::lm(stats::reformulate(keep, response = endogen_var), data = dt)
    vv <- car::vif(m_tmp)
    max_v <- max(vv, na.rm = TRUE)
    if (!is.finite(max_v) || max_v <= near_alias_vif) break
    top_cands <- names(vv[vv >= 0.5 * max_v])
    drop_v <- top_cands[order(-rank_var(top_cands), -vv[top_cands])][1]
    append_log(
      "4_kvazi_alias", "dropped", drop_v,
      sprintf("Numerikus kvázi-alias a teljes modellben (VIF = %.1f > %.0f)", vv[drop_v], near_alias_vif),
      vv[drop_v]
    )
    keep <- setdiff(keep, drop_v)
  }
  n_after_near_alias <- length(keep)

  # 5. Backward elimination (BIC vagy AIC)
  df_mod <- as.data.frame(dt[, c(endogen_var, keep), with = FALSE])
  m_full <- stats::lm(stats::reformulate(keep, response = endogen_var), data = df_mod)
  k_pen <- if (identical(criterion, "bic")) log(nrow(df_mod)) else 2
  m_step <- stats::step(m_full, direction = "backward", k = k_pen, trace = 0)
  cur <- setdiff(names(stats::coef(m_step)), "(Intercept)")

  step_dropped <- setdiff(keep, cur)
  for (dv in step_dropped) {
    append_log(
      paste0("5_backward_", criterion), "dropped", dv,
      sprintf("Backward elimination (%s, k = %.2f) kiejtette", toupper(criterion), k_pen)
    )
  }
  n_after_step <- length(cur)

  aic_comp_vars <- NULL
  if (isTRUE(log_aic_comparison)) {
    k_alt <- if (identical(criterion, "bic")) 2 else log(nrow(df_mod))
    m_alt <- stats::step(m_full, direction = "backward", k = k_alt, trace = 0)
    aic_comp_vars <- setdiff(names(stats::coef(m_alt)), "(Intercept)")
  }

  # 6. Iteratív VIF-szűrés (VIF < max_vif)
  while (length(cur) > 1L) {
    mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
    vv <- car::vif(mc)
    if (max(vv, na.rm = TRUE) < max_vif) break
    dv <- names(which.max(vv))
    append_log(
      "6_vif_szures", "dropped", dv,
      sprintf("Iteratív VIF-szűrés (VIF = %.2f >= %.1f)", vv[dv], max_vif),
      vv[dv]
    )
    cur <- setdiff(cur, dv)
  }
  n_after_vif <- length(cur)

  # 7. Végső iteratív p-érték tisztítás (p < alpha_prune)
  if (!is.null(alpha_prune) && is.finite(alpha_prune)) {
    while (length(cur) > 1L) {
      mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
      sm <- summary(mc)$coefficients
      rhs_rows <- setdiff(rownames(sm), "(Intercept)")
      pvals <- sm[rhs_rows, "Pr(>|t|)"]
      if (max(pvals, na.rm = TRUE) < alpha_prune) break
      dv <- names(which.max(pvals))
      append_log(
        "7_p_ertek_tisztitas", "dropped", dv,
        sprintf("Nem szignifikáns OLS együttható (p = %.4f >= %.2f)", pvals[dv], alpha_prune),
        pvals[dv]
      )
      cur <- setdiff(cur, dv)
    }
  }

  # Végső OLS és kollinearitási mutatók
  final_formula <- stats::reformulate(cur, response = endogen_var)
  final_ols <- stats::lm(final_formula, data = df_mod)
  final_ols$call$formula <- final_formula
  final_vif <- if (length(cur) > 1L) car::vif(final_ols) else NULL
  final_coll <- if (length(cur) > 1L) olsrr::ols_coll_diag(final_ols) else NULL

  sm_final <- summary(final_ols)$coefficients
  for (sv in cur) {
    p_fin <- if (sv %in% rownames(sm_final)) sm_final[sv, "Pr(>|t|)"] else NA_real_
    v_fin <- if (!is.null(final_vif) && sv %in% names(final_vif)) final_vif[[sv]] else NA_real_
    append_log(
      "8_vegleges", "selected", sv,
      sprintf("Bent maradt (VIF = %.2f, OLS p = %.4f)", v_fin, p_fin),
      p_fin
    )
  }

  log_df <- data.table::rbindlist(log_rows, fill = TRUE)

  list(
    endogen_var        = endogen_var,
    criterion          = criterion,
    selected_vars      = cur,
    formula            = final_formula,
    candidate_pool     = keep,
    aic_comparison     = aic_comp_vars,
    final_ols          = final_ols,
    final_vif          = final_vif,
    final_coll_diag    = final_coll,
    log_df             = as.data.frame(log_df),
    counts             = list(
      raw             = length(cands),
      after_clean     = n_after_clean,
      after_alias     = n_after_alias,
      after_cor       = n_after_cor,
      after_near_alias = n_after_near_alias,
      after_step      = n_after_step,
      after_vif       = n_after_vif,
      final           = length(cur)
    )
  )
}

#' Backward elimination szelekciós napló exportálása UTF-8 TXT és CSV fájlba
#'
#' @param sel_res `run_backward_variable_selection()` kimenete.
#' @param out_txt TXT fájl útvonala.
#' @param out_csv CSV fájl útvonala.
#' @param title Naplócím.
export_backward_selection_logs <- function(sel_res,
                                           out_txt,
                                           out_csv,
                                           title = "Backward elimination változószelekciós napló") {
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(sel_res$log_df, out_csv)

  cnt <- sel_res$counts
  alt_label <- if (identical(sel_res$criterion, "bic")) "AIC" else "BIC"

  capture_to_txt(
    file_path = out_txt,
    title     = title,
    expr      = {
      cat("Endogén változó:", sel_res$endogen_var, "\n")
      cat("Fő szelekciós kritérium:", toupper(sel_res$criterion), "\n")
      cat(sprintf(
        "Lépcsőzetes szűrés (változószám): Nyers (%d) -> Tisztított (%d) -> Alias-mentes (%d) -> Korreláció-szűrt (%d) -> Kvázi-alias (%d) -> Step %s (%d) -> VIF<5 (%d) -> Végső (%d)\n\n",
        cnt$raw, cnt$after_clean, cnt$after_alias, cnt$after_cor,
        cnt$after_near_alias, toupper(sel_res$criterion), cnt$after_step,
        cnt$after_vif, cnt$final
      ))
      cat("Kiválasztott végső exogén változók (", cnt$final, " db):\n  ",
          paste(sel_res$selected_vars, collapse = ", "), "\n\n", sep = "")
      if (!is.null(sel_res$aic_comparison)) {
        cat("Összehasonlító ", alt_label, " step() kimenet (", length(sel_res$aic_comparison), " db):\n  ",
            paste(sel_res$aic_comparison, collapse = ", "), "\n\n", sep = "")
      }
      cat("--- Végső OLS modell összegzése ---\n")
      print(summary(sel_res$final_ols))
      if (!is.null(sel_res$final_vif)) {
        cat("\n--- Végső VIF értékek ---\n")
        print(sel_res$final_vif)
      }
      if (!is.null(sel_res$final_coll_diag)) {
        cat("\n--- Végső Condition Index / kollinearitás ---\n")
        print(sel_res$final_coll_diag)
      }
      cat("\n--- Teljes kizárási / megtartási napló ---\n")
      print(sel_res$log_df, row.names = FALSE)
    }
  )

  invisible(sel_res$log_df)
}
