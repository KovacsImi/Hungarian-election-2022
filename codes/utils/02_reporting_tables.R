# ==============================================================================
# 02_reporting_tables.R
# Formázott regressziós és illeszkedési (AIC/BIC) táblázatok exportálása stargazerrel
# ------------------------------------------------------------------------------
# Elvek:
#   - Az előre megírt, széles körben használt `stargazer` és `broom` csomagokra
#     épül (saját HTML/csillagozó kód helyett).
#   - Programatikusan olvassa ki a Nagelkerke pszeudo-R2, Lambda/Rho, AIC és BIC
#     mutatókat a becsült modellekből (nincsenek kézzel beégetett konstansok).
#   - Kezeli mind az `lm`, mind a `spatialreg::Sarlm` modelleket (`coef`/`se`/`p`
#     biztonsági adapterrel arra az esetre, ha a `stargazer` verzió nem ismeri
#     fel közvetlenül a modern `spatialreg` S3 `Sarlm` osztályát).
# ==============================================================================

#' Ellenőrzi, hogy a stargazer közvetlenül elfogad-e egy adott modellobjektumot
#' @keywords internal
can_stargazer_handle_directly <- function(model) {
  ok <- tryCatch({
    utils::capture.output(stargazer::stargazer(model, type = "text"))
    TRUE
  }, error = function(e) FALSE)
  isTRUE(ok)
}

#' Sarlm objektumhoz stargazer-kompatibilis lm helyettesítő váz készítése
#' (a tényleges becsléseket, SE-ket és p-értékeket a broom::tidy adja át)
#' @keywords internal
prepare_stargazer_inputs <- function(models_named) {
  n_mod <- length(models_named)
  sg_models <- vector("list", n_mod)
  coef_ovr  <- vector("list", n_mod)
  se_ovr    <- vector("list", n_mod)
  p_ovr     <- vector("list", n_mod)

  for (i in seq_len(n_mod)) {
    m <- models_named[[i]]
    if (inherits(m, "Sarlm") && !can_stargazer_handle_directly(m)) {
      # broom::tidy() kinyeri a regressziós együtthatókat (lambda/rho nélkül)
      td <- broom::tidy(m)
      td_beta <- td[!td$term %in% c("lambda", "rho"), , drop = FALSE]

      # Stargazer vázként egy azonos képletű lm objektum szolgál, amelyet
      # az add.lines és a coef/se/p felülírások tesznek pontos Sarlm-táblává
      vars_rhs <- setdiff(td_beta$term, "(Intercept)")
      dep_nm <- all.vars(stats::formula(m))[1]
      dummy_df <- as.data.frame(m$X[, intersect(vars_rhs, colnames(m$X)), drop = FALSE])
      dummy_df[[dep_nm]] <- as.numeric(m$y)
      dummy_lm <- stats::lm(stats::reformulate(vars_rhs, response = dep_nm), data = dummy_df)

      sg_models[[i]] <- dummy_lm
      coef_ovr[[i]]  <- stats::setNames(td_beta$estimate, td_beta$term)
      se_ovr[[i]]    <- stats::setNames(td_beta$std.error, td_beta$term)
      p_ovr[[i]]     <- stats::setNames(td_beta$p.value, td_beta$term)
    } else {
      sg_models[[i]] <- m
      td <- broom::tidy(m)
      td_beta <- td[!td$term %in% c("lambda", "rho"), , drop = FALSE]
      coef_ovr[[i]]  <- stats::setNames(td_beta$estimate, td_beta$term)
      se_ovr[[i]]    <- stats::setNames(td_beta$std.error, td_beta$term)
      p_ovr[[i]]     <- stats::setNames(td_beta$p.value, td_beta$term)
    }
  }

  list(
    models = sg_models,
    coef   = coef_ovr,
    se     = se_ovr,
    p      = p_ovr
  )
}

#' Többmodell-összehasonlító regressziós tábla összeállítása és exportálása stargazerrel
#'
#' @param models_named Nevezett lista `lm` / `Sarlm` modellekből.
#' @param covariate_labels Nevezett karaktervektor (`változó_név = "Magyar címke"`).
#' @param out_html HTML fájl elérési útja.
#' @param out_txt TXT fájl elérési útja.
#' @param out_csv Opcionális CSV fájl elérési útja (broom::tidy alapon).
#' @param title Táblázat címe.
#' @param digits Tizedesjegyek száma.
#' @param dep_var_labels Opcionális függő változó fejlécek.
#' @return Láthatatlanul visszaadja a `broom::tidy()` alapú összesített `data.frame`-et.
export_regression_comparison_table <- function(models_named,
                                               covariate_labels,
                                               out_html,
                                               out_txt,
                                               out_csv = NULL,
                                               title = "Regressziós modellek összehasonlítása",
                                               digits = 2,
                                               dep_var_labels = NULL) {
  if (!requireNamespace("stargazer", quietly = TRUE)) {
    stop(
      "A táblázatgeneráláshoz a 'stargazer' csomag szükséges. ",
      "Telepítés R-ben: install.packages('stargazer')"
    )
  }
  if (!requireNamespace("broom", quietly = TRUE)) {
    stop("A modelladatok kinyeréséhez a 'broom' csomag szükséges.")
  }
  if (length(models_named) == 0) stop("Üres modell-lista.")

  dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)

  # Programatikus modell-illeszkedési mutatók (Nagelkerke R2, Lambda/Rho, R2, AIC, BIC, N)
  stats_list <- lapply(models_named, extract_model_fit_stats)
  fmt_num <- function(x, d = digits) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))

  add_lines <- list(
    c("Nagelkerke R2",     vapply(stats_list, function(s) fmt_num(s$nagelkerke_r2), character(1))),
    c("Lambda / Rho",      vapply(stats_list, function(s) fmt_num(s$spatial_param_value), character(1))),
    c("R2",                vapply(stats_list, function(s) fmt_num(s$r2), character(1))),
    c("Korrigalt R2",      vapply(stats_list, function(s) fmt_num(s$adj_r2), character(1))),
    c("AIC",               vapply(models_named, function(m) fmt_num(stats::AIC(m), 1), character(1))),
    c("BIC",               vapply(models_named, function(m) fmt_num(stats::BIC(m), 1), character(1))),
    c("Megfigyelesek (N)", vapply(models_named, function(m) as.character(stats::nobs(m)), character(1)))
  )

  # Covariate címkék sorrendje (Constant/Intercept az élen, utána a magyarázó változók)
  ordered_terms <- names(covariate_labels)
  cov_labels_vec <- unname(covariate_labels)

  sg_prep <- prepare_stargazer_inputs(models_named)
  common_args <- list(
    title            = title,
    column.labels    = names(models_named),
    covariate.labels = cov_labels_vec,
    order            = paste0("^", gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", setdiff(ordered_terms, "(Intercept)")), "$"),
    add.lines        = add_lines,
    coef             = sg_prep$coef,
    se               = sg_prep$se,
    p                = sg_prep$p,
    intercept.top    = TRUE,
    intercept.bottom = FALSE,
    no.space         = TRUE,
    star.cutoffs     = c(0.05, 0.01, 0.001),
    omit.stat        = c("all"),
    digits           = digits,
    digits.extra     = 3,
    align            = TRUE
  )
  if (!is.null(dep_var_labels)) {
    common_args$dep.var.labels <- dep_var_labels
  }

  # 1. HTML export stargazerrel
  do.call(
    stargazer::stargazer,
    c(sg_prep$models, common_args, list(type = "html", out = out_html))
  )

  # 2. TXT export stargazerrel
  txt_lines <- utils::capture.output(
    do.call(
      stargazer::stargazer,
      c(sg_prep$models, common_args, list(type = "text", out = out_txt))
    )
  )
  cat(paste(txt_lines, collapse = "\n"), "\n")

  # 3. Opcionális CSV export broom::tidy segítségével
  tidy_all <- data.table::rbindlist(
    lapply(names(models_named), function(nm) {
      dt <- data.table::as.data.table(broom::tidy(models_named[[nm]]))
      dt[, model := nm]
      dt
    }),
    fill = TRUE
  )
  if (!is.null(out_csv)) {
    dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(tidy_all, out_csv)
  }

  invisible(as.data.frame(tidy_all))
}

#' AIC/BIC modellválasztási tábla exportálása stargazerrel (HTML/TXT) + CSV
#'
#' @param ic_df AIC/BIC összehasonlító data.frame.
#' @param out_html HTML fájl útja.
#' @param out_txt TXT fájl útja.
#' @param out_csv CSV fájl útja.
#' @param title Táblázat címe.
export_ic_comparison_table <- function(ic_df,
                                       out_html,
                                       out_txt,
                                       out_csv = NULL,
                                       title = "Térbeli modellek illeszkedése (AIC / BIC)") {
  if (!requireNamespace("stargazer", quietly = TRUE)) {
    stop(
      "Az AIC/BIC tábla exportálásához a 'stargazer' csomag szükséges. ",
      "Telepítés R-ben: install.packages('stargazer')"
    )
  }

  dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)

  df_clean <- as.data.frame(ic_df)

  stargazer::stargazer(
    df_clean,
    summary  = FALSE,
    rownames = FALSE,
    digits   = 2,
    title    = title,
    type     = "html",
    out      = out_html
  )

  txt_lines <- utils::capture.output(
    stargazer::stargazer(
      df_clean,
      summary  = FALSE,
      rownames = FALSE,
      digits   = 2,
      title    = title,
      type     = "text",
      out      = out_txt
    )
  )
  cat(paste(txt_lines, collapse = "\n"), "\n")

  if (!is.null(out_csv)) {
    dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(df_clean, out_csv)
  }

  invisible(df_clean)
}
