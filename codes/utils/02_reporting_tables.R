# ==============================================================================
# 02_reporting_tables.R
# Formázott regressziós és illeszkedési (AIC/BIC) táblázatok exportálása stargazerrel
# ------------------------------------------------------------------------------
# Elvek:
#   - Közvetlenül a `stargazer::stargazer()` és `broom::tidy()` csomagokra épül
#     (saját HTML-, csillagozó vagy eval() segédkód nélkül).
#   - A `stargazer` 5.2+ natívan támogatja az `lm` és `spatialreg::Sarlm`
#     (`errorsarlm`, `lagsarlm`) modellek listában történő átadását.
#   - Programatikusan olvassa ki a Nagelkerke pszeudo-R2, Lambda/Rho, R2, AIC,
#     BIC és N mutatókat (nincsenek kézzel beégetett konstansok).
# ==============================================================================

#' Többmodell-összehasonlító regressziós tábla exportálása stargazerrel
#'
#' @param models_named Nevezett lista `lm` / `Sarlm` modellekből.
#' @param covariate_labels Nevezett karaktervektor (`változó_név = "Magyar címke"`).
#' @param out_html HTML fájl elérési útja.
#' @param out_txt TXT fájl elérési útja.
#' @param out_csv Opcionális CSV fájl elérési útja (`broom::tidy()` alapon).
#' @param title Táblázat címe.
#' @param digits Tizedesjegyek száma.
#' @param dep_var_labels Opcionális függő változó fejlécek.
#' @param column_labels Opcionális oszlopcímkék (pl. `"Standardizált"` jelölések).
#' @param report A `stargazer(..., report = ...)` formátuma (alapértelmezetten `"vc*"` standard hibák nélkül).
#' @param omit_stat A táblázat aljáról elhagyandó statisztikák (`stargazer` `omit.stat`).
#' @return Láthatatlanul visszaadja a `broom::tidy()` alapú összesített `data.frame`-et.
export_regression_comparison_table <- function(models_named,
                                               covariate_labels,
                                               out_html,
                                               out_txt,
                                               out_csv = NULL,
                                               title = "Regressziós modellek",
                                               digits = 2,
                                               dep_var_labels = NULL,
                                               column_labels = names(models_named),
                                               report = "vc*",
                                               omit_stat = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")) {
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

  # Programatikus modell-illeszkedési mutatók (Nagelkerke R2 és dinamikus Lambda/Rho – outReg_ver2 elrendezés)
  stats_list <- lapply(models_named, extract_model_fit_stats)
  fmt_num <- function(x, d = digits) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
  sp_names <- unique(stats::na.omit(vapply(stats_list, function(s) s$spatial_param_name, character(1))))

  add_lines <- list(
    c("Nagelkerke R2", vapply(stats_list, function(s) fmt_num(s$nagelkerke_r2), character(1)))
  )
  if (length(sp_names) == 0L) {
    add_lines[[length(add_lines) + 1L]] <- c("Lambda", rep("", length(stats_list)))
  } else if (length(sp_names) == 1L) {
    add_lines[[length(add_lines) + 1L]] <- c(
      sp_names,
      vapply(stats_list, function(s) fmt_num(s$spatial_param_value), character(1))
    )
  } else {
    # Vegyes térbeli modelleknél (pl. 2018 SAR + 2022 SEM) külön sor készül Rho és Lambda számára
    for (sp_nm in sp_names) {
      row_vals <- vapply(stats_list, function(s) {
        if (!is.na(s$spatial_param_name) && identical(s$spatial_param_name, sp_nm)) {
          fmt_num(s$spatial_param_value)
        } else {
          ""
        }
      }, character(1))
      add_lines[[length(add_lines) + 1L]] <- c(sp_nm, row_vals)
    }
  }

  # A stargazer:::.model.identify() a model$call[[1]] nevét szó szerint ellenőrzi
  # ("lm()", "errorsarlm()", "lagsarlm()"), a `pkg::` névtér-előtagot nem ismeri fel.
  # Helyi másolaton eltávolítjuk a névtér-előtagot, `SlX` osztályt `"lm"`-re normalizáljuk,
  # és biztosítjuk a konkrét `~` képletet.
  caller_env <- parent.frame()
  sg_mods <- lapply(seq_along(models_named), function(idx) {
    m <- models_named[[idx]]
    if (inherits(m, "SlX")) {
      class(m) <- "lm"
      if (!is.null(m$call)) m$call[[1]] <- as.name("lm")
    }
    if (!is.null(m$call)) {
      fn_txt <- sub("^.*::+", "", paste(deparse(m$call[[1]]), collapse = ""))
      m$call[[1]] <- as.name(fn_txt)
      f_obj <- m$call$formula
      if (!is.null(f_obj) && !inherits(f_obj, "formula")) {
        if (!is.null(m$terms)) {
          m$call$formula <- stats::formula(m$terms)
        } else {
          resolved <- tryCatch(eval(f_obj, envir = caller_env), error = function(e) NULL)
          if (inherits(resolved, "formula")) {
            m$call$formula <- resolved
          } else if (!is.null(m$X)) {
            rhs <- setdiff(colnames(m$X), "(Intercept)")
            resp_fallback <- paste0("Y", idx)
            m$call$formula <- stats::reformulate(rhs, response = resp_fallback)
          }
        }
      }
    }
    m
  })

  # Csak a modellekben ténylegesen szereplő magyarázó változókat soroljuk fel, így az
  # eltérő változószetteknél (pl. backward elimination) sem csúsznak el a stargazer sorcímkék.
  # A `lag.<var>` tagokhoz automatikusan kiegészítjük a magyar címkéket az alapváltozóból.
  present_rhs <- setdiff(
    unique(unlist(lapply(sg_mods, function(m) names(stats::coef(m))))),
    c("(Intercept)", "rho", "lambda")
  )
  ordered_rhs <- intersect(setdiff(names(covariate_labels), "(Intercept)"), present_rhs)
  extra_rhs   <- setdiff(present_rhs, ordered_rhs)
  all_rhs     <- c(ordered_rhs, extra_rhs)

  escape_rx <- function(x) gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", x)
  # A `order` paraméterben szerepeltetjük a `^Constant$` mintát is, különben a stargazer
  # a listán kívül eső Konstans sort a táblázat legaljára sorolja (felülírva az intercept.top-ot).
  row_order <- c("^Constant$", paste0("^", escape_rx(all_rhs), "$"))
  rhs_labels <- vapply(all_rhs, function(nm) {
    if (nm %in% names(covariate_labels)) {
      gsub("_", " ", unname(covariate_labels[[nm]]))
    } else if (grepl("^lag\\.", nm)) {
      base_nm <- sub("^lag\\.", "", nm)
      base_lab <- if (base_nm %in% names(covariate_labels)) unname(covariate_labels[[base_nm]]) else gsub("_", " ", base_nm)
      paste0(gsub("_", " ", base_lab), " (térbeli lag, W·X)")
    } else {
      gsub("_", " ", nm)
    }
  }, character(1))
  intercept_label <- if ("(Intercept)" %in% names(covariate_labels)) {
    unname(covariate_labels[["(Intercept)"]])
  } else {
    "Konstans (Intercept)"
  }
  cov_labels_ordered <- unname(c(intercept_label, rhs_labels))
  dep_labels_arg <- if (is.null(dep_var_labels)) NA else dep_var_labels

  export_sg <- function(out_type, out_path) {
    utils::capture.output(
      stargazer::stargazer(
        sg_mods,
        title            = title,
        dep.var.labels   = dep_labels_arg,
        column.labels    = column_labels,
        covariate.labels = cov_labels_ordered,
        order            = row_order,
        add.lines        = add_lines,
        intercept.top    = TRUE,
        intercept.bottom = FALSE,
        no.space         = TRUE,
        se               = NULL,
        report           = report,
        star.cutoffs     = c(0.05, 0.01, 0.001),
        omit.stat        = omit_stat,
        digits           = digits,
        digits.extra     = 3,
        align            = TRUE,
        type             = out_type,
        out              = out_path
      )
    )
  }

  export_sg("html", out_html)
  txt_lines <- export_sg("text", out_txt)
  cat(paste(txt_lines, collapse = "\n"), "\n")

  # 3. Opcionális strukturált CSV export broom::tidy() segítségével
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

#' Önálló UTF-8 HTML fájl írása kableExtra objektumból (beágyazott lightable.css)
#'
#' @param kb `knitr_kable` / `kableExtra` objektum.
#' @param out_html Kimeneti HTML fájl útvonala.
#' @param title HTML `<title>` értéke.
write_kable_standalone_html <- function(kb, out_html, title = "Táblázat") {
  css_path <- system.file("lightable-0.0.1/lightable.css", package = "kableExtra")
  css_txt <- if (nzchar(css_path) && file.exists(css_path)) {
    paste(readLines(css_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  } else {
    ""
  }
  html_doc <- c(
    "<!DOCTYPE html>",
    "<html lang=\"hu\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    paste0("<title>", title, "</title>"),
    paste0("<style>\n", css_txt, "\nbody { margin: 24px; }\n</style>"),
    "</head>",
    "<body>",
    as.character(kb),
    "</body>",
    "</html>"
  )
  con_html <- file(out_html, open = "wt", encoding = "UTF-8")
  tryCatch(
    writeLines(html_doc, con = con_html, useBytes = FALSE),
    finally = close(con_html)
  )
  invisible(out_html)
}

#' AIC/BIC modellválasztási tábla exportálása kableExtra (HTML) és stargazer (TXT) + CSV segítségével
#'
#' @param ic_df AIC/BIC összehasonlító data.frame.
#' @param out_html HTML fájl útja.
#' @param out_txt TXT fájl útja.
#' @param out_csv CSV fájl útja.
#' @param title Táblázat címe.
#' @param digits Kerekítési tizedesjegyek száma (alapértelmezetten `0`, egész szám).
#' @param highlight_model Opcionálisan kiemelendő modell neve (pl. `"SEM"` vagy `"SAR"`).
#' @param highlight_bg A kiemelt sor háttérszíne HTML-ben.
#' @param highlight_color A kiemelt sor betűszíne HTML-ben.
#' @param note_text Opcionális lábjegyzet szöveg HTML-ben.
export_ic_comparison_table <- function(ic_df,
                                       out_html,
                                       out_txt,
                                       out_csv = NULL,
                                       title = "Térbeli modellek illeszkedése (AIC / BIC)",
                                       digits = 0,
                                       highlight_model = NULL,
                                       highlight_bg = "#E8F1FA",
                                       highlight_color = "#0B3C5D",
                                       note_text = NULL) {
  if (!requireNamespace("stargazer", quietly = TRUE)) {
    stop(
      "Az AIC/BIC tábla exportálásához a 'stargazer' csomag szükséges. ",
      "Telepítés R-ben: install.packages('stargazer')"
    )
  }

  dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)

  df_clean <- as.data.frame(ic_df)
  for (col_nm in names(df_clean)) {
    if (is.numeric(df_clean[[col_nm]])) {
      df_clean[[col_nm]] <- if (digits == 0) {
        as.integer(round(df_clean[[col_nm]], 0))
      } else {
        round(df_clean[[col_nm]], digits)
      }
    }
  }

  # 1. HTML export kableExtra::kable_classic() + row_spec() segítségével (önálló UTF-8 HTML)
  if (requireNamespace("knitr", quietly = TRUE) && requireNamespace("kableExtra", quietly = TRUE)) {
    kb <- knitr::kable(
      df_clean,
      format      = "html",
      caption     = title,
      row.names   = FALSE,
      align       = c("l", rep("r", max(0L, ncol(df_clean) - 1L))),
      format.args = list(big.mark = ",")
    ) |>
      kableExtra::kable_classic(full_width = FALSE, html_font = "Cambria")

    if (!is.null(highlight_model) && length(highlight_model) > 0 && any(nzchar(highlight_model))) {
      model_col <- intersect(c("Models", "Model"), names(df_clean))[1]
      if (!is.na(model_col)) {
        hl_rows <- which(as.character(df_clean[[model_col]]) %in% highlight_model)
        if (length(hl_rows) > 0) {
          fn_txt <- if (!is.null(note_text)) {
            note_text
          } else {
            paste0("A kiválasztott térbeli modell (BIC alapján): ", paste(highlight_model, collapse = " / "), ".")
          }
          kb <- kb |>
            kableExtra::row_spec(hl_rows, bold = TRUE, background = highlight_bg, color = highlight_color) |>
            kableExtra::footnote(
              general       = fn_txt,
              general_title = "Megjegyzés: "
            )
        }
      }
    }

    write_kable_standalone_html(kb, out_html, title = title)
  } else {
    utils::capture.output(
      stargazer::stargazer(
        df_clean,
        summary  = FALSE,
        rownames = FALSE,
        digits   = digits,
        title    = title,
        type     = "html",
        out      = out_html
      )
    )
  }

  # 2. TXT export stargazerrel
  txt_lines <- utils::capture.output(
    stargazer::stargazer(
      df_clean,
      summary  = FALSE,
      rownames = FALSE,
      digits   = digits,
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

#' Numerikus effektus-érték formázása szignifikancia-csillagokkal
#'
#' Kisméretű (pl. 1 főnyi népességhez tartozó) együtthatókat több tizedesjeggyel
#' jelenít meg, hogy ne váljanak félrevezetően `0.00`-vá.
format_impact_val <- function(est, pval = NULL, digits = 2) {
  fmt_one <- function(x) {
    if (is.na(x)) return("")
    ax <- abs(x)
    if (ax == 0 || ax >= 0.01) {
      formatC(x, format = "f", digits = digits)
    } else if (ax >= 0.0001) {
      formatC(x, format = "f", digits = 4)
    } else {
      formatC(x, format = "f", digits = 6)
    }
  }
  stars_one <- function(p) {
    if (is.null(p) || is.na(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01)  return("**")
    if (p < 0.05)  return("*")
    ""
  }
  vapply(seq_along(est), function(i) {
    p <- if (!is.null(pval)) pval[i] else NA_real_
    paste0(fmt_one(est[i]), stars_one(p))
  }, character(1))
}

#' Térbeli modell spillover hatásainak (`impacts()`) biztonságos kiszámítása
#'
#' @param model Becsült `Sarlm` / `SlX` / `lm` modell.
#' @param model_name `"OLS"`, `"SLX"`, `"SAR"`, `"SEM"`, `"SDEM"`, `"SDM"`.
#' @param listw `listw` térbeli súlymátrix.
#' @param R Szimulációs iterációk száma (`SAR` és `SDM` esetén).
#' @param seed Véletlenszám-mag.
#' @param trs Opcionális `spatialreg::trW()` nyomelem-vektor (nagy `N`-nél gyors szimulációhoz).
#' @return `LagImpact` / `WXimpact` objektum, vagy `NULL` (`OLS` / `SEM`).
compute_model_impacts <- function(model, model_name, listw, R = 500, seed = 2022, trs = NULL) {
  if (is.null(model) || !model_name %in% c("SLX", "SAR", "SDEM", "SDM")) {
    return(NULL)
  }
  tryCatch(
    {
      if (model_name %in% c("SLX", "SDEM")) {
        spatialreg::impacts(model)
      } else {
        set.seed(seed)
        if (!is.null(trs)) {
          spatialreg::impacts(model, tr = trs, R = R)
        } else {
          spatialreg::impacts(model, listw = listw, R = R)
        }
      }
    },
    error = function(e) NULL
  )
}

#' `spatialreg::impacts()` objektum rendezett táblázattá alakítása
#'
#' Támogatja mind a `LagImpact` (`SAR`, `SDM`), mind a `WXimpact` (`SLX`, `SDEM`)
#' objektumokat.
#'
#' @param imp_obj `impacts()` kimenet (`LagImpact` vagy `WXimpact`).
#' @param var_labels Nevezett karaktervektor (`változónév = "Magyar címke"`).
#' @return `data.frame` direkt, indirekt, totál értékekkel, SE-, z- és p-értékekkel.
extract_impacts_df <- function(imp_obj, var_labels = NULL) {
  sm <- summary(imp_obj, zstats = TRUE, short = TRUE)
  if (inherits(imp_obj, "WXimpact") || is.null(sm$res)) {
    raw_names    <- sub("\\s+dy/dx$", "", rownames(sm$mat))
    direct_est   <- as.numeric(sm$mat[, "Direct"])
    indirect_est <- as.numeric(sm$mat[, "Indirect"])
    total_est    <- as.numeric(sm$mat[, "Total"])
  } else {
    raw_names    <- sub("\\s+dy/dx$", "", attr(sm, "bnames"))
    first_col_vec <- function(x) {
      if (is.matrix(x) || is.data.frame(x)) as.numeric(x[, 1]) else as.numeric(x)
    }
    direct_est   <- first_col_vec(sm$res$direct)
    indirect_est <- first_col_vec(sm$res$indirect)
    total_est    <- first_col_vec(sm$res$total)
  }

  labels <- if (!is.null(var_labels)) {
    ifelse(raw_names %in% names(var_labels), unname(var_labels[raw_names]), raw_names)
  } else {
    raw_names
  }

  data.frame(
    Variable    = raw_names,
    Valtozo     = labels,
    Direct      = direct_est,
    Indirect    = indirect_est,
    Total       = total_est,
    Direct_SE   = as.numeric(sm$semat[, "Direct"]),
    Indirect_SE = as.numeric(sm$semat[, "Indirect"]),
    Total_SE    = as.numeric(sm$semat[, "Total"]),
    Direct_z    = as.numeric(sm$zmat[, "Direct"]),
    Indirect_z  = as.numeric(sm$zmat[, "Indirect"]),
    Total_z     = as.numeric(sm$zmat[, "Total"]),
    Direct_p    = as.numeric(sm$pzmat[, "Direct"]),
    Indirect_p  = as.numeric(sm$pzmat[, "Indirect"]),
    Total_p     = as.numeric(sm$pzmat[, "Total"]),
    stringsAsFactors = FALSE
  )
}

#' Két év (pl. 2018 és 2022) SAR `impacts()` összehasonlító tábla exportálása
#'
#' @param imp18 2018-as `impacts()` objektum.
#' @param imp22 2022-es `impacts()` objektum.
#' @param var_labels Nevezett karaktervektor (`változónév = "Magyar címke"`).
#' @param out_html HTML kimeneti fájl útja.
#' @param out_txt TXT kimeneti fájl útja.
#' @param out_csv CSV kimeneti fájl útja (hosszú formátum, SE/z/p adatokkal).
#' @param title Táblázat címe.
#' @param group_labels 2 elemű fejlécvektor (pl. `c("Jobbik 2018", "Mi Hazánk 2022")`).
#' @param digits Alapértelmezett tizedesjegyek száma.
export_sar_impacts_comparison_table <- function(imp18,
                                                imp22,
                                                var_labels,
                                                out_html,
                                                out_txt,
                                                out_csv = NULL,
                                                title = "SAR modell effektek (direkt, indirekt, totál)",
                                                group_labels = c("2018", "2022"),
                                                digits = 2) {
  dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)

  df18 <- extract_impacts_df(imp18, var_labels = var_labels)
  df22 <- extract_impacts_df(imp22, var_labels = var_labels)

  # Összevont megjelenítő tábla (2018 direkt/indirekt/totál | 2022 direkt/indirekt/totál)
  display_df <- data.frame(
    `Változó`    = df18$Valtozo,
    `direkt`     = format_impact_val(df18$Direct,   df18$Direct_p,   digits = digits),
    `indirekt`   = format_impact_val(df18$Indirect, df18$Indirect_p, digits = digits),
    `totál`      = format_impact_val(df18$Total,    df18$Total_p,    digits = digits),
    `direkt `    = format_impact_val(df22$Direct,   df22$Direct_p,   digits = digits),
    `indirekt `  = format_impact_val(df22$Indirect, df22$Indirect_p, digits = digits),
    `totál `     = format_impact_val(df22$Total,    df22$Total_p,    digits = digits),
    check.names  = FALSE,
    stringsAsFactors = FALSE
  )

  # 1. HTML (kableExtra csoportosított fejléc – a dolgozat 14. és 15. táblázatának mintájára)
  if (requireNamespace("knitr", quietly = TRUE) && requireNamespace("kableExtra", quietly = TRUE)) {
    header_spec <- c(" " = 1)
    header_spec[group_labels[1]] <- 3
    header_spec[group_labels[2]] <- 3

    kb <- knitr::kable(
      display_df,
      format    = "html",
      caption   = title,
      row.names = FALSE,
      col.names = c("Változó", "direkt", "indirekt", "totál", "direkt", "indirekt", "totál"),
      align     = c("l", rep("r", 6))
    ) |>
      kableExtra::kable_classic(full_width = FALSE, html_font = "Cambria") |>
      kableExtra::add_header_above(header_spec) |>
      kableExtra::footnote(
        general       = "Szimulációs p-értékek (R = 500): *p<0.05; **p<0.01; ***p<0.001. A nagyon kis abszolút értékű nyers együtthatók (pl. lakónépesség) több tizedesjeggyel szerepelnek.",
        general_title = "Megjegyzés: "
      )

    write_kable_standalone_html(kb, out_html, title = title)
  } else {
    utils::capture.output(
      stargazer::stargazer(display_df, summary = FALSE, rownames = FALSE, title = title, type = "html", out = out_html)
    )
  }

  # 2. TXT (áttekinthető összefoglaló + szimulációs z/p statisztikák)
  capture_to_txt(
    file_path = out_txt,
    title     = title,
    expr      = {
      cat(sprintf("Csoportok: %s | %s\n", group_labels[1], group_labels[2]))
      cat("Megjegyzés: *p<0.05; **p<0.01; ***p<0.001 (szimulált p-értékek alapján).\n\n")
      print(display_df, row.names = FALSE)
      cat("\n--- Részletes szimulációs kimenet (", group_labels[1], ") ---\n", sep = "")
      print(summary(imp18, zstats = TRUE, short = TRUE))
      cat("\n--- Részletes szimulációs kimenet (", group_labels[2], ") ---\n", sep = "")
      print(summary(imp22, zstats = TRUE, short = TRUE))
    }
  )

  # 3. CSV (teljes pontosságú hosszú tábla mindkét évre)
  df18_out <- cbind(Group = group_labels[1], df18)
  df22_out <- cbind(Group = group_labels[2], df22)
  csv_df <- rbind(df18_out, df22_out)
  if (!is.null(out_csv)) {
    dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(csv_df, out_csv)
  }

  invisible(list(display = display_df, data = csv_df))
}
