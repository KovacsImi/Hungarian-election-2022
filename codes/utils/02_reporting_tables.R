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

  # Programatikus modell-illeszkedési mutatók (Nagelkerke R2 és Lambda – outReg_ver2 elrendezés)
  stats_list <- lapply(models_named, extract_model_fit_stats)
  fmt_num <- function(x, d = digits) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))

  add_lines <- list(
    c("Nagelkerke R2", vapply(stats_list, function(s) fmt_num(s$nagelkerke_r2), character(1))),
    c("Lambda",        vapply(stats_list, function(s) fmt_num(s$spatial_param_value), character(1)))
  )

  ordered_rhs <- setdiff(names(covariate_labels), "(Intercept)")
  # A `order` paraméterben szerepeltetjük a `^Constant$` mintát is, különben a stargazer
  # a listán kívül eső Konstans sort a táblázat legaljára sorolja (felülírva az intercept.top-ot).
  row_order <- c("^Constant$", paste0("^", ordered_rhs, "$"))
  cov_labels_ordered <- if ("(Intercept)" %in% names(covariate_labels)) {
    unname(c(covariate_labels["(Intercept)"], covariate_labels[ordered_rhs]))
  } else {
    c("Konstans (Intercept)", unname(covariate_labels[ordered_rhs]))
  }

  # A stargazer:::.model.identify() a model$call[[1]] nevét szó szerint ellenőrzi
  # ("lm()", "errorsarlm()", "lagsarlm()"), a `pkg::` névtér-előtagot nem ismeri fel.
  # Helyi másolaton eltávolítjuk a névtér-előtagot, és biztosítjuk a konkrét `~` képletet.
  caller_env <- parent.frame()
  sg_mods <- lapply(seq_along(models_named), function(idx) {
    m <- models_named[[idx]]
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

#' AIC/BIC modellválasztási tábla exportálása kableExtra (HTML) és stargazer (TXT) + CSV segítségével
#'
#' @param ic_df AIC/BIC összehasonlító data.frame.
#' @param out_html HTML fájl útja.
#' @param out_txt TXT fájl útja.
#' @param out_csv CSV fájl útja.
#' @param title Táblázat címe.
#' @param digits Kerekítési tizedesjegyek száma (alapértelmezetten `0`, egész szám).
#' @param highlight_model Opcionálisan kiemelendő modell neve (pl. `"SEM"`).
#' @param highlight_bg A kiemelt sor háttérszíne HTML-ben.
#' @param highlight_color A kiemelt sor betűszíne HTML-ben.
export_ic_comparison_table <- function(ic_df,
                                       out_html,
                                       out_txt,
                                       out_csv = NULL,
                                       title = "Térbeli modellek illeszkedése (AIC / BIC)",
                                       digits = 0,
                                       highlight_model = NULL,
                                       highlight_bg = "#E8F1FA",
                                       highlight_color = "#0B3C5D") {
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

    if (!is.null(highlight_model) && nzchar(highlight_model)) {
      model_col <- intersect(c("Models", "Model"), names(df_clean))[1]
      if (!is.na(model_col)) {
        hl_rows <- which(as.character(df_clean[[model_col]]) == highlight_model)
        if (length(hl_rows) > 0) {
          kb <- kb |>
            kableExtra::row_spec(hl_rows, bold = TRUE, background = highlight_bg, color = highlight_color) |>
            kableExtra::footnote(
              general       = paste0("A kiválasztott térbeli modell (BIC alapján): ", highlight_model, "."),
              general_title = "Megjegyzés: "
            )
        }
      }
    }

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
