# ==============================================================================
# Fidesz_backward_jaras_tables.R
# Publikációs regressziós tábla (stargazer outReg_ver2), AIC/BIC tábla (kableExtra),
# backward elimination naplók és spillover impacts() táblázatok exportálása
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(spatialreg)
  library(data.table)
  library(stargazer)
  library(broom)
})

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

if (!exists("export_regression_comparison_table", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/02_reporting_tables.R"), encoding = "UTF-8")
}
if (!exists("run_jaras_egyben_pair", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}
if (!exists("jaras_full_covariate_labels", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
}

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_elimination/Jaras/Egyben/Fidesz_backward_jaras_18_22.R"), encoding = "UTF-8")
})

#' Spillover (pl. SAR/SDM/SDEM/SLX) nyers és standardizált hatások exportálása
export_single_year_impacts <- function(imp_raw,
                                       imp_std,
                                       year_label,
                                       model_name,
                                       var_labels,
                                       out_dirs) {
  df_raw <- extract_impacts_df(imp_raw, var_labels = var_labels)
  df_std <- extract_impacts_df(imp_std, var_labels = var_labels)

  display_df <- data.frame(
    `Változó`    = df_raw$Valtozo,
    `direkt`     = format_impact_val(df_raw$Direct,   df_raw$Direct_p,   digits = 2),
    `indirekt`   = format_impact_val(df_raw$Indirect, df_raw$Indirect_p, digits = 2),
    `totál`      = format_impact_val(df_raw$Total,    df_raw$Total_p,    digits = 2),
    `direkt `    = format_impact_val(df_std$Direct,   df_std$Direct_p,   digits = 2),
    `indirekt `  = format_impact_val(df_std$Indirect, df_std$Indirect_p, digits = 2),
    `totál `     = format_impact_val(df_std$Total,    df_std$Total_p,    digits = 2),
    check.names  = FALSE,
    stringsAsFactors = FALSE
  )

  stem <- sprintf("Fidesz_backward_%s_%s_impacts", year_label, model_name)
  title_txt <- sprintf("Fidesz–KDNP %s (%s) direkt, indirekt és totál hatások", year_label, model_name)

  out_html <- file.path(out_dirs$tables, paste0(stem, ".html"))
  out_txt  <- file.path(out_dirs$txt,    paste0("05_", stem, ".txt"))
  out_csv  <- file.path(out_dirs$tables, paste0(stem, ".csv"))

  if (requireNamespace("knitr", quietly = TRUE) && requireNamespace("kableExtra", quietly = TRUE)) {
    kb <- knitr::kable(
      display_df,
      format    = "html",
      caption   = title_txt,
      row.names = FALSE,
      col.names = c("Változó", "direkt", "indirekt", "totál", "direkt", "indirekt", "totál"),
      align     = c("l", rep("r", 6))
    ) |>
      kableExtra::kable_classic(full_width = FALSE, html_font = "Cambria") |>
      kableExtra::add_header_above(c(" " = 1, "Nyers (b)" = 3, "Standardizált (β)" = 3)) |>
      kableExtra::footnote(
        general       = "Szimulációs p-értékek (R = 500): *p<0.05; **p<0.01; ***p<0.001.",
        general_title = "Megjegyzés: "
      )
    write_kable_standalone_html(kb, out_html, title = title_txt)
  }

  capture_to_txt(
    file_path = out_txt,
    title     = title_txt,
    expr      = {
      print(display_df, row.names = FALSE)
      cat("\n--- Részletes nyers hatáselemzés ---\n")
      print(summary(imp_raw, zstats = TRUE, short = TRUE))
      cat("\n--- Részletes standardizált hatáselemzés ---\n")
      print(summary(imp_std, zstats = TRUE, short = TRUE))
    }
  )

  csv_df <- rbind(cbind(Scale = "Nyers", df_raw), cbind(Scale = "Standardizált", df_std))
  data.table::fwrite(csv_df, out_csv)
  invisible(list(display = display_df, data = csv_df))
}

#' Fidesz–KDNP backward elimination összehasonlító táblázatok és naplók exportálása
run_fidesz_backward_jaras_tables <- function(egyben_res = NULL) {
  if (is.null(egyben_res)) {
    egyben_res <- run_fidesz_backward_jaras_egyben()
  }

  out_dirs <- egyben_res$out_dirs
  res18 <- egyben_res$res18
  res22 <- egyben_res$res22
  pm18 <- egyben_res$primary_model_18
  pm22 <- egyben_res$primary_model_22

  # 1. Backward selection naplók másolása/exportálása az Egyben mappába is
  if (!is.null(res18) && !is.null(res18$selection)) {
    export_backward_selection_logs(
      sel_res = res18$selection,
      out_txt = file.path(out_dirs$txt,    "backward_selection_log_2018.txt"),
      out_csv = file.path(out_dirs$tables, "backward_selection_log_2018.csv"),
      title   = "Fidesz–KDNP 2018 – Backward elimination változószelekciós napló (BIC)"
    )
  }
  if (!is.null(res22) && !is.null(res22$selection)) {
    export_backward_selection_logs(
      sel_res = res22$selection,
      out_txt = file.path(out_dirs$txt,    "backward_selection_log_2022.txt"),
      out_csv = file.path(out_dirs$tables, "backward_selection_log_2022.csv"),
      title   = "Fidesz–KDNP 2022 – Backward elimination változószelekciós napló (BIC)"
    )
  }

  # 2. Dinamikus magyar kovariát-címkék: (Intercept), közös változók, 2018-specifikusak, 2022-specifikusak
  ex18 <- if (!is.null(egyben_res$aligned18)) egyben_res$aligned18$exogen else character()
  ex22 <- if (!is.null(egyben_res$aligned22)) egyben_res$aligned22$exogen else character()
  shared_ex  <- intersect(ex18, ex22)
  only18_ex  <- setdiff(ex18, ex22)
  only22_ex  <- setdiff(ex22, ex18)
  ordered_ex <- c(shared_ex, only18_ex, only22_ex)

  dict_labs <- jaras_full_covariate_labels()
  cov_labs <- c("(Intercept)" = "Constant")
  for (v in ordered_ex) {
    cov_labs[[v]] <- if (v %in% names(dict_labs)) unname(dict_labs[[v]]) else v
  }

  # 3. Összehasonlító stargazer regressziós tábla
  models_named <- list()
  if (!is.null(egyben_res$aligned18)) {
    models_named[["2018 OLS"]]                 <- egyben_res$aligned18$OLS
    models_named[["2018 OLS (Std)"]]           <- egyben_res$aligned18$OLS_std
    models_named[[paste("2018", pm18)]]        <- egyben_res$aligned18[[pm18]]
    models_named[[paste("2018", pm18, "(Std)")]] <- egyben_res$aligned18[[paste0(pm18, "_std")]]
  }
  if (!is.null(egyben_res$aligned22)) {
    models_named[["2022 OLS"]]                 <- egyben_res$aligned22$OLS
    models_named[["2022 OLS (Std)"]]           <- egyben_res$aligned22$OLS_std
    models_named[[paste("2022", pm22)]]        <- egyben_res$aligned22[[pm22]]
    models_named[[paste("2022", pm22, "(Std)")]] <- egyben_res$aligned22[[paste0(pm22, "_std")]]
  }

  dep_labels <- if (!is.null(egyben_res$aligned18) && !is.null(egyben_res$aligned22)) {
    c("Fidesz-KDNP listás eredményei 2018", "Fidesz-KDNP listás eredményei 2022")
  } else if (!is.null(egyben_res$aligned22)) {
    "Fidesz-KDNP listás eredményei 2022"
  } else {
    "Fidesz-KDNP listás eredményei 2018"
  }

  reg_table <- export_regression_comparison_table(
    models_named     = models_named,
    covariate_labels = cov_labs,
    out_html         = file.path(out_dirs$tables, "Fidesz_backward_18_22_regresszios_tabla.html"),
    out_txt          = file.path(out_dirs$txt,    "03_Fidesz_backward_18_22_regresszios_tabla.txt"),
    out_csv          = file.path(out_dirs$tables, "Fidesz_backward_18_22_regresszios_tabla.csv"),
    title            = "Regressziós modellek (Backward Elimination)",
    digits           = 2,
    dep_var_labels   = dep_labels,
    column_labels    = rep(c("Nyers (b)", "Standardizált (β)"), length.out = length(models_named)),
    report           = "vc*",
    omit_stat        = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")
  )

  # 4. AIC / BIC összehasonlító tábla mindkét év szabadságfokával (`df 2018`, `df 2022`)
  ic_combined <- NULL
  if (!is.null(res18) && !is.null(res22)) {
    ic18 <- res18$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    ic22 <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    names(ic18) <- c("Models", "df 2018", "AIC 2018", "BIC 2018")
    names(ic22) <- c("Model", "df 2022", "AIC 2022", "BIC 2022")
    ic_combined <- merge(ic18, ic22, by.x = "Models", by.y = "Model", sort = FALSE)
  } else if (!is.null(res22)) {
    ic_combined <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    names(ic_combined) <- c("Models", "df 2022", "AIC 2022", "BIC 2022")
  }

  if (!is.null(ic_combined)) {
    hl_models <- unique(c(pm18, pm22))
    note_ic <- if (!identical(pm18, pm22)) {
      sprintf("Kiválasztott térbeli modellek (BIC alapján): 2018 -> %s; 2022 -> %s.", pm18, pm22)
    } else {
      sprintf("A kiválasztott térbeli modell mindkét évben (BIC alapján): %s.", pm22)
    }

    export_ic_comparison_table(
      ic_df           = ic_combined,
      out_html        = file.path(out_dirs$tables, "Fidesz_backward_18_22_AIC_BIC.html"),
      out_txt         = file.path(out_dirs$txt,    "04_Fidesz_backward_18_22_AIC_BIC.txt"),
      out_csv         = file.path(out_dirs$tables, "Fidesz_backward_18_22_AIC_BIC.csv"),
      title           = "Fidesz–KDNP backward elimination modellek illeszkedési mutatói (AIC / BIC)",
      digits          = 0,
      highlight_model = hl_models,
      note_text       = note_ic
    )
  }

  # 5. Spillover `impacts()` exportálása, ha valamelyik győztes modell SAR / SDM / SDEM / SLX
  impacts_out <- list()
  if (!is.null(egyben_res$imp18_raw) && !is.null(egyben_res$imp18_std)) {
    impacts_out[["2018"]] <- export_single_year_impacts(
      imp_raw    = egyben_res$imp18_raw,
      imp_std    = egyben_res$imp18_std,
      year_label = "2018",
      model_name = pm18,
      var_labels = cov_labs,
      out_dirs   = out_dirs
    )
  }
  if (!is.null(egyben_res$imp22_raw) && !is.null(egyben_res$imp22_std)) {
    impacts_out[["2022"]] <- export_single_year_impacts(
      imp_raw    = egyben_res$imp22_raw,
      imp_std    = egyben_res$imp22_std,
      year_label = "2022",
      model_name = pm22,
      var_labels = cov_labs,
      out_dirs   = out_dirs
    )
  }

  invisible(list(
    reg_table = reg_table,
    ic_table  = ic_combined,
    impacts   = impacts_out
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_tables <- run_fidesz_backward_jaras_tables()
}
