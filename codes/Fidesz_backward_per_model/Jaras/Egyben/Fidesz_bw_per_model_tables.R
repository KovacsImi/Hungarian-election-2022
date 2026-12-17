# ==============================================================================
# Fidesz_bw_per_model_tables.R
# Modellenkénti AIC/BIC tábla, változó-szelekciós mátrix (6 modell x változók),
# stargazer regressziós tábla (outReg_ver2) és spillover impacts() exportálása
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
if (!exists("run_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}
if (!exists("run_per_model_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/04_backward_selection.R"), encoding = "UTF-8")
}

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Jaras/Egyben/Fidesz_bw_per_model_18_22.R"), encoding = "UTF-8")
})

#' Spillover hatások exportálása (HTML / TXT / CSV)
export_bw_pm_impacts <- function(imp_raw, imp_std, year_label, model_name, var_labels, out_dirs, txt_num) {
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

  stem <- sprintf("Fidesz_bw_pm_%s_%s_impacts", year_label, model_name)
  title_txt <- sprintf("Fidesz–KDNP %s (%s) direkt, indirekt és totál hatások", year_label, model_name)

  out_html <- file.path(out_dirs$tables, paste0(stem, ".html"))
  out_txt  <- file.path(out_dirs$txt,    paste0(txt_num, "_", stem, ".txt"))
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
        general       = "Szimulációs/aszimptotikus p-értékek: *p<0.05; **p<0.01; ***p<0.001.",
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

#' Változó-szelekciós mátrix tábla exportálása (HTML / TXT / CSV)
export_selection_matrix_table <- function(mat_df, year_label, out_dirs) {
  out_html <- file.path(out_dirs$tables, sprintf("selected_variables_matrix_%s.html", year_label))
  out_txt  <- file.path(out_dirs$txt,    sprintf("selected_variables_matrix_%s.txt", year_label))
  out_csv  <- file.path(out_dirs$tables, sprintf("selected_variables_matrix_%s.csv", year_label))
  title_txt <- sprintf("Fidesz–KDNP %s – Modellenkénti változó-szelekciós mátrix (*p<0.05; **p<0.01; ***p<0.001)", year_label)

  data.table::fwrite(mat_df, out_csv)
  disp <- mat_df[, setdiff(names(mat_df), "Variable"), drop = FALSE]
  names(disp)[1] <- "Változó"

  if (requireNamespace("knitr", quietly = TRUE) && requireNamespace("kableExtra", quietly = TRUE)) {
    kb <- knitr::kable(
      disp,
      format    = "html",
      caption   = title_txt,
      row.names = FALSE,
      align     = c("l", rep("c", ncol(disp) - 1L))
    ) |>
      kableExtra::kable_classic(full_width = FALSE, html_font = "Cambria") |>
      kableExtra::footnote(
        general       = "A táblázat az egyes modellek saját backward elimination (p-érték rangsor + BIC, VIF<5, p<0.05) végső becsült együtthatóit mutatja; SLX/SDEM/SDM esetén X és W·X együtthatópárként.",
        general_title = "Megjegyzés: "
      )
    write_kable_standalone_html(kb, out_html, title = title_txt)
  }

  capture_to_txt(
    file_path = out_txt,
    title     = title_txt,
    expr      = {
      print(mat_df, row.names = FALSE)
    }
  )
  invisible(mat_df)
}

#' Fidesz–KDNP modellenkénti backward elimination összesítő táblák generálása
run_fidesz_bw_per_model_tables <- function(egyben_res = NULL) {
  if (is.null(egyben_res)) {
    egyben_res <- run_fidesz_bw_per_model_egyben()
  }

  out_dirs <- egyben_res$out_dirs
  res18 <- egyben_res$res18
  res22 <- egyben_res$res22
  pm18 <- egyben_res$primary_model_18
  pm22 <- egyben_res$primary_model_22

  # 1. Változó-szelekciós mátrixok (2018 és 2022)
  if (!is.null(res18)) {
    export_selection_matrix_table(res18$per_model_res$selection_matrix_df, "2018", out_dirs)
  }
  if (!is.null(res22)) {
    export_selection_matrix_table(res22$per_model_res$selection_matrix_df, "2022", out_dirs)
  }

  # 2. Modellenkénti AIC / BIC / R2-NK összehasonlító tábla
  ic18 <- res18$per_model_res$ic_table
  ic22 <- res22$per_model_res$ic_table
  # `Fit_R2_or_NK` karakteresen 2 tizedesre formázva, hogy az export_ic_comparison_table(..., digits=0) ne kerekítse 1-re
  df18_ic <- data.frame(
    Models      = ic18$Model,
    `k 2018`    = as.integer(ic18$k),
    `df 2018`   = as.integer(ic18$df),
    `AIC 2018`  = ic18$AIC,
    `BIC 2018`  = ic18$BIC,
    `R2/NK 18`  = sprintf("%.2f", ic18$Fit_R2_or_NK),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  df22_ic <- data.frame(
    Model       = ic22$Model,
    `k 2022`    = as.integer(ic22$k),
    `df 2022`   = as.integer(ic22$df),
    `AIC 2022`  = ic22$AIC,
    `BIC 2022`  = ic22$BIC,
    `R2/NK 22`  = sprintf("%.2f", ic22$Fit_R2_or_NK),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  ic_combined <- merge(df18_ic, df22_ic, by.x = "Models", by.y = "Model", sort = FALSE)
  note_ic <- sprintf(
    "Minden modell saját BIC backward elimination szelekcióval (p-érték rangsor, VIF<5, p<0.05) épült, ezért a változószett (k) és a szabadságfok (df) modellenként eltér. Nyertes BIC modellek: 2018 -> %s; 2022 -> %s.",
    pm18, pm22
  )

  export_ic_comparison_table(
    ic_df           = ic_combined,
    out_html        = file.path(out_dirs$tables, "Fidesz_bw_per_model_18_22_AIC_BIC.html"),
    out_txt         = file.path(out_dirs$txt,    "04_Fidesz_bw_per_model_18_22_AIC_BIC.txt"),
    out_csv         = file.path(out_dirs$tables, "Fidesz_bw_per_model_18_22_AIC_BIC.csv"),
    title           = "Fidesz–KDNP modellenkénti backward elimination – AIC / BIC összehasonlítás",
    digits          = 0,
    highlight_model = unique(c(pm18, pm22)),
    note_text       = note_ic
  )

  # 3. Stargazer regressziós tábla (két év BIC-győztes modelljei + OLS-párjaik)
  ex18 <- if (!is.null(egyben_res$aligned18)) egyben_res$aligned18$exogen else character()
  ex22 <- if (!is.null(egyben_res$aligned22)) egyben_res$aligned22$exogen else character()
  ordered_ex <- c(intersect(ex18, ex22), setdiff(ex18, ex22), setdiff(ex22, ex18))
  dict_labs <- jaras_full_covariate_labels()
  cov_labs <- c("(Intercept)" = "Constant")
  for (v in ordered_ex) {
    cov_labs[[v]] <- if (v %in% names(dict_labs)) unname(dict_labs[[v]]) else v
  }

  models_named <- list(
    "2018 OLS"       = egyben_res$aligned18$OLS,
    "2018 OLS (Std)" = egyben_res$aligned18$OLS_std
  )
  models_named[[paste("2018", pm18)]]          <- egyben_res$aligned18[[pm18]]
  models_named[[paste("2018", pm18, "(Std)")]] <- egyben_res$aligned18[[paste0(pm18, "_std")]]
  models_named[["2022 OLS"]]                   <- egyben_res$aligned22$OLS
  models_named[["2022 OLS (Std)"]]             <- egyben_res$aligned22$OLS_std
  models_named[[paste("2022", pm22)]]          <- egyben_res$aligned22[[pm22]]
  models_named[[paste("2022", pm22, "(Std)")]] <- egyben_res$aligned22[[paste0(pm22, "_std")]]

  reg_table <- export_regression_comparison_table(
    models_named     = models_named,
    covariate_labels = cov_labs,
    out_html         = file.path(out_dirs$tables, "Fidesz_bw_per_model_18_22_regresszios_tabla.html"),
    out_txt          = file.path(out_dirs$txt,    "03_Fidesz_bw_per_model_18_22_regresszios_tabla.txt"),
    out_csv          = file.path(out_dirs$tables, "Fidesz_bw_per_model_18_22_regresszios_tabla.csv"),
    title            = "Regressziós modellek (Modellenkénti Backward Elimination – Győztes modellek)",
    digits           = 2,
    dep_var_labels   = c("Fidesz-KDNP listás eredményei 2018", "Fidesz-KDNP listás eredményei 2022"),
    column_labels    = rep(c("Nyers (b)", "Standardizált (β)"), length.out = length(models_named)),
    report           = "vc*",
    omit_stat        = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")
  )

  # 4. Spillover impacts() táblák, ha bármelyik nyertes modell spillover típusú
  impacts_out <- list()
  if (!is.null(egyben_res$imp18_raw) && !is.null(egyben_res$imp18_std)) {
    impacts_out[["2018"]] <- export_bw_pm_impacts(
      egyben_res$imp18_raw, egyben_res$imp18_std, "2018", pm18, cov_labs, out_dirs, "05"
    )
  }
  if (!is.null(egyben_res$imp22_raw) && !is.null(egyben_res$imp22_std)) {
    impacts_out[["2022"]] <- export_bw_pm_impacts(
      egyben_res$imp22_raw, egyben_res$imp22_std, "2022", pm22, cov_labs, out_dirs, "06"
    )
  }

  invisible(list(
    reg_table = reg_table,
    ic_table  = ic_combined,
    impacts   = impacts_out
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_bw_pm_tables <- run_fidesz_bw_per_model_tables()
}
