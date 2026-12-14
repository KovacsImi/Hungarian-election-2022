# ==============================================================================
# MiHazank_Jobbik_jaras_tables.R
# Publikációs regressziós (outReg_ver2, dinamikus Rho sor), AIC/BIC (SAR kiemelés)
# és direkt/indirekt/totál spillover impacts() táblázatok (13–15. táblázat)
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
if (!exists("default_jaras_covariate_labels", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/MiHazank-Jobbik/Jaras/Egyben/MiHazank_Jobbik_jaras_18_22_SAR.R"), encoding = "UTF-8")
})

#' Jobbik (2018) – Mi Hazánk (2022) publikációs és impacts() táblázatok exportálása
run_mihazank_jobbik_jaras_tables <- function(egyben_res = NULL) {
  if (is.null(egyben_res)) egyben_res <- run_mihazank_jobbik_jaras_egyben()

  out_dirs <- egyben_res$out_dirs
  pm <- egyben_res$primary_model
  res18 <- egyben_res$res18
  res22 <- egyben_res$res22
  cov_labs <- default_jaras_covariate_labels()

  # 13. táblázat: OLS + SAR (dinamikus Rho sor a stargazer táblázatban)
  models_named <- list()
  models_named[["2018 OLS"]]                 <- egyben_res$aligned18$OLS
  models_named[["2018 OLS (Std)"]]           <- egyben_res$aligned18$OLS_std
  models_named[[paste("2018", pm)]]          <- egyben_res$aligned18[[pm]]
  models_named[[paste("2018", pm, "(Std)")]] <- egyben_res$aligned18[[paste0(pm, "_std")]]
  models_named[["2022 OLS"]]                 <- egyben_res$aligned22$OLS
  models_named[["2022 OLS (Std)"]]           <- egyben_res$aligned22$OLS_std
  models_named[[paste("2022", pm)]]          <- egyben_res$aligned22[[pm]]
  models_named[[paste("2022", pm, "(Std)")]] <- egyben_res$aligned22[[paste0(pm, "_std")]]

  col_labels <- rep(c("Nyers (b)", "Standardizált (β)"), length.out = length(models_named))

  reg_table <- export_regression_comparison_table(
    models_named     = models_named,
    covariate_labels = cov_labs,
    out_html         = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_regresszios_tabla.html"),
    out_txt          = file.path(out_dirs$txt,    "03_MiHazank_Jobbik_18_22_regresszios_tabla.txt"),
    out_csv          = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_regresszios_tabla.csv"),
    title            = "Regressziós modellek",
    digits           = 2,
    dep_var_labels   = c("Jobbik listás eredményei 2018", "Mi Hazánk listás eredményei 2022"),
    column_labels    = col_labels,
    report           = "vc*",
    omit_stat        = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")
  )

  # 12. táblázat: AIC / BIC (egész számok, SAR sor kiemelése)
  ic18 <- res18$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
  ic22 <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
  names(ic18)[c(1, 3, 4)] <- c("Models", "Jobbik AIC 2018", "Jobbik BIC 2018")
  names(ic22)[3:4] <- c("Mi Hazánk AIC 2022", "Mi Hazánk BIC 2022")
  ic_combined <- merge(ic18, ic22[, c("Model", "Mi Hazánk AIC 2022", "Mi Hazánk BIC 2022")],
                       by.x = "Models", by.y = "Model", sort = FALSE)

  export_ic_comparison_table(
    ic_df           = ic_combined,
    out_html        = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_AIC_BIC.html"),
    out_txt         = file.path(out_dirs$txt,    "04_MiHazank_Jobbik_18_22_AIC_BIC.txt"),
    out_csv         = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_AIC_BIC.csv"),
    title           = "Jobbik (2018) és Mi Hazánk (2022) járási modellek illeszkedése (AIC / BIC)",
    digits          = 0,
    highlight_model = pm
  )

  # 14. és 15. táblázat: SAR direkt, indirekt és totál hatások (nyers és standardizált)
  imp_raw_tbl <- NULL
  imp_std_tbl <- NULL
  if (!is.null(egyben_res$imp18_raw) && !is.null(egyben_res$imp22_raw)) {
    imp_labs <- cov_labs[setdiff(names(cov_labs), "(Intercept)")]
    imp_raw_tbl <- export_sar_impacts_comparison_table(
      imp18        = egyben_res$imp18_raw,
      imp22        = egyben_res$imp22_raw,
      var_labels   = imp_labs,
      out_html     = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_SAR_impacts_nyers.html"),
      out_txt      = file.path(out_dirs$txt,    "05_MiHazank_Jobbik_18_22_SAR_impacts_nyers.txt"),
      out_csv      = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_SAR_impacts_nyers.csv"),
      title        = paste0(pm, " modell effektek (direkt, indirekt, totál – nyers)"),
      group_labels = c("Jobbik 2018", "Mi Hazánk 2022"),
      digits       = 2
    )
    imp_std_tbl <- export_sar_impacts_comparison_table(
      imp18        = egyben_res$imp18_std,
      imp22        = egyben_res$imp22_std,
      var_labels   = imp_labs,
      out_html     = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_SAR_impacts_std.html"),
      out_txt      = file.path(out_dirs$txt,    "06_MiHazank_Jobbik_18_22_SAR_impacts_std.txt"),
      out_csv      = file.path(out_dirs$tables, "MiHazank_Jobbik_18_22_SAR_impacts_std.csv"),
      title        = paste0(pm, " modell standardizált effektek (direkt, indirekt, totál)"),
      group_labels = c("Jobbik 2018 (Std)", "Mi Hazánk 2022 (Std)"),
      digits       = 2
    )
  }

  invisible(list(
    reg_table   = reg_table,
    ic_table    = ic_combined,
    imp_raw_tbl = imp_raw_tbl,
    imp_std_tbl = imp_std_tbl
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_mj_tables <- run_mihazank_jobbik_jaras_tables()
}
