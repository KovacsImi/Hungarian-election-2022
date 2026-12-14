# ==============================================================================
# Ellenzek_jaras_tables.R
# Publikációs regressziós (outReg_ver2) és AIC/BIC táblázatok az ellenzéki
# összefogás modelljeire (10. és 11. táblázat: Jobbikkal és Jobbik nélkül)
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
  source(file.path(PROJECT_ROOT, "codes/Ellenzek/Jaras/Egyben/Ellenzek_jaras_18_22_SEM.R"), encoding = "UTF-8")
})

#' Ellenzék járási publikációs táblázatok exportálása (Jobbikkal és Jobbik nélkül)
run_ellenzek_jaras_tables <- function(egyben_res = NULL) {
  if (is.null(egyben_res)) egyben_res <- run_ellenzek_jaras_egyben()

  out_dirs <- egyben_res$out_dirs
  cov_labs <- default_jaras_covariate_labels()

  export_pair_reg <- function(pair, dep_labels, stem, txt_num) {
    pm <- pair$primary_model
    mods <- list()
    mods[["2018 OLS"]]                 <- pair$aligned18$OLS
    mods[["2018 OLS (Std)"]]           <- pair$aligned18$OLS_std
    mods[[paste("2018", pm)]]          <- pair$aligned18[[pm]]
    mods[[paste("2018", pm, "(Std)")]] <- pair$aligned18[[paste0(pm, "_std")]]
    mods[["2022 OLS"]]                 <- pair$aligned22$OLS
    mods[["2022 OLS (Std)"]]           <- pair$aligned22$OLS_std
    mods[[paste("2022", pm)]]          <- pair$aligned22[[pm]]
    mods[[paste("2022", pm, "(Std)")]] <- pair$aligned22[[paste0(pm, "_std")]]

    export_regression_comparison_table(
      models_named     = mods,
      covariate_labels = cov_labs,
      out_html         = file.path(out_dirs$tables, paste0(stem, ".html")),
      out_txt          = file.path(out_dirs$txt,    paste0(txt_num, "_", stem, ".txt")),
      out_csv          = file.path(out_dirs$tables, paste0(stem, ".csv")),
      title            = "Regressziós modellek",
      digits           = 2,
      dep_var_labels   = dep_labels,
      column_labels    = rep(c("Nyers (b)", "Standardizált (β)"), length.out = length(mods)),
      report           = "vc*",
      omit_stat        = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")
    )
  }

  # 10. táblázat: Pszeudo Összefogás 2018 vs. Összefogás 2022
  reg_main <- export_pair_reg(
    pair       = egyben_res$main,
    dep_labels = c("Pszeudo Összefogás 2018", "Összefogás 2022"),
    stem       = "Ellenzek_18_22_regresszios_tabla",
    txt_num    = "03"
  )

  # 11. táblázat: Pszeudo Összefogás a Jobbik nélkül 2018 vs. Összefogás 2022
  reg_nojobbik <- export_pair_reg(
    pair       = egyben_res$nojobbik,
    dep_labels = c("Pszeudo Összefogás a Jobbik nélkül 2018", "Összefogás 2022"),
    stem       = "Ellenzek_NoJobbik_18_22_regresszios_tabla",
    txt_num    = "05"
  )

  # AIC / BIC tábla (alap 2018 + 2022)
  pm <- egyben_res$main$primary_model
  ic18 <- egyben_res$main$res18$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
  ic22 <- egyben_res$main$res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
  icnj <- egyben_res$nojobbik$res18$suite$ic_table[, c("Model", "AIC", "BIC")]
  names(ic18)[c(1, 3, 4)] <- c("Models", "AIC 2018", "BIC 2018")
  names(ic22)[3:4] <- c("AIC 2022", "BIC 2022")
  names(icnj)[2:3] <- c("AIC Jobbik nélkül 2018", "BIC Jobbik nélkül 2018")

  ic_main <- merge(ic18, ic22[, c("Model", "AIC 2022", "BIC 2022")], by.x = "Models", by.y = "Model", sort = FALSE)
  ic_full <- merge(ic_main, icnj, by.x = "Models", by.y = "Model", sort = FALSE)

  export_ic_comparison_table(
    ic_df           = ic_main,
    out_html        = file.path(out_dirs$tables, "Ellenzek_18_22_AIC_BIC.html"),
    out_txt         = file.path(out_dirs$txt,    "04_Ellenzek_18_22_AIC_BIC.txt"),
    out_csv         = file.path(out_dirs$tables, "Ellenzek_18_22_AIC_BIC.csv"),
    title           = "Ellenzéki összefogás járási modellek illeszkedési mutatói (AIC / BIC)",
    digits          = 0,
    highlight_model = pm
  )

  export_ic_comparison_table(
    ic_df           = ic_full,
    out_html        = file.path(out_dirs$tables, "Ellenzek_NoJobbik_18_22_AIC_BIC.html"),
    out_txt         = file.path(out_dirs$txt,    "06_Ellenzek_NoJobbik_18_22_AIC_BIC.txt"),
    out_csv         = file.path(out_dirs$tables, "Ellenzek_NoJobbik_18_22_AIC_BIC.csv"),
    title           = "Ellenzéki összefogás (Jobbikkal és Jobbik nélkül) – AIC / BIC",
    digits          = 0,
    highlight_model = pm
  )

  invisible(list(
    reg_main     = reg_main,
    reg_nojobbik = reg_nojobbik,
    ic_main      = ic_main,
    ic_full      = ic_full
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_ellenzek_tables <- run_ellenzek_jaras_tables()
}
