# ==============================================================================
# Fidesz_jaras_tables.R
# Formázott regressziós és modellválasztási (AIC/BIC) táblázatok generálása
# ------------------------------------------------------------------------------
# Modernizáció a régi Fidesz_stargazer_SEM_0901_ver3.R helyett:
#   - Eltávolítja a kézzel beégetett Nagelkerke R2 konstansokat (0.69807, 0.81974),
#     és programatikusan olvassa ki őket a becsült SEM modellekből.
#   - Kezeli az UNI_AR változót (UNI2 / UNI4 helyett).
#   - HTML, TXT és CSV formátumban exportál az outputs/Fidesz/Jaras/Egyben/ mappába
#     a stargazer és broom csomagok segítségével.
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

source(file.path(PROJECT_ROOT, "codes/utils/02_reporting_tables.R"), encoding = "UTF-8")

local({
  prev_opt <- getOption("spatial_reg.library_only", FALSE)
  on.exit(options(spatial_reg.library_only = prev_opt), add = TRUE)
  options(spatial_reg.library_only = TRUE)
  source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/Egyben/Fidesz_jaras_18_22_SEM.R"), encoding = "UTF-8")
})

#' Fidesz–KDNP járási publikációs táblázatok exportálása
#'
#' @param egyben_res Opcionális bemenet a `run_fidesz_jaras_egyben()` hívásból.
#' @return Láthatatlanul visszaadja a generált regressziós és AIC/BIC táblákat.
run_fidesz_jaras_tables <- function(egyben_res = NULL) {
  if (is.null(egyben_res)) {
    egyben_res <- run_fidesz_jaras_egyben()
  }

  out_dirs <- egyben_res$out_dirs
  res18 <- egyben_res$res18
  res22 <- egyben_res$res22

  # Magyar változócímkék a Fidesz_stargazer_SEM_0901_ver3.R (outReg_ver2) alapján
  covariate_labels <- c(
    "(Intercept)" = "Constant",
    "N65_XAR21"   = "65 év felettiek aránya",
    "UNI_AR"      = "Felsőfokú végzettségűek aránya",
    "POP21"       = "Lakónépesség száma",
    "SZJA_2020"   = "1 főre jutó SZJA adóalap 1000 forintban",
    "GZDSZRV21"   = "Gazdasági szervezetek száma 1000 főre"
  )

  # Elérhető modellek összegyűjtése (mindkét év vagy csak 2022)
  models_named <- list()
  if (!is.null(egyben_res$aligned18)) {
    models_named[["2018 OLS"]]       <- egyben_res$aligned18$OLS
    models_named[["2018 OLS (Std)"]] <- egyben_res$aligned18$OLS_std
    models_named[["2018 SEM"]]       <- egyben_res$aligned18$SEM
    models_named[["2018 SEM (Std)"]] <- egyben_res$aligned18$SEM_std
  }
  if (!is.null(egyben_res$aligned22)) {
    models_named[["2022 OLS"]]       <- egyben_res$aligned22$OLS
    models_named[["2022 OLS (Std)"]] <- egyben_res$aligned22$OLS_std
    models_named[["2022 SEM"]]       <- egyben_res$aligned22$SEM
    models_named[["2022 SEM (Std)"]] <- egyben_res$aligned22$SEM_std
  }

  reg_title <- "Regressziós modellek"
  dep_labels <- if (!is.null(egyben_res$aligned18)) {
    c("Fidesz-KDNP listás eredményei 2018", "Fidesz-KDNP listás eredményei 2022")
  } else {
    "Fidesz-KDNP listás eredményei 2022"
  }
  col_labels <- rep(c("Nyers (b)", "Standardizált (β)"), length.out = length(models_named))

  reg_table <- export_regression_comparison_table(
    models_named     = models_named,
    covariate_labels = covariate_labels,
    out_html         = file.path(out_dirs$tables, "Fidesz_18_22_regresszios_tabla.html"),
    out_txt          = file.path(out_dirs$txt,    "03_Fidesz_18_22_regresszios_tabla.txt"),
    out_csv          = file.path(out_dirs$tables, "Fidesz_18_22_regresszios_tabla.csv"),
    title            = reg_title,
    digits           = 2,
    dep_var_labels   = dep_labels,
    column_labels    = col_labels,
    report           = "vc*",
    omit_stat        = c("LL", "ser", "f", "sigma2", "AIC", "n", "wald", "lr")
  )

  # AIC / BIC összehasonlító tábla (egész számokra kerekítve)
  ic_combined <- NULL
  if (!is.null(res18) && !is.null(res22)) {
    ic18 <- res18$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    ic22 <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    names(ic18)[c(1, 3, 4)] <- c("Models", "AIC 2018", "BIC 2018")
    names(ic22)[3:4] <- c("AIC 2022", "BIC 2022")
    ic_combined <- merge(ic18, ic22[, c("Model", "AIC 2022", "BIC 2022")], by.x = "Models", by.y = "Model", sort = FALSE)
  } else if (!is.null(res22)) {
    ic_combined <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    names(ic_combined) <- c("Models", "df", "AIC 2022", "BIC 2022")
  }

  if (!is.null(ic_combined)) {
    selected_ic_model <- if (!is.null(res22) && !is.null(res22$suite$best_bic)) {
      res22$suite$best_bic
    } else if (!is.null(res18) && !is.null(res18$suite$best_bic)) {
      res18$suite$best_bic
    } else {
      "SEM"
    }

    export_ic_comparison_table(
      ic_df           = ic_combined,
      out_html        = file.path(out_dirs$tables, "Fidesz_18_22_AIC_BIC.html"),
      out_txt         = file.path(out_dirs$txt,    "04_Fidesz_18_22_AIC_BIC.txt"),
      out_csv         = file.path(out_dirs$tables, "Fidesz_18_22_AIC_BIC.csv"),
      title           = "Fidesz–KDNP járási modellek illeszkedési mutatói (AIC / BIC)",
      digits          = 0,
      highlight_model = selected_ic_model
    )
  }

  invisible(list(reg_table = reg_table, ic_table = ic_combined))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_tables <- run_fidesz_jaras_tables()
}
