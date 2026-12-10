# ==============================================================================
# Fidesz_jaras_tables.R
# Formázott regressziós és modellválasztási (AIC/BIC) táblázatok generálása
# ------------------------------------------------------------------------------
# Modernizáció a régi Fidesz_stargazer_SEM_0901_ver3.R helyett:
#   - Eltávolítja a kézzel beégetett Nagelkerke R2 konstansokat (0.69807, 0.81974),
#     és programatikusan olvassa ki őket a becsült SEM modellekből.
#   - Kezeli az UNI_ARANY változót (UNI2 helyett).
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

prev_opt <- getOption("spatial_reg.library_only", FALSE)
options(spatial_reg.library_only = TRUE)
source(file.path(PROJECT_ROOT, "codes/Fidesz/Jaras/Egyben/Fidesz_jaras_18_22_SEM.R"), encoding = "UTF-8")
options(spatial_reg.library_only = prev_opt)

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

  # Magyar változócímkék (a 2018-as és 2022-es modellek közös névterére igazítva)
  covariate_labels <- c(
    "(Intercept)" = "Konstans (Intercept)",
    "N65_XAR21"   = "65 év felettiek aránya (%)",
    "UNI_ARANY"   = "Felsőfokú végzettségűek aránya (%)",
    "POP21"       = "Állandó lakónépesség (fő)",
    "SZJA_2020"   = "1 főre jutó SZJA adóalap (ezer Ft)",
    "GZDSZRV21"   = "Gazdasági szervezetek száma (db / 1000 fő)"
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

  reg_title <- if (!is.null(egyben_res$aligned18)) {
    "Fidesz–KDNP járási eredmények (2018 és 2022) – OLS és SEM regressziós modellek"
  } else {
    "Fidesz–KDNP járási eredmények (2022) – OLS és SEM regressziós modellek"
  }

  reg_table <- export_regression_comparison_table(
    models_named     = models_named,
    covariate_labels = covariate_labels,
    out_html         = file.path(out_dirs$tables, "Fidesz_18_22_regresszios_tabla.html"),
    out_txt          = file.path(out_dirs$txt,    "03_Fidesz_18_22_regresszios_tabla.txt"),
    out_csv          = file.path(out_dirs$tables, "Fidesz_18_22_regresszios_tabla.csv"),
    title            = reg_title,
    digits           = 2
  )

  # AIC / BIC összehasonlító tábla (mind a 6 modellre)
  ic_combined <- NULL
  if (!is.null(res18) && !is.null(res22)) {
    ic18 <- res18$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    ic22 <- res22$suite$ic_table[, c("Model", "df", "AIC", "BIC")]
    names(ic18)[3:4] <- c("AIC_2018", "BIC_2018")
    names(ic22)[3:4] <- c("AIC_2022", "BIC_2022")
    ic_combined <- merge(ic18, ic22[, c("Model", "AIC_2022", "BIC_2022")], by = "Model", sort = FALSE)
  } else if (!is.null(res22)) {
    ic_combined <- res22$suite$ic_table[, c("Model", "df", "LogLik", "AIC", "BIC", "Delta_AIC", "Delta_BIC")]
    names(ic_combined)[4:5] <- c("AIC_2022", "BIC_2022")
  }

  if (!is.null(ic_combined)) {
    export_ic_comparison_table(
      ic_df    = ic_combined,
      out_html = file.path(out_dirs$tables, "Fidesz_18_22_AIC_BIC.html"),
      out_txt  = file.path(out_dirs$txt,    "04_Fidesz_18_22_AIC_BIC.txt"),
      out_csv  = file.path(out_dirs$tables, "Fidesz_18_22_AIC_BIC.csv"),
      title    = "Fidesz–KDNP járási modellek illeszkedési mutatói (AIC / BIC)"
    )
  }

  invisible(list(reg_table = reg_table, ic_table = ic_combined))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_tables <- run_fidesz_jaras_tables()
}
