# ==============================================================================
# Fidesz_tel_bw_per_model_18_22.R
# A 2018-as (FIDESZ18_A) és 2022-es (FIDESZ_LA) településszintű modellenkénti
# backward elimination nyertes modellek és OLS-párjaik egységesített összevetése
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(spatialreg)
  library(Matrix)
  library(car)
  library(data.table)
  library(olsrr)
  library(ggplot2)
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

if (!exists("compute_model_impacts", mode = "function")) {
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
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Telepules/2018/Fidesz_tel_bw_per_model_2018.R"), encoding = "UTF-8")
  source(file.path(PROJECT_ROOT, "codes/Fidesz_backward_per_model/Telepules/2022/Fidesz_tel_bw_per_model_2022.R"), encoding = "UTF-8")
})

#' 2018 vs. 2022 településszintű modellenkénti backward elimination összehasonlítás
run_fidesz_tel_bw_per_model_egyben <- function(
    run_2018 = TRUE,
    run_2022 = TRUE,
    criterion = "bic",
    rename_map_18 = default_year_pair_rename_map_18(),
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz_backward_per_model/Telepules/Egyben"),
    impacts_R = 500,
    seed = 2022
) {
  out_dirs <- init_output_dirs(out_base)
  res22 <- if (isTRUE(run_2022)) run_fidesz_tel_bw_per_model_2022(criterion = criterion) else NULL
  res18 <- if (isTRUE(run_2018)) run_fidesz_tel_bw_per_model_2018(criterion = criterion) else NULL

  pm18 <- if (!is.null(res18)) res18$primary_name else NULL
  pm22 <- if (!is.null(res22)) res22$primary_name else NULL

  aligned18 <- NULL
  imp18_raw <- NULL
  imp18_std <- NULL
  if (!is.null(res18)) {
    exog18 <- res18$exogen_vars
    matched_keys <- intersect(names(rename_map_18), exog18)
    active_map18 <- if (length(matched_keys) > 0L) rename_map_18[matched_keys] else NULL

    prep18_raw <- prepare_regression_data(res18$data, res18$endogen_var, exog18, active_map18, FALSE)
    prep18_std <- prepare_regression_data(res18$data, res18$endogen_var, exog18, active_map18, TRUE)

    ols18_a <- stats::lm(prep18_raw$formula, data = prep18_raw$data)
    ols18_a$call$formula <- prep18_raw$formula
    ols18_as <- stats::lm(prep18_std$formula, data = prep18_std$data)
    ols18_as$call$formula <- prep18_std$formula

    sp18_a  <- fit_single_model_for_selection(pm18, prep18_raw$exogen, res18$endogen_var, prep18_raw$data, res18$weights$listw, trs = res18$trs)
    sp18_as <- fit_single_model_for_selection(pm18, prep18_std$exogen, res18$endogen_var, prep18_std$data, res18$weights$listw, trs = res18$trs)

    aligned18 <- list(OLS = ols18_a, OLS_std = ols18_as)
    aligned18[[pm18]]                 <- sp18_a
    aligned18[[paste0(pm18, "_std")]] <- sp18_as
    aligned18$primary                 <- sp18_a
    aligned18$primary_std             <- sp18_as
    aligned18$primary_name            <- pm18
    aligned18$exogen                  <- prep18_raw$exogen

    imp18_raw <- compute_model_impacts(sp18_a,  pm18, res18$weights$listw, R = impacts_R, seed = seed, trs = res18$trs)
    imp18_std <- compute_model_impacts(sp18_as, pm18, res18$weights$listw, R = impacts_R, seed = seed, trs = res18$trs)
  }

  aligned22 <- NULL
  imp22_raw <- NULL
  imp22_std <- NULL
  if (!is.null(res22)) {
    aligned22 <- list(OLS = res22$ols_same, OLS_std = res22$ols_same_std)
    aligned22[[pm22]]                 <- res22$primary
    aligned22[[paste0(pm22, "_std")]] <- res22$primary_std
    aligned22$primary                 <- res22$primary
    aligned22$primary_std             <- res22$primary_std
    aligned22$primary_name            <- pm22
    aligned22$exogen                  <- res22$exogen_vars

    imp22_raw <- res22$impacts_raw
    imp22_std <- res22$impacts_std
  }

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_Fidesz_tel_bw_per_model_osszegzes.txt"),
    title     = sprintf("Fidesz–KDNP Település (Modellenkénti Backward) – 2018 (%s) vs. 2022 (%s) összegzés", pm18, pm22),
    expr      = {
      if (!is.null(aligned18)) {
        cat("=== 2018-AS NYERTES ÉS OLS PÁRJA (", res18$endogen_var, ", modell: ", pm18, ") ===\n", sep = "")
        cat("--- OLS18 (nyers) ---\n"); print(summary(aligned18$OLS))
        cat("\n--- ", pm18, "18 (nyers) ---\n", sep = "")
        print(if (inherits(aligned18$primary, "Sarlm")) summary(aligned18$primary, Nagelkerke = TRUE) else summary(aligned18$primary))
        cat("\n--- ", pm18, "18 (standardizált) ---\n", sep = "")
        print(if (inherits(aligned18$primary_std, "Sarlm")) summary(aligned18$primary_std, Nagelkerke = TRUE) else summary(aligned18$primary_std))
      }
      if (!is.null(aligned22)) {
        cat("\n=== 2022-ES NYERTES ÉS OLS PÁRJA (", res22$endogen_var, ", modell: ", pm22, ") ===\n", sep = "")
        cat("--- OLS22 (nyers) ---\n"); print(summary(aligned22$OLS))
        cat("\n--- ", pm22, "22 (nyers) ---\n", sep = "")
        print(if (inherits(aligned22$primary, "Sarlm")) summary(aligned22$primary, Nagelkerke = TRUE) else summary(aligned22$primary))
        cat("\n--- ", pm22, "22 (standardizált) ---\n", sep = "")
        print(if (inherits(aligned22$primary_std, "Sarlm")) summary(aligned22$primary_std, Nagelkerke = TRUE) else summary(aligned22$primary_std))
      }
    }
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "02_Fidesz_tel_bw_per_model_diagnosztika.txt"),
    title     = "Fidesz–KDNP Település (Modellenkénti Backward) – Nyertes modellek diagnosztikái",
    expr      = {
      if (!is.null(res18)) {
        cat("--- 2018 nyertes (", pm18, ") diagnosztika ---\n", sep = "")
        print(res18$diagnostics$summary_df, row.names = FALSE)
        cat("\n")
      }
      if (!is.null(res22)) {
        cat("--- 2022 nyertes (", pm22, ") diagnosztika ---\n", sep = "")
        print(res22$diagnostics$summary_df, row.names = FALSE)
      }
    }
  )

  invisible(list(
    primary_model_18 = pm18,
    primary_model_22 = pm22,
    res18            = res18,
    res22            = res22,
    aligned18        = aligned18,
    aligned22        = aligned22,
    imp18_raw        = imp18_raw,
    imp18_std        = imp18_std,
    imp22_raw        = imp22_raw,
    imp22_std        = imp22_std,
    out_dirs         = out_dirs
  ))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_tel_bw_egyben <- run_fidesz_tel_bw_per_model_egyben()
}
