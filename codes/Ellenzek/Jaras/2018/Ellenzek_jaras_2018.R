# ==============================================================================
# Ellenzek_jaras_2018.R
# A 2018-as országgyűlési választás ellenzéki járási eredményeinek elemzése:
#   - Fő modell: ELLEN18_LA (teljes pszeudo-összefogás, régi OSSZEFOGA3)
#   - Kiegészítő modell: OSSZF_JOBB (Jobbik nélküli 2018-as pszeudo-összefogás,
#     a dolgozat 11. táblázata alapján az 5 párt listás arányából számítva)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(spatialreg)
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
if (!exists("run_jaras_year_analysis", mode = "function")) {
  source(file.path(PROJECT_ROOT, "codes/utils/03_jaras_workflow.R"), encoding = "UTF-8")
}

#' Ellenzéki összefogás 2018-as járási elemzése (`ELLEN18_LA`)
run_ellenzek_jaras_2018 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras/2018"),
    primary_model = "auto"
) {
  run_jaras_year_analysis(
    year          = 2018,
    endogen_var   = "ELLEN18_LA",
    exogen_vars   = c("N65_XAR18", "UNI_AR", "POP18", "SZJA_2018", "GZDSZRV18"),
    topic_label   = "Pszeudo Összefogás 2018",
    out_base      = out_base,
    primary_model = primary_model
  )
}

#' Jobbik nélküli 2018-as pszeudo-összefogás járási elemzése (`OSSZF_JOBB`)
run_ellenzek_nojobbik_jaras_2018 <- function(
    out_base = file.path(PROJECT_ROOT, "outputs/Ellenzek/Jaras/2018_NoJobbik"),
    primary_model = "auto"
) {
  run_jaras_year_analysis(
    year          = 2018,
    endogen_var   = "OSSZF_JOBB",
    exogen_vars   = c("N65_XAR18", "UNI_AR", "POP18", "SZJA_2018", "GZDSZRV18"),
    topic_label   = "Pszeudo Összefogás (Jobbik nélkül) 2018",
    out_base      = out_base,
    file_prefix   = "SEM18_NoJobbik",
    primary_model = primary_model,
    derive_fn     = add_osszf_jobb_col
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_ellenzek_18          <- run_ellenzek_jaras_2018()
  res_ellenzek_18_nojobbik <- run_ellenzek_nojobbik_jaras_2018()
}
