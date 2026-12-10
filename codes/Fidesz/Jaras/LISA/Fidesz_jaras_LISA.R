# ==============================================================================
# Fidesz_jaras_LISA.R
# Local Moran's I (LISA) klaszter- és szignifikancia-térképek R-ben
# ------------------------------------------------------------------------------
# Cél:
#   A korábbi GeoDa szoftverrel és régi sp/rgdal kísérletekkel készült
#   Local Moran's I térképek modern, reprodukálható és automatizálható
#   újrateremtése tisztán R-ben (sf + spdep + ggplot2, EOV EPSG:23700 vetület).
#
# Kimenetek (outputs/Fidesz/Jaras/LISA/):
#   - plots/*_LISA_cluster_map.png              (GeoDa-stílusú klaszter térkép)
#   - plots/*_LISA_significance_map.png         (GeoDa-stílusú szignifikancia térkép)
#   - plots/*_LISA_cluster_es_significance.png  (kombinált kétpaneles ábra)
#   - plots/*_Moran_scatterplot.png             (Moran szórásdiagram)
#   - txt/*_LISA_osszegzes.txt                  (konzol kimenetek, szignifikáns járások)
#   - tables/*_LISA_eredmenyek.csv              (járásszintű LISA mutatók)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(data.table)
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

source(file.path(PROJECT_ROOT, "codes/utils/01_lisa_mapping.R"), encoding = "UTF-8")

#' Fidesz–KDNP járási LISA térképek generálása (2022, és ha elérhető: 2018)
#'
#' @param nsim Permutációs teszt iterációinak száma (GeoDa-hoz ajánlott: 9999).
#' @param alpha Klaszterbesorolási szignifikanciaszint (alapértelmezett: 0.05).
#' @param seed Véletlenszám-mag a reprodukálhatósághoz.
#' @param out_base Kimeneti alapmappa.
#' @return Lista a 2022-es (és opcionálisan 2018-as) LISA eredményekkel.
run_fidesz_jaras_lisa <- function(
    nsim = 9999,
    alpha = 0.05,
    seed = 2022,
    out_base = file.path(PROJECT_ROOT, "outputs/Fidesz/Jaras/LISA")
) {
  out_dirs <- init_output_dirs(out_base)

  # --- 1. 2022-es LISA elemzés (FIDESZ_LA) ------------------------------------
  shp22_path <- file.path(PROJECT_ROOT, "shape_file_jaras/jaras.shp")
  gal22_path <- file.path(PROJECT_ROOT, "shape_file_jaras/jaras.gal")

  loaded22 <- load_jaras_data(shp22_path, convert_uni_to_pct = TRUE)
  weights22 <- build_queen_weights(
    geo_sf        = loaded22$geo,
    gal_path      = gal22_path,
    region_id_col = "POLY_ID",
    style         = "W"
  )

  lisa22 <- run_lisa_export_suite(
    geo_sf   = loaded22$geo,
    var_name = "FIDESZ_LA",
    listw    = weights22$listw,
    out_dirs = out_dirs,
    prefix   = "Fidesz_2022",
    label_hu = "Fidesz–KDNP listás támogatottság (2022)",
    nsim     = nsim,
    alpha    = alpha,
    seed     = seed
  )

  # Összevetés a shapefile-ban tárolt eredeti GeoDa (FIDESZ_CL) oszloppal
  if ("FIDESZ_CL" %in% names(loaded22$data)) {
    geoda_labels <- c("0" = "Not Significant", "1" = "High-High", "2" = "Low-Low",
                      "3" = "Low-High", "4" = "High-Low")
    geoda_orig <- factor(geoda_labels[as.character(loaded22$data$FIDESZ_CL)],
                         levels = levels(lisa22$sf$lisa_cluster))
    conf_mat <- table(R_szamitas = lisa22$sf$lisa_cluster, GeoDa_FIDESZ_CL = geoda_orig)
    egyezes_pct <- 100 * sum(diag(conf_mat)) / sum(conf_mat)

    capture_to_txt(
      file_path = file.path(out_dirs$txt, "Fidesz_2022_LISA_geoda_osszevetes.txt"),
      title     = "Fidesz–KDNP 2022 LISA – R vs. eredeti GeoDa (FIDESZ_CL) összevetés",
      expr      = {
        print(conf_mat)
        cat(sprintf("\nTeljes egyezés: %d / %d járás (%.2f%%)\n",
                    sum(diag(conf_mat)), sum(conf_mat), egyezes_pct))
        cat("Megjegyzés: Az esetleges 1-2 határeseti eltérés a Monte Carlo permutáció\n",
            "véletlen szórásából fakad a p ≈ 0.05 határérték közvetlen közelében.\n")
      }
    )
  }

  # --- 2. 2018-as LISA elemzés (ha a 2018-as shapefile elérhető) ---------------
  lisa18 <- NULL
  shp18_candidates <- file.path(PROJECT_ROOT, c(
    "shape_file_jaras/jaras_2018.shp",
    "shape_file_jaras_2018/jaras.shp",
    "Maps/2018/jarasterkep_BPker_2018/jaras.shp"
  ))
  found18 <- shp18_candidates[file.exists(shp18_candidates)][1]

  if (!is.na(found18)) {
    loaded18 <- load_jaras_data(found18, convert_uni_to_pct = TRUE)
    gal18_path <- sub("\\.shp$", ".gal", found18, ignore.case = TRUE)
    id_col18 <- intersect(c("POLY_ID", "FIRST_JARA", "JARASNEV"), names(loaded18$data))[1]
    weights18 <- build_queen_weights(
      geo_sf        = loaded18$geo,
      gal_path      = if (file.exists(gal18_path)) gal18_path else NULL,
      region_id_col = id_col18,
      style         = "W"
    )
    lisa18 <- run_lisa_export_suite(
      geo_sf   = loaded18$geo,
      var_name = "FIDESZ_AR2",
      listw    = weights18$listw,
      out_dirs = out_dirs,
      prefix   = "Fidesz_2018",
      label_hu = "Fidesz–KDNP listás támogatottság (2018)",
      nsim     = nsim,
      alpha    = alpha,
      seed     = seed
    )
  } else {
    message("Megjegyzés: A 2018-as LISA térképek kihagyva, mert a 2018-as shapefile még nincs a munkakönyvtárban.")
  }

  invisible(list(lisa22 = lisa22, lisa18 = lisa18, out_dirs = out_dirs))
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  res_fidesz_lisa <- run_fidesz_jaras_lisa()
}
