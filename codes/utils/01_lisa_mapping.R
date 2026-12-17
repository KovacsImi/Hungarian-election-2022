# ==============================================================================
# 01_lisa_mapping.R
# Lokális Moran's I (LISA) számítás és GeoDa-szintű térképek R-ben (ggplot2 + sf)
# ------------------------------------------------------------------------------
# Funkciók:
#   - Lokális Moran's I számítása permutációs pszeudo-p-értékkel (localmoran_perm)
#     és analitikus p-értékkel (localmoran).
#   - GeoDa-hű LISA Cluster Map (High-High, Low-Low, Low-High, High-Low, Not Signif.).
#   - GeoDa-hű LISA Significance Map (p <= 0.05, 0.01, 0.001, 0.0001 zöld skála).
#   - Moran Scatterplot (standardizált érték vs. szomszédos térbeli késleltetés).
#   - Eredmények exportálása PNG, TXT és CSV formátumban.
# ==============================================================================

#' Lokális Moran's I (LISA) mutatók és klaszterek kiszámítása
#'
#' @param geo_sf `sf` objektum a járási poligonokkal és attribútumokkal.
#' @param var_name Az elemzendő változó oszlopneve (pl. "FIDESZ_LA").
#' @param listw `spdep::listw` szomszédsági súlymátrix (általában Queen, "W").
#' @param id_col Járásnév vagy azonosító oszlop neve (pl. "JARASNEV").
#' @param alpha Szignifikanciaszint a klaszterbesoroláshoz (alapértelmezett 0.05).
#' @param nsim Monte Carlo permutációk száma (alapértelmezett 9999).
#' @param seed Véletlenszám-generátor magja a reprodukálhatósághoz.
#' @param p_method P-érték típusa: `"folded_sim"` (GeoDa-kompatibilis
#'   permutációs pszeudo-p-érték), `"z_sim"` (permutációs szórás alapú kétoldali),
#'   vagy `"analytical"` (analitikus normál közelítés).
#' @return Lista: `sf` (bővített sf objektum), `table` (data.frame),
#'   `global_moran` (htest), `params` (lista).
compute_lisa_results <- function(geo_sf,
                                 var_name,
                                 listw,
                                 id_col = "JARASNEV",
                                 alpha = 0.05,
                                 nsim = 9999,
                                 seed = 2022,
                                 p_method = c("folded_sim", "z_sim", "analytical")) {
  p_method <- match.arg(p_method)
  if (!var_name %in% names(geo_sf)) {
    stop("A változó nem található a térképi adatban: ", var_name)
  }

  x <- as.numeric(geo_sf[[var_name]])
  if (anyNA(x)) {
    stop("A LISA számításhoz nem lehet hiányzó (NA) érték a változóban: ", var_name)
  }

  # 1. Globális Moran's I
  global_moran <- spdep::moran.test(x, listw, randomisation = TRUE)

  # 2. Standardizált érték (z) és térbeli késleltetése (W * z)
  z <- as.numeric(scale(x))
  lag_z <- spdep::lag.listw(listw, z)

  # 3. Lokális Moran's I (permutációs + analitikus referencia)
  set.seed(seed)
  locm_perm <- spdep::localmoran_perm(x, listw, nsim = nsim, alternative = "two.sided")
  locm_ana  <- spdep::localmoran(x, listw, alternative = "two.sided")

  p_folded <- as.numeric(locm_perm[, "Pr(folded) Sim"])
  p_z_sim  <- as.numeric(locm_perm[, "Pr(z != E(Ii)) Sim"])
  p_ana    <- as.numeric(locm_ana[, "Pr(z != E(Ii))"])

  p_val <- switch(
    p_method,
    folded_sim = p_folded,
    z_sim      = p_z_sim,
    analytical = p_ana
  )

  # 4. Klaszterbesorolás spdep::hotspot() csomagfüggvénnyel (High-High, Low-Low, stb.)
  pr_col <- switch(
    p_method,
    folded_sim = "Pr(folded) Sim",
    z_sim      = "Pr(z != E(Ii)) Sim",
    analytical = "Pr(z != E(Ii))"
  )
  locm_for_hs <- if (p_method == "analytical") locm_ana else locm_perm
  hs_raw <- spdep::hotspot(
    locm_for_hs,
    Prname        = pr_col,
    cutoff        = alpha + 1e-12,
    quadrant.type = "mean",
    p.adjust      = "none",
    droplevels    = FALSE
  )
  cluster_levels <- c("Not Significant", "High-High", "Low-Low", "Low-High", "High-Low")
  cluster_chr <- ifelse(is.na(hs_raw), "Not Significant", as.character(hs_raw))
  cluster_fac <- factor(cluster_chr, levels = cluster_levels)

  # 5. Szignifikancia-kategóriák base::cut segítségével (GeoDa Significance Map skála)
  sig_levels <- c("Not Significant", "p <= 0.05", "p <= 0.01", "p <= 0.001", "p <= 0.0001")
  sig_fac <- cut(
    p_val,
    breaks = c(-Inf, 0.0001, 0.001, 0.01, alpha, Inf),
    labels = c("p <= 0.0001", "p <= 0.001", "p <= 0.01", "p <= 0.05", "Not Significant"),
    right  = TRUE
  )
  sig_fac <- factor(as.character(sig_fac), levels = sig_levels)

  # Bővített sf objektum összeállítása
  out_sf <- geo_sf
  out_sf$lisa_value       <- x
  out_sf$lisa_z           <- z
  out_sf$lisa_lag_z       <- lag_z
  out_sf$lisa_Ii          <- as.numeric(locm_perm[, "Ii"])
  out_sf$lisa_Z_Ii        <- as.numeric(locm_perm[, "Z.Ii"])
  out_sf$lisa_p_folded    <- p_folded
  out_sf$lisa_p_z_sim     <- p_z_sim
  out_sf$lisa_p_analyt    <- p_ana
  out_sf$lisa_p           <- p_val
  out_sf$lisa_cluster     <- cluster_fac
  out_sf$lisa_sig_cat     <- sig_fac

  # Tiszta attribútumtábla CSV/TXT exporthoz
  id_vals <- if (id_col %in% names(geo_sf)) as.character(geo_sf[[id_col]]) else as.character(seq_len(nrow(geo_sf)))
  county_vals <- if ("MEGYE" %in% names(geo_sf)) as.character(geo_sf$MEGYE) else NA_character_

  res_table <- data.frame(
    POLY_ID         = if ("POLY_ID" %in% names(geo_sf)) geo_sf$POLY_ID else seq_len(nrow(geo_sf)),
    Jaras           = id_vals,
    Megye           = county_vals,
    Ertek           = round(x, 3),
    Z_score         = round(z, 4),
    Spatial_Lag_Z   = round(lag_z, 4),
    Local_Morans_I  = round(out_sf$lisa_Ii, 4),
    p_folded_sim    = round(p_folded, 5),
    p_z_sim         = round(p_z_sim, 5),
    p_analytical    = round(p_ana, 5),
    p_used          = round(p_val, 5),
    LISA_Cluster    = as.character(cluster_fac),
    Szignifikancia  = as.character(sig_fac),
    stringsAsFactors = FALSE
  )

  list(
    sf           = out_sf,
    table        = res_table,
    global_moran = global_moran,
    params       = list(
      var_name = var_name,
      alpha    = alpha,
      nsim     = nsim,
      seed     = seed,
      p_method = p_method
    )
  )
}

#' GeoDa-stílusú LISA Cluster Map készítése ggplot2 + sf segítségével
#'
#' @param lisa_res A `compute_lisa_results()` visszatérési értéke.
#' @param title Térkép főcíme.
#' @param subtitle Opcionális alcím (ha NULL, automatikus Global Moran's I alcím).
#' @param palette_style `"geoda"` (klasszikus GeoDa színek) vagy `"refined"` (lágyított ColorBrewer).
#' @return `ggplot` objektum.
plot_lisa_cluster_map <- function(lisa_res,
                                  title = "Local Moran's I Cluster Map",
                                  subtitle = NULL,
                                  palette_style = c("geoda", "refined")) {
  palette_style <- match.arg(palette_style)
  plot_sf <- prepare_plot_sf(lisa_res$sf)

  if (is.null(subtitle)) {
    gm <- lisa_res$global_moran
    subtitle <- sprintf(
      "Global Moran's I = %.3f (p = %s) | %d permutáció, α = %.2f",
      gm$estimate[["Moran I statistic"]],
      format.pval(gm$p.value, digits = 3),
      lisa_res$params$nsim,
      lisa_res$params$alpha
    )
  }

  palette_vals <- if (palette_style == "geoda") {
    c(
      "Not Significant" = "#F2F2F2",
      "High-High"       = "#FF0000",
      "Low-Low"         = "#0000FF",
      "Low-High"        = "#9999FF",
      "High-Low"        = "#FF9999"
    )
  } else {
    c(
      "Not Significant" = "#F4F5F7",
      "High-High"       = "#D7191C",
      "Low-Low"         = "#2C7BB6",
      "Low-High"        = "#ABD9E9",
      "High-Low"        = "#FDAE61"
    )
  }

  # Jelmagyarázat címkék az elemszámokkal együtt (pl. "High-High (19)")
  counts <- table(plot_sf$lisa_cluster)
  lvls <- levels(plot_sf$lisa_cluster)
  legend_labels <- vapply(
    lvls,
    function(lv) sprintf("%s (%d)", lv, as.integer(counts[[lv]])),
    character(1)
  )
  names(legend_labels) <- lvls

  border_lw <- if (nrow(plot_sf) > 500L) 0.04 else 0.2
  ggplot2::ggplot(plot_sf) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = lisa_cluster),
      color = "#8C8C8C",
      linewidth = border_lw
    ) +
    ggplot2::scale_fill_manual(
      values = palette_vals,
      labels = legend_labels,
      drop   = FALSE,
      name   = "LISA klaszter"
    ) +
    ggplot2::labs(title = title, subtitle = subtitle) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(
      plot.title             = ggplot2::element_text(face = "bold", hjust = 0.5, size = 15, margin = ggplot2::margin(b = 4)),
      plot.subtitle          = ggplot2::element_text(hjust = 0.5, size = 10.5, color = "grey30", margin = ggplot2::margin(b = 8)),
      legend.position        = "inside",
      legend.position.inside = c(0.87, 0.21),
      legend.background      = ggplot2::element_rect(fill = ggplot2::alpha("white", 0.9), color = "grey80", linewidth = 0.3),
      legend.margin          = ggplot2::margin(6, 8, 6, 8),
      legend.title           = ggplot2::element_text(face = "bold", size = 10),
      legend.text            = ggplot2::element_text(size = 9.5),
      legend.key.size        = grid::unit(0.45, "cm"),
      plot.margin            = ggplot2::margin(10, 10, 10, 10)
    )
}

#' GeoDa-stílusú LISA Significance Map készítése ggplot2 + sf segítségével
#'
#' @param lisa_res A `compute_lisa_results()` visszatérési értéke.
#' @param title Térkép főcíme.
#' @param subtitle Opcionális alcím.
#' @return `ggplot` objektum.
plot_lisa_significance_map <- function(lisa_res,
                                       title = "Local Moran's I Significance Map",
                                       subtitle = NULL) {
  plot_sf <- prepare_plot_sf(lisa_res$sf)

  if (is.null(subtitle)) {
    subtitle <- sprintf(
      "Lokális szignifikanciaszintek (%d permutáció, pszeudo-p érték)",
      lisa_res$params$nsim
    )
  }

  sig_palette <- c(
    "Not Significant" = "#F2F2F2",
    "p <= 0.05"       = "#A1D99B",
    "p <= 0.01"       = "#41AB5D",
    "p <= 0.001"      = "#238B45",
    "p <= 0.0001"     = "#005A32"
  )

  counts <- table(plot_sf$lisa_sig_cat)
  lvls <- levels(plot_sf$lisa_sig_cat)
  legend_labels <- vapply(
    lvls,
    function(lv) sprintf("%s (%d)", lv, as.integer(counts[[lv]])),
    character(1)
  )
  names(legend_labels) <- lvls

  border_lw <- if (nrow(plot_sf) > 500L) 0.04 else 0.2
  ggplot2::ggplot(plot_sf) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = lisa_sig_cat),
      color = "#8C8C8C",
      linewidth = border_lw
    ) +
    ggplot2::scale_fill_manual(
      values = sig_palette,
      labels = legend_labels,
      drop   = FALSE,
      name   = "Szignifikancia"
    ) +
    ggplot2::labs(title = title, subtitle = subtitle) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(
      plot.title             = ggplot2::element_text(face = "bold", hjust = 0.5, size = 15, margin = ggplot2::margin(b = 4)),
      plot.subtitle          = ggplot2::element_text(hjust = 0.5, size = 10.5, color = "grey30", margin = ggplot2::margin(b = 8)),
      legend.position        = "inside",
      legend.position.inside = c(0.87, 0.21),
      legend.background      = ggplot2::element_rect(fill = ggplot2::alpha("white", 0.9), color = "grey80", linewidth = 0.3),
      legend.margin          = ggplot2::margin(6, 8, 6, 8),
      legend.title           = ggplot2::element_text(face = "bold", size = 10),
      legend.text            = ggplot2::element_text(size = 9.5),
      legend.key.size        = grid::unit(0.45, "cm"),
      plot.margin            = ggplot2::margin(10, 10, 10, 10)
    )
}

#' Moran Scatterplot készítése (z vs. Wz, LISA klaszterek szerint színezve)
#'
#' @param lisa_res A `compute_lisa_results()` visszatérési értéke.
#' @param title Diagram címe.
#' @return `ggplot` objektum.
plot_moran_scatterplot <- function(lisa_res,
                                   title = "Moran's I szórásdiagram (Moran Scatterplot)") {
  df <- lisa_res$table
  df$LISA_Cluster <- factor(
    df$LISA_Cluster,
    levels = c("Not Significant", "High-High", "Low-Low", "Low-High", "High-Low")
  )

  gm_val <- lisa_res$global_moran$estimate[["Moran I statistic"]]

  palette_vals <- c(
    "Not Significant" = "#9E9E9E",
    "High-High"       = "#E31A1C",
    "Low-Low"         = "#1F4E9E",
    "Low-High"        = "#6BAED6",
    "High-Low"        = "#FB6A4A"
  )

  # Néhány szélső és atipikus (High-Low / Low-High) járás feliratozása
  df$dist_origin <- sqrt(df$Z_score^2 + df$Spatial_Lag_Z^2)
  hl_idx  <- which(df$LISA_Cluster == "High-Low")
  lh_top  <- utils::head(which(df$LISA_Cluster == "Low-High")[order(-df$dist_origin[df$LISA_Cluster == "Low-High"])], 3)
  hh_top  <- utils::head(which(df$LISA_Cluster == "High-High")[order(-df$dist_origin[df$LISA_Cluster == "High-High"])], 2)
  ll_top  <- utils::head(which(df$LISA_Cluster == "Low-Low")[order(-df$dist_origin[df$LISA_Cluster == "Low-Low"])], 2)
  label_df <- df[unique(c(hl_idx, lh_top, hh_top, ll_top)), ]

  ggplot2::ggplot(df, ggplot2::aes(x = Z_score, y = Spatial_Lag_Z, color = LISA_Cluster)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey45") +
    ggplot2::geom_point(size = 2.4, alpha = 0.85) +
    ggplot2::geom_abline(
      intercept = 0, slope = gm_val,
      color = "#222222", linewidth = 0.9, linetype = "solid"
    ) +
    ggplot2::geom_text(
      data = label_df,
      ggplot2::aes(label = Jaras),
      size = 3.0, nudge_y = 0.08, show.legend = FALSE, check_overlap = TRUE
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.16, 0.16))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.12))) +
    ggplot2::scale_color_manual(values = palette_vals, drop = FALSE, name = "LISA klaszter") +
    ggplot2::labs(
      title    = title,
      subtitle = sprintf("Illesztett meredekség (Global Moran's I) = %.4f", gm_val),
      x        = "Standardizált érték (z)",
      y        = "Szomszédos járások átlaga (térbeli késleltetés, Wz)"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "grey30")
    )
}

#' Teljes LISA csomag generálása és exportálása egy adott változóra
#'
#' @param geo_sf `sf` objektum.
#' @param var_name Változó neve (pl. "FIDESZ_LA").
#' @param listw `listw` súlymátrix.
#' @param out_dirs `init_output_dirs()` által visszaadott lista.
#' @param prefix Fájlnév-előtag (pl. "Fidesz_2022").
#' @param label_hu Magyar leíró cím (pl. "Fidesz–KDNP listás támogatottsága (2022)").
#' @param nsim Permutációk száma.
#' @param alpha Szignifikanciaszint.
#' @param seed Véletlenszám-mag.
#' @return A `compute_lisa_results()` kimenete az exportált útvonalakkal kiegészítve.
run_lisa_export_suite <- function(geo_sf,
                                  var_name,
                                  listw,
                                  out_dirs,
                                  prefix,
                                  label_hu,
                                  nsim = 9999,
                                  alpha = 0.05,
                                  seed = 2022,
                                  id_col = NULL) {
  if (is.null(id_col)) {
    id_col <- if (nrow(geo_sf) > 500L && "TELEPULES" %in% names(geo_sf)) "TELEPULES" else "JARASNEV"
  }
  lisa_res <- compute_lisa_results(
    geo_sf   = geo_sf,
    var_name = var_name,
    listw    = listw,
    id_col   = id_col,
    nsim     = nsim,
    alpha    = alpha,
    seed     = seed
  )

  # 1. Konzol / szöveges összegzés exportálása .txt fájlba
  txt_path <- file.path(out_dirs$txt, paste0(prefix, "_LISA_osszegzes.txt"))
  capture_to_txt(
    file_path = txt_path,
    title     = paste0("Local Moran's I (LISA) elemzés – ", label_hu),
    expr      = {
      cat("Változó:", var_name, "\n")
      cat("Permutációk száma:", nsim, "| Szignifikanciaszint alpha =", alpha, "| Seed:", seed, "\n\n")
      cat("--- Globális Moran's I teszt ---\n")
      print(lisa_res$global_moran)
      cat("\n--- LISA klaszterek megoszlása ---\n")
      print(table(lisa_res$sf$lisa_cluster))
      cat("\n--- Szignifikanciaszintek megoszlása ---\n")
      print(table(lisa_res$sf$lisa_sig_cat))
      cat("\n--- Szignifikáns járások listája (p <=", alpha, ") ---\n")
      sig_tbl <- lisa_res$table[lisa_res$table$LISA_Cluster != "Not Significant", ]
      sig_tbl <- sig_tbl[order(sig_tbl$LISA_Cluster, sig_tbl$p_used), ]
      print(sig_tbl, row.names = FALSE)
    }
  )

  # 2. Teljes járási táblázat mentése CSV-be
  csv_path <- file.path(out_dirs$tables, paste0(prefix, "_LISA_eredmenyek.csv"))
  utils::write.csv(lisa_res$table, csv_path, row.names = FALSE, fileEncoding = "UTF-8")

  # 3. Térképek és szórásdiagram mentése PNG-be
  p_cl <- plot_lisa_cluster_map(
    lisa_res,
    title = paste0(label_hu, " – Local Moran's I Cluster Map")
  )
  path_cl <- file.path(out_dirs$plots, paste0(prefix, "_LISA_cluster_map.png"))
  save_ggplot_png(p_cl, path_cl, width = 10.5, height = 6.5)

  p_sig <- plot_lisa_significance_map(
    lisa_res,
    title = paste0(label_hu, " – Local Moran's I Significance Map")
  )
  path_sig <- file.path(out_dirs$plots, paste0(prefix, "_LISA_significance_map.png"))
  save_ggplot_png(p_sig, path_sig, width = 10.5, height = 6.5)

  p_scat <- plot_moran_scatterplot(
    lisa_res,
    title = paste0(label_hu, " – Moran Scatterplot")
  )
  path_scat <- file.path(out_dirs$plots, paste0(prefix, "_Moran_scatterplot.png"))
  save_ggplot_png(p_scat, path_scat, width = 8.5, height = 6.2)

  # 4. Kombinált (Cluster + Significance) dupla térkép, ha cowplot elérhető
  path_combo <- NULL
  if (requireNamespace("cowplot", quietly = TRUE)) {
    p_combo <- cowplot::plot_grid(p_cl, p_sig, ncol = 2, labels = c("A", "B"))
    path_combo <- file.path(out_dirs$plots, paste0(prefix, "_LISA_cluster_es_significance.png"))
    save_ggplot_png(p_combo, path_combo, width = 17, height = 6.2)
  }

  lisa_res$exported <- list(
    txt        = txt_path,
    csv        = csv_path,
    cluster    = path_cl,
    signif     = path_sig,
    scatter    = path_scat,
    combo      = path_combo
  )
  lisa_res
}
