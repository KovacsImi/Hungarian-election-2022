# ==============================================================================
# 00_spatial_helpers.R
# Újrafelhasználható, moduláris térbeli ökonometriai segédfüggvények
# ------------------------------------------------------------------------------
# Cél:
#   Egységes, jól dokumentált és automatizálásra felkészített függvénykönyvtár
#   a magyarországi járási szintű választási adatok térbeli regressziós
#   vizsgálatához (sf + spdep + spatialreg alapokon).
#
# Modernizációs cserék (2022 -> jelenlegi verzió):
#   - rgdal::readOGR()    -> sf::read_sf() + sf::st_drop_geometry()
#   - spdep::lm.LMtests() -> spdep::lm.RStests()
#   - UNI2                -> UNI_AR (30+ népességre vetített diplomás arány)
#   - spplot/choroLayer   -> ggplot2 + sf (EOV / EPSG:23700 vetület)
#   - pszeudo-R2/diagnosztikák és projektgyökér keresése bevált CRAN csomagokkal
#     (rprojroot, psych::KMO, broom, ggplot2::stat_qq)
# ==============================================================================

#' Projekt gyökérkönyvtárának automatikus felderítése (rprojroot csomaggal)
#'
#' @param marker Karakterlánc; a projekt gyökerében található mappa neve.
#' @return A projekt gyökérkönyvtárának normalizált elérési útja.
find_project_root <- function(marker = "shape_file_jaras") {
  if (!requireNamespace("rprojroot", quietly = TRUE)) {
    stop("A projektgyökér felderítéséhez az 'rprojroot' csomag szükséges.")
  }
  norm_path <- rprojroot::find_root(rprojroot::has_dir(marker))
  normalizePath(norm_path, winslash = "/", mustWork = TRUE)
}

#' Kimeneti almappák létrehozása és elérési utak visszaadása
#'
#' @param base_dir Az alap kimeneti mappa (pl. "outputs/Fidesz/Jaras/2022").
#' @return Nevezett lista a `base`, `txt`, `plots`, `tables` útvonalakkal.
init_output_dirs <- function(base_dir) {
  dirs <- list(
    base   = base_dir,
    txt    = file.path(base_dir, "txt"),
    plots  = file.path(base_dir, "plots"),
    tables = file.path(base_dir, "tables")
  )
  for (d in dirs) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  dirs
}

#' Konzol kimenet mentése UTF-8 kódolású .txt fájlba
#'
#' Lefuttatja a megadott kifejezést, kiírja a kimenetet egy dedikált .txt fájlba,
#' és opcionálisan a konzolon is megjeleníti.
#'
#' @param file_path A létrehozandó .txt fájl elérési útja.
#' @param expr A kiértékelendő R kifejezés (kapcsos zárójelben ajánlott).
#' @param title Opcionális fejléc szöveg a fájl tetején.
#' @param echo_console Logikai; kiírja-e a tartalmat a konzolra is.
capture_to_txt <- function(file_path, expr, title = NULL, echo_console = TRUE) {
  dir.create(dirname(file_path), recursive = TRUE, showWarnings = FALSE)

  header_lines <- character()
  if (!is.null(title) && nzchar(title)) {
    sep_line <- paste(rep("=", 78), collapse = "")
    header_lines <- c(
      sep_line,
      title,
      paste0("Generálva: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      sep_line,
      ""
    )
  }

  old_width <- getOption("width")
  options(width = 220)
  on.exit(options(width = old_width), add = TRUE)

  captured <- utils::capture.output(eval.parent(substitute(expr)))
  all_lines <- c(header_lines, captured)

  con <- file(file_path, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(all_lines, con = con, useBytes = FALSE)

  if (isTRUE(echo_console)) {
    cat(paste(all_lines, collapse = "\n"), "\n")
  }
  invisible(file_path)
}

#' ggplot2 ábra mentése megbízható magyar ékezetkezeléssel
#'
#' @param plot_obj ggplot objektum.
#' @param file_path Kimeneti PNG elérési útja.
#' @param width Szélesség hüvelykben.
#' @param height Magasság hüvelykben.
#' @param dpi Felbontás (alapértelmezett 300 DPI).
save_ggplot_png <- function(plot_obj, file_path, width = 10, height = 6.2, dpi = 300) {
  dir.create(dirname(file_path), recursive = TRUE, showWarnings = FALSE)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggplot2::ggsave(
      filename = file_path,
      plot     = plot_obj,
      width    = width,
      height   = height,
      dpi      = dpi,
      device   = ragg::agg_png,
      bg       = "white"
    )
  } else {
    ggplot2::ggsave(
      filename = file_path,
      plot     = plot_obj,
      width    = width,
      height   = height,
      dpi      = dpi,
      bg       = "white"
    )
  }
  invisible(file_path)
}

#' Járási shapefile és attribútumtábla beolvasása az új sf-logikával
#'
#' @param shp_path A .shp fájl elérési útja (pl. "shape_file_jaras/jaras.shp").
#' @param convert_uni_to_pct Logikai; ha TRUE és az UNI_AR (vagy UNI_ARANY) [0, 1] skálán van
#'   (max <= 1), átszámítja százalékos [0, 100] skálára, hogy összhangban legyen
#'   a többi arány- és százalékos változóval (pl. N65_XAR21, FIDESZ_LA).
#' @param convert_edu_to_pct Logikai; ha TRUE, az `ALT8_AR` és `KOZEP_AR` [0, 1] arányokat is
#'   [0, 100] százalékpontra váltja (a `DOCTOR1000` lakosságarányos mutatót nem érinti).
#' @return Lista: `geo` (sf objektum) és `data` (data.table, geometria nélkül).
load_jaras_data <- function(shp_path,
                            convert_uni_to_pct = TRUE,
                            convert_edu_to_pct = FALSE) {
  if (!file.exists(shp_path)) {
    stop("A megadott shapefile nem található: ", shp_path)
  }

  geo_sf <- sf::read_sf(shp_path)
  attr_dt <- data.table::as.data.table(sf::st_drop_geometry(geo_sf))

  # A shapefile-ban az UNI_AR (és opcionálisan az ALT8_AR, KOZEP_AR) [0, 1] arányként
  # szerepel, míg a korcsoport-arányok és a pártok listás eredményei [0, 100] százalékos
  # formában vannak. A 100-zal való szorzás egységesíti a béta/nyers együtthatók
  # értelmezését az AIC/BIC/p-értékek változása nélkül.
  cols_to_scale <- character()
  if (isTRUE(convert_uni_to_pct)) {
    uni_col <- intersect(c("UNI_AR", "UNI_ARANY"), names(attr_dt))[1]
    if (!is.na(uni_col)) cols_to_scale <- c(cols_to_scale, uni_col)
  }
  if (isTRUE(convert_edu_to_pct)) {
    cols_to_scale <- c(cols_to_scale, intersect(c("ALT8_AR", "KOZEP_AR"), names(attr_dt)))
  }

  for (col_nm in unique(cols_to_scale)) {
    max_val <- suppressWarnings(max(attr_dt[[col_nm]], na.rm = TRUE))
    if (is.finite(max_val) && max_val <= 1.0001) {
      raw_col <- paste0(col_nm, "_RAW")
      attr_dt[, (raw_col) := get(col_nm)]
      attr_dt[, (col_nm) := get(col_nm) * 100]
      geo_sf[[raw_col]] <- geo_sf[[col_nm]]
      geo_sf[[col_nm]] <- geo_sf[[col_nm]] * 100
      message(
        "Megjegyzés: A(z) ", col_nm, " változó [0, 1] skáláról [0, 100] százalékos ",
        "skálára lett átszámítva (", col_nm, " * 100)."
      )
    }
  }

  list(geo = geo_sf, data = attr_dt)
}

#' Térképi ábrázoláshoz EOV (EPSG:23700) vetületre alakított sf előkészítése
#'
#' A jaras.shp fájlhoz nem tartozik .prj fájl (CRS = NA), de a koordináták
#' WGS84 földrajzi fokokban (16.1–22.9° K, 45.7–48.6° É) vannak megadva.
#' Az EPSG:23700 (EOV) vetület adja Magyarország torzításmentes térképi alakját.
#'
#' @param geo_sf sf objektum.
#' @return EPSG:23700 vetületű sf objektum.
prepare_plot_sf <- function(geo_sf) {
  out <- geo_sf
  if (is.na(sf::st_crs(out))) {
    sf::st_crs(out) <- 4326
  }
  sf::st_transform(out, 23700)
}

#' Queen típusú elsőfokú szomszédsági mátrix létrehozása és validálása
#'
#' @param geo_sf sf objektum.
#' @param gal_path Opcionális .gal fájl elérési útja ellenőrzéshez.
#' @param region_id_col A .gal fájl azonosító oszlopa (pl. "POLY_ID").
#' @param style Súlyozási stílus (alapértelmezett "W": sorstandardizált).
#' @return Lista: `nb`, `listw`, `gal_identical`.
build_queen_weights <- function(geo_sf,
                                gal_path = NULL,
                                region_id_col = "POLY_ID",
                                style = "W") {
  queen_nb <- spdep::poly2nb(geo_sf, queen = TRUE)
  gal_identical <- NA

  if (!is.null(gal_path) && file.exists(gal_path)) {
    df_tmp <- sf::st_drop_geometry(geo_sf)
    if (region_id_col %in% names(df_tmp)) {
      gal_nb <- spdep::read.gal(gal_path, region.id = df_tmp[[region_id_col]])
      diff_nb <- suppressWarnings(spdep::diffnb(queen_nb, gal_nb))
      n_diff <- sum(spdep::card(diff_nb))
      gal_identical <- (n_diff == 0)
    }
  }

  listw <- spdep::nb2listw(queen_nb, style = style, zero.policy = FALSE)
  list(nb = queen_nb, listw = listw, gal_identical = gal_identical)
}

#' Regressziós adatkeret és képlet összeállítása
#'
#' @param attr_dt Adattábla (st_drop_geometry kimenete).
#' @param endogen_var Az endogén (függő) változó neve.
#' @param exogen_vars Az exogén (magyarázó) változók neveinek vektora.
#' @param rename_exogen Opcionális névleképezés (pl. 2018 -> 2022 közös nevekhez).
#' @param standardize Logikai; ha TRUE, minden változót z-standardizál (scale()).
#' @return Lista: `data`, `exogen_data`, `formula`, `endogen`, `exogen`.
prepare_regression_data <- function(attr_dt,
                                    endogen_var,
                                    exogen_vars,
                                    rename_exogen = NULL,
                                    standardize = FALSE) {
  needed <- c(endogen_var, exogen_vars)
  missing_cols <- setdiff(needed, names(attr_dt))
  if (length(missing_cols) > 0) {
    stop(
      "Hiányzó változó(k) az adatbázisból: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  dt <- data.table::copy(attr_dt[, ..needed])

  # Típuskonverzió numerikusra (ha DBF-ből szövegként/egészként jött)
  for (col in names(dt)) {
    if (!is.numeric(dt[[col]])) {
      dt[[col]] <- as.numeric(dt[[col]])
    }
  }

  # Opcionális egységesített oszlopátnevezés (pl. 2018 és 2022 összehasonlításkor)
  out_exogen <- exogen_vars
  if (!is.null(rename_exogen)) {
    for (old_nm in names(rename_exogen)) {
      if (old_nm %in% names(dt)) {
        data.table::setnames(dt, old_nm, rename_exogen[[old_nm]])
      }
    }
    out_exogen <- ifelse(
      exogen_vars %in% names(rename_exogen),
      unname(rename_exogen[exogen_vars]),
      exogen_vars
    )
  }

  if (anyNA(dt)) {
    n_na <- sum(!stats::complete.cases(dt))
    warning("Figyelem: ", n_na, " sor tartalmaz hiányzó (NA) értéket!")
  }

  if (isTRUE(standardize)) {
    for (col in names(dt)) {
      dt[[col]] <- as.numeric(scale(dt[[col]]))
    }
  }

  exog_dt <- dt[, ..out_exogen]
  reg_formula <- stats::reformulate(out_exogen, response = endogen_var)

  list(
    data        = dt,
    exogen_data = exog_dt,
    formula     = reg_formula,
    endogen     = endogen_var,
    exogen      = out_exogen
  )
}

#' Kaiser-Meyer-Olkin (KMO) mintavételi megfelelőség számítása (psych::KMO)
#'
#' @param exog_df Numerikus adatmátrix vagy data.frame.
#' @return `psych::KMO()` kimeneti lista (`MSA`, `MSAi`).
compute_kmo <- function(exog_df) {
  if (!requireNamespace("psych", quietly = TRUE)) {
    stop(
      "A KMO mintavételi megfelelőség számításához a 'psych' csomag szükséges. ",
      "Telepítés R-ben: install.packages('psych')"
    )
  }
  psych::KMO(as.matrix(exog_df))
}

#' OLS modell becslése és multikollinearitás-vizsgálat (VIF, CI, KMO)
#'
#' @param reg_formula Regressziós képlet.
#' @param data Adattábla.
#' @param exogen_data Exogén változók táblája.
#' @return Lista az OLS modellel és a kollinearitási mutatókkal.
run_ols_and_collinearity <- function(reg_formula, data, exogen_data) {
  ols_model <- stats::lm(reg_formula, data = data)
  ols_model$call$formula <- reg_formula
  vif_vals  <- car::vif(ols_model)
  coll_diag <- olsrr::ols_coll_diag(ols_model)
  kmo_res   <- compute_kmo(exogen_data)

  list(
    model     = ols_model,
    summary   = summary(ols_model),
    vif       = vif_vals,
    coll_diag = coll_diag,
    kmo       = kmo_res
  )
}

#' Térbeli dependencia vizsgálata (Moran's I + Rao's Score / LM tesztek)
#'
#' A korszerű `spdep::lm.RStests()` függvényt használja az elavult `lm.LMtests()`
#' helyett.
#'
#' @param ols_model Becsült `lm` objektum.
#' @param listw `listw` térbeli súlymátrix.
#' @return Lista: `moran`, `rs_tests`, `recommendation`.
run_spatial_dependence_tests <- function(ols_model, listw) {
  moran_res <- spdep::lm.morantest(ols_model, listw)
  rs_res <- spdep::lm.RStests(
    ols_model,
    listw,
    test = c("LMerr", "LMlag", "RLMerr", "RLMlag")
  )

  # Anselin (2005) döntési fa szerinti iránymutatás
  p_err  <- rs_res$RSerr$p.value
  p_lag  <- rs_res$RSlag$p.value
  p_rerr <- rs_res$adjRSerr$p.value
  p_rlag <- rs_res$adjRSlag$p.value

  rec <- if (p_err >= 0.05 && p_lag >= 0.05) {
    "Nincs szignifikáns térbeli dependencia -> az OLS modell elégséges."
  } else if (p_err < 0.05 && p_lag >= 0.05) {
    "Csak az RSerr szignifikáns -> SEM (Spatial Error Model) javasolt."
  } else if (p_lag < 0.05 && p_err >= 0.05) {
    "Csak az RSlag szignifikáns -> SAR (Spatial Lag Model) javasolt."
  } else if (p_rerr < p_rlag) {
    paste0(
      "Mindkét alap teszt szignifikáns, de a robusztus adjRSerr erősebb (p = ",
      format.pval(p_rerr, digits = 3), " vs. adjRSlag p = ",
      format.pval(p_rlag, digits = 3), ") -> SEM irány az elsődleges."
    )
  } else {
    paste0(
      "Mindkét alap teszt szignifikáns, de a robusztus adjRSlag erősebb (p = ",
      format.pval(p_rlag, digits = 3), " vs. adjRSerr p = ",
      format.pval(p_rerr, digits = 3), ") -> SAR irány az elsődleges."
    )
  }

  list(
    moran          = moran_res,
    rs_tests       = rs_res,
    recommendation = rec
  )
}

#' Térbeli modell hívás egységes végrehajtása szingularitási `tol.solve` fallback-kel
#'
#' @param fn_name `spatialreg` függvénynév (`"lmSLX"`, `"lagsarlm"`, `"errorsarlm"`).
#' @param reg_formula Regressziós képlet.
#' @param data Adattábla.
#' @param listw `listw` súlymátrix.
#' @param extra_args További névvel ellátott argumentumok listája.
#' @param tol_fallback Szingularitási hiba esetén alkalmazott `tol.solve` küszöb.
#' @param trs Opcionális `spatialreg::trW()` nyomelem-vektor (`N > 500` ritkamátrixos gyorsításhoz).
#' @return Becsült modellobjektum (`$call` mezőkkel `stargazer`-re normalizálva).
run_spatial_fit_call <- function(fn_name,
                                 reg_formula,
                                 data,
                                 listw,
                                 extra_args = list(),
                                 tol_fallback = 1e-25,
                                 trs = NULL) {
  fn_obj <- getExportedValue("spatialreg", fn_name)
  if (length(listw$neighbours) > 500L && !identical(fn_name, "lmSLX")) {
    if (!"method" %in% names(extra_args)) extra_args$method <- "Matrix"
    if (!is.null(trs) && !"trs" %in% names(extra_args)) extra_args$trs <- quote(trs)
  }
  base_args <- c(list(formula = reg_formula, data = quote(data), listw = quote(listw)), extra_args)

  mod <- tryCatch(
    do.call(fn_obj, base_args),
    error = function(e) {
      if (!identical(fn_name, "lmSLX") &&
          grepl("singular", conditionMessage(e), ignore.case = TRUE)) {
        do.call(fn_obj, c(base_args, list(tol.solve = tol_fallback)))
      } else {
        stop(e)
      }
    }
  )

  if (!is.null(mod) && !is.null(mod$call)) {
    mod$call[[1]] <- as.name(fn_name)
    mod$call$formula <- reg_formula
  }
  mod
}

#' Mind a 6 modell (OLS, SLX, SAR, SEM, SDEM, SDM) becslése és összehasonlítása
#'
#' @param reg_formula Regressziós képlet.
#' @param data Adattábla.
#' @param listw `listw` térbeli súlymátrix.
#' @param ols_model Opcionálisan előre becsült OLS `lm` modell.
#' @param compute_impacts Logikai; kiszámolja-e a direkt/indirekt/totál hatásokat
#'   a spilloveregett modellekre (SLX, SAR, SDEM, SDM).
#' @param R_impacts Szimulációs iterációk száma az `impacts()` függvényhez.
#' @return Lista: `models`, `ic_table`, `impacts`, `best_aic`, `best_bic`, `errors`.
fit_spatial_model_suite <- function(reg_formula,
                                    data,
                                    listw,
                                    ols_model = NULL,
                                    compute_impacts = FALSE,
                                    R_impacts = 500) {
  if (is.null(ols_model)) {
    ols_model <- stats::lm(reg_formula, data = data)
  }
  ols_model$call$formula <- reg_formula

  fit_safely <- function(fn_name, extra_args = list()) {
    tryCatch(
      {
        mod <- run_spatial_fit_call(
          fn_name     = fn_name,
          reg_formula = reg_formula,
          data        = data,
          listw       = listw,
          extra_args  = extra_args
        )
        list(model = mod, error = NULL)
      },
      error = function(e) list(model = NULL, error = conditionMessage(e))
    )
  }

  res_slx  <- fit_safely("lmSLX")
  res_sar  <- fit_safely("lagsarlm")
  res_sem  <- fit_safely("errorsarlm")
  res_sdem <- fit_safely("errorsarlm", list(etype = "emixed"))
  res_sdm  <- fit_safely("lagsarlm", list(type = "mixed"))

  models <- list(
    OLS  = ols_model,
    SLX  = res_slx$model,
    SAR  = res_sar$model,
    SEM  = res_sem$model,
    SDEM = res_sdem$model,
    SDM  = res_sdm$model
  )

  errors <- list(
    SLX  = res_slx$error,
    SAR  = res_sar$error,
    SEM  = res_sem$error,
    SDEM = res_sdem$error,
    SDM  = res_sdm$error
  )
  errors <- Filter(Negate(is.null), errors)

  # AIC / BIC / LogLik összehasonlító tábla
  ic_rows <- lapply(names(models), function(m_name) {
    m <- models[[m_name]]
    if (is.null(m)) {
      return(data.frame(
        Model = m_name, df = NA_integer_, LogLik = NA_real_,
        AIC = NA_real_, BIC = NA_real_, stringsAsFactors = FALSE
      ))
    }
    ll <- stats::logLik(m)
    data.frame(
      Model  = m_name,
      df     = as.integer(attr(ll, "df")),
      LogLik = as.numeric(ll),
      AIC    = stats::AIC(m),
      BIC    = stats::BIC(m),
      stringsAsFactors = FALSE
    )
  })
  ic_table <- do.call(rbind, ic_rows)
  ic_table$Delta_AIC <- ic_table$AIC - min(ic_table$AIC, na.rm = TRUE)
  ic_table$Delta_BIC <- ic_table$BIC - min(ic_table$BIC, na.rm = TRUE)
  ic_table$Best_AIC  <- ifelse(ic_table$Delta_AIC == 0, "<<< LEGJOBB AIC", "")
  ic_table$Best_BIC  <- ifelse(ic_table$Delta_BIC == 0, "<<< LEGJOBB BIC", "")

  best_aic <- ic_table$Model[which.min(ic_table$AIC)]
  best_bic <- ic_table$Model[which.min(ic_table$BIC)]

  impacts_list <- list()
  if (isTRUE(compute_impacts)) {
    for (m_name in c("SLX", "SAR", "SDEM", "SDM")) {
      m <- models[[m_name]]
      if (!is.null(m)) {
        impacts_list[[m_name]] <- tryCatch(
          spatialreg::impacts(m, listw = listw, R = R_impacts),
          error = function(e) NULL
        )
      }
    }
  }

  list(
    models   = models,
    ic_table = ic_table,
    impacts  = impacts_list,
    best_aic = best_aic,
    best_bic = best_bic,
    errors   = errors
  )
}

#' Nagelkerke pszeudo-R2 és térbeli paraméter (lambda/rho) kinyerése
#'
#' @param model Becsült `Sarlm` vagy `lm` modell.
#' @return Lista: `nagelkerke_r2`, `spatial_param_name`, `spatial_param_value`, `r2`, `adj_r2`.
extract_model_fit_stats <- function(model) {
  if (inherits(model, "Sarlm")) {
    sm <- summary(model, Nagelkerke = TRUE)
    nk <- if (!is.null(sm$NK)) as.numeric(sm$NK) else NA_real_
    sp_name <- if (!is.null(model$lambda)) {
      "Lambda"
    } else if (!is.null(model$rho)) {
      "Rho"
    } else {
      NA_character_
    }
    sp_val <- if (!is.null(model$lambda)) {
      as.numeric(model$lambda)
    } else if (!is.null(model$rho)) {
      as.numeric(model$rho)
    } else {
      NA_real_
    }
    return(list(
      nagelkerke_r2       = nk,
      spatial_param_name  = sp_name,
      spatial_param_value = sp_val,
      r2                  = NA_real_,
      adj_r2              = NA_real_
    ))
  } else if (inherits(model, "lm")) {
    sm <- summary(model)
    return(list(
      nagelkerke_r2       = NA_real_,
      spatial_param_name  = NA_character_,
      spatial_param_value = NA_real_,
      r2                  = as.numeric(sm$r.squared),
      adj_r2              = as.numeric(sm$adj.r.squared)
    ))
  }
  list(
    nagelkerke_r2 = NA_real_, spatial_param_name = NA_character_,
    spatial_param_value = NA_real_, r2 = NA_real_, adj_r2 = NA_real_
  )
}

#' Modell diagnosztikák futtatása (BP, Moran's I, KS, Shapiro-Wilk) és ábrák mentése
#'
#' @param model Becsült `Sarlm` vagy `lm` objektum.
#' @param listw `listw` térbeli súlymátrix.
#' @param geo_sf `sf` térképi objektum az illesztett értékek és reziduálisok térképezéséhez.
#' @param endogen_var Az endogén változó neve `geo_sf`-ben.
#' @param model_label Olvasható modellcímke (pl. "SEM 2022 (Fidesz-KDNP)").
#' @param plots_dir Könyvtár a PNG ábrák mentéséhez (ha NULL, nem ment ábrát).
#' @param file_prefix Fájlnév-előtag az ábrákhoz.
#' @return Lista a teszteredményekkel és a létrehozott ábrák útvonalaival.
run_model_diagnostics <- function(model,
                                  listw,
                                  geo_sf = NULL,
                                  endogen_var = NULL,
                                  model_label = "SEM",
                                  plots_dir = NULL,
                                  file_prefix = "SEM") {
  res <- as.numeric(stats::residuals(model))
  fit <- as.numeric(stats::fitted(model))

  # 1. Homoszkedaszticitás: Breusch-Pagan teszt
  bp_res <- if (inherits(model, "Sarlm")) {
    spatialreg::bptest.Sarlm(model)
  } else if (requireNamespace("lmtest", quietly = TRUE)) {
    lmtest::bptest(model)
  } else {
    NULL
  }

  # 2. Reziduális térbeli autokorreláció: Moran's I
  moran_res <- spdep::moran.test(res, listw)

  # 3. Normalitás: Kolmogorov-Smirnov és Shapiro-Wilk tesztek
  ks_res <- stats::ks.test(res, "pnorm", mean(res), sd(res))
  sw_res <- stats::shapiro.test(res)

  diag_summary <- data.frame(
    Teszt = c(
      "Breusch-Pagan homoszkedaszticitás",
      "Moran's I a reziduálisokon",
      "Kolmogorov-Smirnov normalitás",
      "Shapiro-Wilk normalitás"
    ),
    Statisztika = c(
      if (!is.null(bp_res)) as.numeric(bp_res$statistic) else NA_real_,
      as.numeric(moran_res$estimate[["Moran I statistic"]]),
      as.numeric(ks_res$statistic),
      as.numeric(sw_res$statistic)
    ),
    p_ertek = c(
      if (!is.null(bp_res)) as.numeric(bp_res$p.value) else NA_real_,
      as.numeric(moran_res$p.value),
      as.numeric(ks_res$p.value),
      as.numeric(sw_res$p.value)
    ),
    Megfelelt_alpha_0_05 = c(
      if (!is.null(bp_res)) bp_res$p.value > 0.05 else NA,
      moran_res$p.value > 0.05,
      ks_res$p.value > 0.05,
      sw_res$p.value > 0.05
    ),
    stringsAsFactors = FALSE
  )

  plot_paths <- character()
  if (!is.null(plots_dir)) {
    if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)
    diag_df <- data.frame(residuals = res, fitted = fit, std_res = as.numeric(scale(res)))

    # A) Reziduálisok hisztogramja normális eloszlási görbével (javított magyar feliratok!)
    p_hist <- ggplot2::ggplot(diag_df, ggplot2::aes(x = residuals)) +
      ggplot2::geom_histogram(
        ggplot2::aes(y = ggplot2::after_stat(density)),
        bins = 12, fill = "#4C78A8", color = "white", alpha = 0.85
      ) +
      ggplot2::stat_function(
        fun  = stats::dnorm,
        args = list(mean = mean(res), sd = stats::sd(res)),
        color = "#D62728", linewidth = 1.0
      ) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey30") +
      ggplot2::labs(
        title    = paste0(model_label, " – Reziduálisok eloszlása"),
        subtitle = sprintf("KS p = %.3f | Shapiro–Wilk p = %.3f", ks_res$p.value, sw_res$p.value),
        x        = "Reziduálisok (százalékpont)",
        y        = "Sűrűség"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))

    path_hist <- file.path(plots_dir, paste0(file_prefix, "_reziduum_hisztogram.png"))
    save_ggplot_png(p_hist, path_hist, width = 8, height = 5.5)
    plot_paths <- c(plot_paths, hist = path_hist)

    # B) Standardizált reziduálisok Q-Q diagramja 95%-os konfidencia-intervallummal
    # (car::qqPlot normal-kvantilis pontonkénti sávformulája alapján)
    qq_n     <- nrow(diag_df)
    qq_p     <- stats::ppoints(qq_n)
    qq_z     <- stats::qnorm(qq_p)
    qq_ord   <- sort(diag_df$std_res)
    q_x      <- stats::quantile(qq_ord, probs = c(0.25, 0.75), na.rm = TRUE)
    q_z      <- stats::qnorm(c(0.25, 0.75))
    qq_slope <- diff(q_x) / diff(q_z)
    qq_int   <- q_x[1] - qq_slope * q_z[1]
    qq_fit   <- qq_int + qq_slope * qq_z
    qq_se    <- (qq_slope / stats::dnorm(qq_z)) * sqrt(qq_p * (1 - qq_p) / qq_n)
    qq_crit  <- stats::qnorm(0.975)
    qq_df <- data.frame(
      theoretical = qq_z,
      sample      = qq_ord,
      fit         = qq_fit,
      lower       = qq_fit - qq_crit * qq_se,
      upper       = qq_fit + qq_crit * qq_se
    )

    p_qq <- ggplot2::ggplot(qq_df, ggplot2::aes(x = theoretical)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), fill = "#4C78A8", alpha = 0.16) +
      ggplot2::geom_line(ggplot2::aes(y = lower), linetype = "dashed", color = "#2166AC", linewidth = 0.65) +
      ggplot2::geom_line(ggplot2::aes(y = upper), linetype = "dashed", color = "#2166AC", linewidth = 0.65) +
      ggplot2::geom_line(ggplot2::aes(y = fit), color = "#D62728", linewidth = 0.95) +
      ggplot2::geom_point(ggplot2::aes(y = sample), color = "#1F3A5F", size = 1.9, alpha = 0.85) +
      ggplot2::labs(
        title    = paste0(model_label, " – Normalitás Q–Q diagram"),
        subtitle = sprintf("Shapiro–Wilk W = %.4f (p = %.3f) | 95%%-os konfidencia-intervallum", sw_res$statistic, sw_res$p.value),
        x        = "Elméleti normális kvantilisek",
        y        = "Minta kvantilisek (standardizált reziduálisok)"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))

    path_qq <- file.path(plots_dir, paste0(file_prefix, "_qq_plot.png"))
    save_ggplot_png(p_qq, path_qq, width = 7.5, height = 5.5)
    plot_paths <- c(plot_paths, qq = path_qq)

    # C) Reziduálisok vs. illesztett értékek (homoszkedaszticitás ellenőrzése)
    p_rvf <- ggplot2::ggplot(diag_df, ggplot2::aes(x = fitted, y = residuals)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#D62728", linewidth = 0.8) +
      ggplot2::geom_point(color = "#2C5985", size = 1.9, alpha = 0.78) +
      ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = TRUE, color = "#E67E22", fill = "#FDEBD0", linewidth = 0.8) +
      ggplot2::labs(
        title    = paste0(model_label, " – Reziduálisok és illesztett értékek"),
        subtitle = if (!is.null(bp_res)) sprintf("Breusch–Pagan BP = %.2f (p = %.3f)", bp_res$statistic, bp_res$p.value) else NULL,
        x        = "Illesztett értékek (%)",
        y        = "Reziduálisok (százalékpont)"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))

    path_rvf <- file.path(plots_dir, paste0(file_prefix, "_reziduum_vs_illesztett.png"))
    save_ggplot_png(p_rvf, path_rvf, width = 8, height = 5.5)
    plot_paths <- c(plot_paths, rvf = path_rvf)

    # D) Térképes ábrák (Megfigyelt, Illesztett, Reziduálisok) EOV-ban
    if (!is.null(geo_sf) && !is.null(endogen_var) && endogen_var %in% names(geo_sf)) {
      map_sf <- prepare_plot_sf(geo_sf)
      map_sf$observed_val <- as.numeric(map_sf[[endogen_var]])
      map_sf$fitted_val   <- fit
      map_sf$residual_val <- res

      # Közös színskála a külön PNG-be mentett megfigyelt és illesztett térképhez
      val_range <- range(c(map_sf$observed_val, map_sf$fitted_val), na.rm = TRUE)
      border_lw <- if (nrow(map_sf) > 500L) 0.04 else 0.18

      build_value_map <- function(col_name, map_title) {
        ggplot2::ggplot(map_sf) +
          ggplot2::geom_sf(ggplot2::aes(fill = .data[[col_name]]), color = "grey35", linewidth = border_lw) +
          ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1, limits = val_range, name = "%") +
          ggplot2::labs(title = map_title) +
          ggplot2::theme_void(base_size = 12) +
          ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0.5))
      }

      p_obs <- build_value_map("observed_val", paste0(model_label, " – Tényleges (megfigyelt) értékek"))
      p_fit <- build_value_map("fitted_val",   paste0(model_label, " – Becsült (illesztett) értékek"))

      path_obs <- file.path(plots_dir, paste0(file_prefix, "_megfigyelt_terkep.png"))
      path_fit <- file.path(plots_dir, paste0(file_prefix, "_illesztett_terkep.png"))
      save_ggplot_png(p_obs, path_obs, width = 10, height = 6.2)
      save_ggplot_png(p_fit, path_fit, width = 10, height = 6.2)
      plot_paths <- c(plot_paths, observed_map = path_obs, fitted_map = path_fit)

      # Reziduális térkép szimmetrikus divergens színskálával
      max_abs_res <- max(abs(map_sf$residual_val), na.rm = TRUE)
      p_res_map <- ggplot2::ggplot(map_sf) +
        ggplot2::geom_sf(ggplot2::aes(fill = residual_val), color = "grey35", linewidth = border_lw) +
        ggplot2::scale_fill_gradient2(
          low = "#2166AC", mid = "#F7F7F7", high = "#B2182B",
          midpoint = 0, limits = c(-max_abs_res, max_abs_res),
          name = "Reziduális\n(százalékpont)"
        ) +
        ggplot2::labs(
          title    = paste0(model_label, " – Reziduálisok térbeli eloszlása"),
          subtitle = sprintf("Reziduális Moran's I = %.4f (p = %.3f)",
                             moran_res$estimate[["Moran I statistic"]], moran_res$p.value)
        ) +
        ggplot2::theme_void(base_size = 12) +
        ggplot2::theme(
          plot.title    = ggplot2::element_text(face = "bold", hjust = 0.5),
          plot.subtitle = ggplot2::element_text(hjust = 0.5, color = "grey30")
        )

      path_res_map <- file.path(plots_dir, paste0(file_prefix, "_reziduum_terkep.png"))
      save_ggplot_png(p_res_map, path_res_map, width = 10, height = 6.2)
      plot_paths <- c(plot_paths, residual_map = path_res_map)
    }
  }

  list(
    bp         = bp_res,
    moran      = moran_res,
    ks         = ks_res,
    shapiro    = sw_res,
    summary_df = diag_summary,
    plot_paths = plot_paths
  )
}
