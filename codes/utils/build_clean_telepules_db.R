# ==============================================================================
# build_clean_telepules_db.R
# Egységes, letisztított, UTF-8 kódolású 2018-as és 2022-es településszintű
# térinformatikai adatbázisok (telepules.shp + .dbf + .cpg + .gal + CSV/XLSX)
# előállítása a nyers shape_file_telepules/*/telepules_thin_01_region.shp
# fájlokból (az eredeti forrásfájlok érintetlenül hagyásával).
#
# Futtatás konzolból (projekt gyökérből):
#   Rscript codes/utils/build_clean_telepules_db.R
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(data.table)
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

#' Geometria javítása síkbeli módban (önátmetszések / winding order) és MULTIPOLYGON-ra hozása
repair_telepules_geom <- function(sf_obj) {
  old_s2 <- sf::sf_use_s2()
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  sf::sf_use_s2(FALSE)

  repaired <- suppressMessages(sf::st_make_valid(sf_obj))
  repaired <- suppressWarnings(sf::st_cast(repaired, "MULTIPOLYGON"))
  if (any(!sf::st_is_valid(repaired))) {
    stop("Síkbeli st_make_valid után is maradt érvénytelen geometria!")
  }
  repaired
}

#' Biztonságos DBF oszlopnév-ellenőrzés (max 10 ASCII karakter, egyedi)
validate_dbf_colnames <- function(df, label) {
  nms <- names(df)
  too_long <- nms[nchar(nms, type = "bytes") > 10L]
  if (length(too_long) > 0L) {
    stop(label, ": 10 bájtnál hosszabb DBF oszlopnév: ", paste(too_long, collapse = ", "))
  }
  dups <- nms[duplicated(nms)]
  if (length(dups) > 0L) {
    stop(label, ": duplikált oszlopnév: ", paste(dups, collapse = ", "))
  }
  non_ascii <- nms[grepl("[^A-Za-z0-9_]", nms)]
  if (length(non_ascii) > 0L) {
    stop(label, ": nem ASCII oszlopnév: ", paste(non_ascii, collapse = ", "))
  }
  invisible(TRUE)
}

#' Nyers karakterkódolás biztonságos UTF-8 szövegre alakítása és Budapest NA-k kitöltése
build_block_a_admin <- function(dt) {
  fill_bp <- function(x, val = "Budapest") {
    out <- as.character(x)
    out[is.na(out) | !nzchar(trimws(out))] <- val
    out
  }
  jaraskod_clean <- as.character(dt$JARASKOD)
  jaraskod_clean[is.na(jaraskod_clean)] <- ""

  data.table::data.table(
    POLY_ID    = as.integer(dt$POLY_ID),
    TELEPULES  = as.character(dt$NUTS5NAME),
    KSH_KOD    = as.character(dt$NUTS5KSH),
    RANG       = as.character(dt$NUTS5RANG),
    JARASNEV   = as.character(dt$JARASNEV),
    JARASKOZPO = fill_bp(dt$JARASKOZPO, "Budapest"),
    JARASKOD   = jaraskod_clean,
    MEGYE      = fill_bp(dt$NUTS3NAME, "Budapest"),
    REGIO      = as.character(dt$NUTS2NAME),
    LONGITUDE  = round(as.numeric(dt$LONGITUDE), 6),
    LATITUDE   = round(as.numeric(dt$LATITUDE), 6),
    NEPESSEG20 = as.numeric(dt$NEPESSEG20),
    NO20160101 = as.numeric(dt$NO20160101),
    FERFI20160 = as.numeric(dt$FERFI20160)
  )
}

#' 2018-as letisztított és egységesített attribútumtábla összeállítása
build_clean_2018_dt <- function(raw_dt) {
  a <- build_block_a_admin(raw_dt)

  # B blokk: Endogén választási változók (listás [0,100] fő mutatók + elkülönített egyéni)
  b <- data.table::data.table(
    JOGOSULT18 = as.numeric(raw_dt$NEVJEGYZEK),
    OGY18_MEGJ = as.numeric(raw_dt$MEGJELENT),
    ERVENYES18 = as.numeric(raw_dt$ERVLIS),
    ERVENYTELE = as.numeric(raw_dt$ERVENYTELE),
    FIDESZ18_L = as.numeric(raw_dt$FIDESZ_LIS),
    MGJL18_LA  = as.numeric(raw_dt$RESZVETELA),
    FIDESZ18_A = as.numeric(raw_dt$FIDESZL_AR),
    ELLEN18_LA = as.numeric(raw_dt$OSSZEFOGA3),
    OSSZF_JOBB = as.numeric(raw_dt$OSSZF_JOBB),
    JOBBIK18_A = as.numeric(raw_dt$JOBBIK_ARA),
    MKKP18_LA  = as.numeric(raw_dt$MKKP_ARAN2),
    FAKE18_LA  = as.numeric(raw_dt$FAKE_ARANY),
    FIDESZ18_E = as.numeric(raw_dt$FIDESZ),
    OSSZ18_E   = as.numeric(raw_dt$OSSZEFOGAS),
    MKKP18_E   = as.numeric(raw_dt$MKKP),
    FIDESZ18EA = as.numeric(raw_dt$FIDESZ_ARA),
    OSS18_EA   = as.numeric(raw_dt$OSSZEFOGA2),
    MKKP18_EA  = as.numeric(raw_dt$MKKP_ARANY),
    PROT18_EA  = as.numeric(raw_dt$PROTEST_AR),
    PROTF18_EA = as.numeric(raw_dt$PROTEST_F2)
  )

  # C blokk: Közös, egységesített exogén változók ([0, 100] % skálán, SZJA ezer Ft/fő, DOCTOR1000 /1000 fő)
  c_shared <- data.table::data.table(
    POP18      = as.numeric(raw_dt$POPULATION),
    N0_17      = as.numeric(raw_dt$K_0_17),
    N18_29     = as.numeric(raw_dt$K_18_29),
    N30_39     = as.numeric(raw_dt$K_30_39),
    N40_49     = as.numeric(raw_dt$K_40_49),
    N50_64     = as.numeric(raw_dt$K_50_64),
    N65_X      = as.numeric(raw_dt$K_65_X),
    N0_17AR18  = as.numeric(raw_dt$K_0_17_ARA),
    N18_29AR18 = as.numeric(raw_dt$K_18_29_AR),
    N30_39AR18 = as.numeric(raw_dt$K_30_39_AR),
    N40_49AR18 = as.numeric(raw_dt$K_40_49_AR),
    N50_64AR18 = as.numeric(raw_dt$K5064AR),
    N65_XAR18  = as.numeric(raw_dt$K65XARA),
    ALT8       = as.numeric(raw_dt$ALT8),
    KOZEP      = as.numeric(raw_dt$KOZEP),
    UNI        = as.numeric(raw_dt$UNI),
    ALT8_AR    = as.numeric(raw_dt$ALT82),
    KOZEP_AR   = as.numeric(raw_dt$KOZEP2),
    UNI_AR     = as.numeric(raw_dt$UNI2),
    SZJA_2018  = as.numeric(raw_dt$MUNKAARAN),
    GZDSZRV18  = as.numeric(raw_dt$GAZD_SZER2),
    GAZD_SZERV = as.numeric(raw_dt$GAZD_SZERV),
    MUNKNEL18  = as.numeric(raw_dt$ALLASKER_A),
    KOZFOG18   = as.numeric(raw_dt$KOZFOGARA),
    DOCTOR     = as.numeric(raw_dt$DOCTOR),
    DOCTORYN   = as.integer(raw_dt$DOCTOR > 0),
    DOCTOR1000 = round(1000 * as.numeric(raw_dt$DOCTOR) / as.numeric(raw_dt$POPULATION), 4),
    CULT_1000  = as.numeric(raw_dt$CULT_POG_A),
    JARHIVYN   = as.integer(raw_dt$JAR_HIV_IN),
    KORMABYN   = as.integer(raw_dt$KORMAB_IN),
    STADIONYN  = as.integer(raw_dt$SPORTCSARN),
    ALT_YN     = as.integer(raw_dt$ISKYN),
    GAZYN      = as.integer(raw_dt$GASYN),
    VAROSYN    = as.integer(raw_dt$VAROS3)
  )

  # D blokk: Csak 2018-ban szereplő, nem redundáns exogén változók
  d_only18 <- data.table::data.table(
    TERULET_KM = as.numeric(raw_dt$TERULET_KM),
    OSSZ_ADO   = as.numeric(raw_dt$OSSZ_ADO),
    IPAR_ADO   = as.numeric(raw_dt$IPAR_ADO),
    IDEGFOR_AD = as.numeric(raw_dt$IDEGFOR_AD),
    JOV_ADO    = as.numeric(raw_dt$JOV_ADO),
    KIADAS     = as.numeric(raw_dt$KIADAS),
    SZOC_ADO   = as.numeric(raw_dt$SZOC_ADO),
    KOLCSONTOR = as.numeric(raw_dt$KOLCSONTOR),
    ONK_FIZETE = as.numeric(raw_dt$ONK_FIZETE),
    OSSZ_ADO_A = as.numeric(raw_dt$OSSZ_ADO_A),
    IPAR_ADO_A = as.numeric(raw_dt$IPAR_ADO_A),
    IDEGFOR_A2 = as.numeric(raw_dt$IDEGFOR_A2),
    JOV_ADO_AR = as.numeric(raw_dt$JOV_ADO_AR),
    KIADAS_ARA = as.numeric(raw_dt$KIADAS_ARA),
    SZOC_ADO_A = as.numeric(raw_dt$SZOC_ADO_A),
    KOLCSONTO2 = as.numeric(raw_dt$KOLCSONTO2),
    ONK_FIZET2 = as.numeric(raw_dt$ONK_FIZET2),
    KORLATORT_ = as.numeric(raw_dt$KORLATORT_),
    RESZVENYTA = as.numeric(raw_dt$RESZVENYTA),
    VALLALKOZA = as.numeric(raw_dt$VALLALKOZA),
    ONALLO_VAL = as.numeric(raw_dt$ONALLO_VAL),
    OSTERMELOK = as.numeric(raw_dt$OSTERMELOK),
    LIBRARY    = as.numeric(raw_dt$LIBRARY),
    CINEMA     = as.numeric(raw_dt$CINEMA),
    MUSEUM     = as.numeric(raw_dt$MUSEUM),
    ISM_PROG   = as.numeric(raw_dt$ISM_PROG),
    CULT_PROG  = as.numeric(raw_dt$CULT_PROG),
    HOSPITAL_B = as.numeric(raw_dt$HOSPITAL_B),
    FAMILY_CEN = as.numeric(raw_dt$FAMILY_CEN),
    NURSING_HO = as.numeric(raw_dt$NURSING_HO),
    PSZICH_HOM = as.numeric(raw_dt$PSZICH_HOM),
    ADDICT_HOM = as.numeric(raw_dt$ADDICT_HOM),
    PHARMACY   = as.numeric(raw_dt$PHARMACY),
    OKMANY_IR_ = as.integer(raw_dt$OKMANY_IR_),
    FIREFIGHTE = as.integer(raw_dt$FIREFIGHTE),
    BANK_IN    = as.integer(raw_dt$BANK_IN),
    MENT__LL_I = as.integer(raw_dt$MENT__LL_I),
    ALLASKER   = as.integer(raw_dt$ALLASKER),
    KOZFOG     = as.integer(raw_dt$KOZFOG),
    ALTISK_DB  = as.integer(raw_dt$ALTISK_DB),
    JOV        = as.numeric(raw_dt$JOV),
    MUNKAJOV   = as.numeric(raw_dt$MUNKAJOV),
    JOV_ARANY  = as.numeric(raw_dt$JOV_ARANY),
    H_ZTART_SI = as.integer(raw_dt$H_ZTART_SI),
    LAK_S_LLOM = as.integer(raw_dt$LAK_S_LLOM),
    H_ZTART_S2 = as.numeric(raw_dt$H_ZTART_S2),
    K_30_49_AR = as.numeric(raw_dt$K_30_49_AR),
    KOZSEG     = as.integer(raw_dt$KOZSEG),
    NAGYKOZSEG = as.integer(raw_dt$NAGYKOZSEG),
    VAROS      = as.integer(raw_dt$VAROS),
    MEGYEI_JOG = as.integer(raw_dt$MEGYEI_JOG),
    KERULET    = as.integer(raw_dt$KERULET)
  )

  out <- cbind(a, b, c_shared, d_only18)
  validate_dbf_colnames(out, "Település 2018")
  out
}

#' 2022-es letisztított és egységesített attribútumtábla összeállítása
build_clean_2022_dt <- function(raw_dt) {
  a <- build_block_a_admin(raw_dt)

  # B blokk: Valódi listás teljes pontosságú arányok [0,100] + egyéni [0,100] + trimmelt listás
  b <- data.table::data.table(
    JOGOSULT22 = as.numeric(raw_dt$JOGOSULT22),
    OGY22_MEGJ = as.numeric(raw_dt$OGY22_MEGJ),
    ERVENYES22 = as.numeric(raw_dt$ERVENYES23),
    ERVENYTELE = as.numeric(raw_dt$ERVENYTEL2),
    FIDESZ22_L = as.numeric(raw_dt$FIDESZ22_L),
    ELLENZEK22 = as.numeric(raw_dt$ELLENZEK23),
    MIHZNK22_L = as.numeric(raw_dt$MI_HAZANK3),
    MKKP22_L   = as.numeric(raw_dt$MKKP22_L),
    MEMO22_L   = as.numeric(raw_dt$MEMO22_L),
    EGYEB22_L  = as.numeric(raw_dt$EGYEB22_L),
    EGYEB22_LT = as.numeric(raw_dt$EGYEB22_L_),
    MGJL_LA    = round(100 * as.numeric(raw_dt$OGY22_MEGJ) / as.numeric(raw_dt$JOGOSULT22), 4),
    ERV_LA     = round(100 * as.numeric(raw_dt$ERVENYES23) / as.numeric(raw_dt$OGY22_MEG2), 4),
    ERVTEL_LA  = round(100 * as.numeric(raw_dt$ERVENYTEL2) / as.numeric(raw_dt$OGY22_MEG2), 4),
    FIDESZ_LA  = round(100 * as.numeric(raw_dt$FIDESZ22_L) / as.numeric(raw_dt$ERVENYES23), 4),
    ELLEN_LA   = round(100 * as.numeric(raw_dt$ELLENZEK23) / as.numeric(raw_dt$ERVENYES23), 4),
    MIHZNK_LA  = round(100 * as.numeric(raw_dt$MI_HAZANK3) / as.numeric(raw_dt$ERVENYES23), 4),
    MKKP_LA    = round(100 * as.numeric(raw_dt$MKKP22_L)   / as.numeric(raw_dt$ERVENYES23), 4),
    MEMO_LA    = round(100 * as.numeric(raw_dt$MEMO22_L)   / as.numeric(raw_dt$ERVENYES23), 4),
    EGYEB_LA   = round(100 * as.numeric(raw_dt$EGYEB22_L)  / as.numeric(raw_dt$ERVENYES23), 4),
    FIDESZ22EA = as.numeric(raw_dt$FIDESZ_100),
    ELLEN22_EA = as.numeric(raw_dt$ELL_100),
    MIHZNK22EA = as.numeric(raw_dt$MIHZNK_100),
    MKKP22_EA  = as.numeric(raw_dt$MKKP_100),
    MEMO22_EA  = as.numeric(raw_dt$MEMO_100),
    EGYEB22_EA = as.numeric(raw_dt$EGYEB22_E4),
    MGJ_005    = as.numeric(raw_dt$MGJ_005),
    MGJ_0075   = as.numeric(raw_dt$MGJ_0075),
    MGJ_01     = as.numeric(raw_dt$MGJ_01),
    FIDESZ_L00 = as.numeric(raw_dt$FIDESZ_L00),
    FIDESZ_L07 = as.numeric(raw_dt$FIDESZ_L07),
    FIDESZ_L01 = as.numeric(raw_dt$FIDESZ_L01),
    ELLEN_L005 = as.numeric(raw_dt$ELLEN_L005),
    ELLEN_L075 = as.numeric(raw_dt$ELLEN_L075),
    ELLEN_L01  = as.numeric(raw_dt$ELLEN_L01),
    MHZNK_L005 = as.numeric(raw_dt$MHZNK_L005),
    MHZNK_L075 = as.numeric(raw_dt$MHZNK_L075),
    MHZNK_L01  = as.numeric(raw_dt$MHZNK_L01)
  )

  # C blokk: Közös exogén változók ([0, 100] % skála, SZJA ezer Ft/fő, DOCTOR1000 /1000 fő)
  c_shared <- data.table::data.table(
    POP21      = as.numeric(raw_dt$POP21),
    N0_17      = as.numeric(raw_dt$N0_17),
    N18_29     = as.numeric(raw_dt$N18_29),
    N30_39     = as.numeric(raw_dt$N30_39),
    N40_49     = as.numeric(raw_dt$N40_49),
    N50_64     = as.numeric(raw_dt$N50_64),
    N65_X      = as.numeric(raw_dt$N65_X),
    N0_17AR21  = round(100 * as.numeric(raw_dt$N0_17AR21), 4),
    N18_29AR21 = round(100 * as.numeric(raw_dt$N18_29AR21), 4),
    N30_39AR21 = round(100 * as.numeric(raw_dt$N30_39AR21), 4),
    N40_49AR21 = round(100 * as.numeric(raw_dt$N40_49AR21), 4),
    N50_64AR21 = round(100 * as.numeric(raw_dt$N50_64AR21), 4),
    N65_XAR21  = round(100 * as.numeric(raw_dt$N65_XAR21), 4),
    ALT8       = as.numeric(raw_dt$ALT_ISK),
    KOZEP      = as.numeric(raw_dt$KOZEP_ISK),
    UNI        = as.numeric(raw_dt$UNI3),
    ALT8_AR    = round(100 * as.numeric(raw_dt$ALT82), 4),
    KOZEP_AR   = round(100 * as.numeric(raw_dt$KOZEP2), 4),
    UNI_AR     = round(100 * as.numeric(raw_dt$UNI2), 4),
    SZJA_2020  = as.numeric(raw_dt$SZJA10002),
    GZDSZRV21  = as.numeric(raw_dt$GZDSZRV21),
    GAZD_SZERV = as.numeric(raw_dt$GAZDSZERVD),
    MUNKNEL21  = as.numeric(raw_dt$MUNKNEL21),
    KOZFOG21   = as.numeric(raw_dt$KOZFOG21),
    DOCTOR     = as.numeric(raw_dt$DOCTOR),
    DOCTORYN   = as.integer(raw_dt$DOCTORYN),
    DOCTOR1000 = round(1000 * as.numeric(raw_dt$DOCTOR) / as.numeric(raw_dt$POP21), 4),
    KULTREND10 = as.numeric(raw_dt$KULTREND10),
    JARHIVYN   = as.integer(raw_dt$JARHIVYN),
    KORMABYN   = as.integer(raw_dt$KORMABYN),
    STADIONYN  = as.integer(raw_dt$STADIONYN),
    ALT_YN     = as.integer(raw_dt$ALT_YN),
    GAZYN      = as.integer(raw_dt$GAZYN),
    VAROSYN    = as.integer(raw_dt$VAROS2021)
  )

  # D blokk: Csak 2022-ben szereplő, nem redundáns exogén változók
  d_only22 <- data.table::data.table(
    MUNKA180   = as.numeric(raw_dt$MUNKA180),
    MUNKA365   = as.numeric(raw_dt$MUNKA365),
    KOZMUNKA   = as.numeric(raw_dt$KOZMUNKA),
    GAZFUTES   = as.numeric(raw_dt$GAZFUTES),
    GAZFOGY    = as.numeric(raw_dt$GAZFOGY),
    USZODAYN   = as.integer(raw_dt$USZODAYN),
    SZJA       = as.numeric(raw_dt$SZJA),
    SZJA1000   = as.numeric(raw_dt$SZJA1000),
    ISMRESZ100 = as.numeric(raw_dt$ISMRESZ100),
    CIVIL      = as.numeric(raw_dt$CIVIL),
    NONPROFIT  = as.numeric(raw_dt$NONPROFIT),
    GZDSZRV10  = as.numeric(raw_dt$GAZDSZRV10),
    ALLNEP19   = as.numeric(raw_dt$ALLNEP19),
    POPULATION = as.numeric(raw_dt$POPULATION),
    N15_X      = as.numeric(raw_dt$N15_X),
    N19_X      = as.numeric(raw_dt$N19_X),
    N30_X      = as.numeric(raw_dt$N30_X),
    VAROS2020  = as.integer(raw_dt$VAROSYN)
  )

  out <- cbind(a, b, c_shared, d_only22)
  validate_dbf_colnames(out, "Település 2022")
  out
}

#' Shapefile + .cpg + Queen .gal + UTF-8 CSV írása
write_clean_year <- function(src_shp, out_shp, out_gal, out_csv, builder_fn, year_label) {
  cat("\n---", year_label, "építése ---\n")
  raw_sf <- sf::read_sf(src_shp, options = "ENCODING=WINDOWS-1250")
  raw_dt <- data.table::as.data.table(sf::st_drop_geometry(raw_sf))

  clean_dt <- builder_fn(raw_dt)
  repaired_geom <- repair_telepules_geom(sf::st_geometry(raw_sf))
  clean_sf <- sf::st_sf(as.data.frame(clean_dt), geometry = repaired_geom)

  dir.create(dirname(out_shp), recursive = TRUE, showWarnings = FALSE)
  sf::st_write(clean_sf, out_shp, layer_options = "ENCODING=UTF-8", delete_dsn = TRUE, quiet = TRUE)

  # Explicit UTF-8 .cpg fájl biztosítása Windows / QGIS / R kompatibilitáshoz
  cpg_path <- sub("\\.shp$", ".cpg", out_shp, ignore.case = TRUE)
  writeLines("UTF-8", cpg_path, useBytes = TRUE)

  # Tiszta Queen szomszédsági gráf (.gal) mentése POLY_ID kulccsal
  old_s2 <- sf::sf_use_s2()
  sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  nb <- spdep::poly2nb(clean_sf, queen = TRUE, row.names = as.character(clean_dt$POLY_ID))
  spdep::write.nb.gal(nb, out_gal, oldstyle = FALSE, shpfile = basename(out_shp), ind = "POLY_ID")

  data.table::fwrite(clean_dt, out_csv)
  cat(sprintf(
    "Kész (%s): %d sor x %d oszlop | .shp + .gal (links=%d, islands=%d) -> %s\n",
    year_label, nrow(clean_dt), ncol(clean_dt),
    sum(spdep::card(nb)), sum(spdep::card(nb) == 0L), out_shp
  ))
  invisible(clean_dt)
}

main <- function() {
  old_s2 <- sf::sf_use_s2()
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  sf::sf_use_s2(FALSE)

  tmp_dir <- file.path(PROJECT_ROOT, "shape_file_telepules/_tmp_build")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  write_clean_year(
    src_shp    = file.path(PROJECT_ROOT, "shape_file_telepules/2018/telepules_thin_01_region.shp"),
    out_shp    = file.path(PROJECT_ROOT, "shape_file_telepules/2018/telepules.shp"),
    out_gal    = file.path(PROJECT_ROOT, "shape_file_telepules/2018/telepules.gal"),
    out_csv    = file.path(tmp_dir, "telepules_2018_clean.csv"),
    builder_fn = build_clean_2018_dt,
    year_label = "Település 2018"
  )

  write_clean_year(
    src_shp    = file.path(PROJECT_ROOT, "shape_file_telepules/2022/telepules_thin_01_region.shp"),
    out_shp    = file.path(PROJECT_ROOT, "shape_file_telepules/2022/telepules.shp"),
    out_gal    = file.path(PROJECT_ROOT, "shape_file_telepules/2022/telepules.gal"),
    out_csv    = file.path(tmp_dir, "telepules_2022_clean.csv"),
    builder_fn = build_clean_2022_dt,
    year_label = "Település 2022"
  )
}

if (!isTRUE(getOption("spatial_reg.library_only", FALSE))) {
  main()
}
