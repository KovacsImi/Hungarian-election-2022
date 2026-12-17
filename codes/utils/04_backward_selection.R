# ==============================================================================
# 04_backward_selection.R
# Általános, többlépcsős backward elimination változószelekciós modul
# ------------------------------------------------------------------------------
# Feladata:
#   - Az előre rögzített 5 változó helyett adatvezérelt változószelekciót
#     végez a járási választási és KSH exogén jelöltlistákon (2018 és 2022 külön).
#   - Megőrzi a többi pipeline visszafelé kompatibilitását: a `03_jaras_workflow.R`
#     csak `selection_mode = "backward_bic" / "backward_aic"` esetén hívja meg.
#   - Automatikus adattisztítás és kollinearitás-feloldás:
#       1. Hiányzó, nem numerikus, NA-t tartalmazó vagy konstans oszlopok kizárása
#       2. Tökéletes lineáris függőség (`stats::alias()`) feloldása
#       3. Extrém korreláció (`|r| >= max_cor`, alapértelmezetten 0.98) feloldása
#       4. Numerikus kvázi-alias (`VIF > 1e4`, pl. kerekített faktorok) eltávolítása
#       5. Backward elimination (`stats::step`, BIC `k = log(n)` vagy AIC `k = 2`)
#       6. Iteratív VIF-szűrés (`VIF < 5`)
#       7. Iteratív szignifikancia-tisztítás (`p < 0.05`)
# ==============================================================================

#' Járási backward elimination tisztított exogén jelöltlisták (2018 és 2022)
#'
#' Kizárva: minden részvételi arány, minden más párt eredménye és a GeoDa LISA
#' klaszterkódok (`*_CL`, `LISA_CL`).
#'
#' @param year Évszám (`2018` vagy `2022`).
#' @return Karaktervektor a jelölt változónevekkel.
get_jaras_backward_candidates <- function(year) {
  yr <- as.character(year)
  if (identical(yr, "2018")) {
    return(c(
      "POP18", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR18", "N18_29AR18", "N30_39AR18", "N40_49AR18", "N50_64AR18", "N65_XAR18",
      "GZDSZRV18", "DOCTOR", "KORMABYN", "STADIONYN", "MUNKNEL18", "KOZFOG18",
      "DOCTOR1000", "SZJA_2018", "MUNKA180", "UNI", "ALT8", "KOZEP",
      "ALT8_AR", "KOZEP_AR", "UNI_AR", "TERULET_KM", "OSSZ_ADO", "IPAR_ADO",
      "IDEGFOR_AD", "JOV_ADO", "KIADAS", "SZOC_ADO", "KOLCSONTOR", "ONK_FIZETE",
      "GAZD_SZERV", "KORLATORT_", "RESZVENYTA", "VALLALKOZA", "ONALLO_VAL",
      "OSTERMELOK", "LIBRARY", "CINEMA", "MUSEUM", "THEATER", "ISM_PROG",
      "CULT_PROG", "HOSPITAL_B", "FAMILY_CEN", "NURSING_HO", "PSZICH_HOM",
      "ADDICT_HOM", "PHARMACY", "JAR_HIV_IN", "OKMANY_IR_", "FIREFIGHTE",
      "BANK_IN", "MENT__LL_I", "OSSZ_ADO_A", "OSSZ_ADO_2", "IPAR_ADO_A",
      "IDEGFOR_A2", "JOV_ADO_AR", "KIADAS_ARA", "SZOC_ADO_A", "KOLCSONTO2",
      "ONK_FIZET2", "FAC_ONKORM", "FAC_ONKOR2", "FAC_GAZDSZ", "FAC_OSTERM",
      "FAC_KULT1", "FAC_KULT2", "FAC_EGESZS", "FAC_EGESZ2", "FAC_INTEZ1",
      "FAC_INTEZ2", "ALLASKER", "KOZFOG", "SZJA_JOV_A", "SZJAMUNK", "CULT_1000",
      "KOZSEG2", "VAROS2", "VAROS3", "GASARANY", "KOZSEGARAN", "VAROSARANY"
    ))
  }
  if (identical(yr, "2022")) {
    return(c(
      "POP21", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR21", "N18_29AR21", "N30_39AR21", "N40_49AR21", "N50_64AR21", "N65_XAR21",
      "MUNKA180", "KORMABYN", "STADIONYN", "DOCTOR", "DOCTOR1000", "GZDSZRV21",
      "SZJA_2020", "KOZFOG21", "MUNKNEL21", "UNI", "ALT8", "KOZEP",
      "ALT8_AR", "KOZEP_AR", "UNI_AR", "KOZMUNKA", "MUNKA365", "GAZFUTES",
      "GAZFOGY", "USZODAYN", "ALLNEP19", "SZJA", "SZJA1000", "KULTREND10",
      "ISMRESZ100", "CIVIL", "NONPROFIT", "GZDSZRV100", "POPULATION"
    ))
  }
  stop("Ismeretlen év a jelöltlistához: ", year)
}

#' Településszintű backward elimination tisztított exogén jelöltlisták (2018 és 2022)
#'
#' Kizárva minden azonosító, név/koordináta és endogén választási változó;
#' tartalmazza a letisztított C + D exogén blokk összes változóját.
get_telepules_backward_candidates <- function(year, attr_dt = NULL) {
  yr <- as.character(year)
  cands <- if (identical(yr, "2018")) {
    c(
      "POP18", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR18", "N18_29AR18", "N30_39AR18", "N40_49AR18", "N50_64AR18", "N65_XAR18",
      "ALT8", "KOZEP", "UNI", "ALT8_AR", "KOZEP_AR", "UNI_AR",
      "SZJA_2018", "GZDSZRV18", "GAZD_SZERV", "MUNKNEL18", "KOZFOG18",
      "DOCTOR", "DOCTORYN", "DOCTOR1000", "CULT_1000",
      "JARHIVYN", "KORMABYN", "STADIONYN", "ALT_YN", "GAZYN", "VAROSYN",
      "TERULET_KM", "OSSZ_ADO", "IPAR_ADO", "IDEGFOR_AD", "JOV_ADO", "KIADAS",
      "SZOC_ADO", "KOLCSONTOR", "ONK_FIZETE", "OSSZ_ADO_A", "IPAR_ADO_A",
      "IDEGFOR_A2", "JOV_ADO_AR", "KIADAS_ARA", "SZOC_ADO_A", "KOLCSONTO2", "ONK_FIZET2",
      "KORLATORT_", "RESZVENYTA", "VALLALKOZA", "ONALLO_VAL", "OSTERMELOK",
      "LIBRARY", "CINEMA", "MUSEUM", "ISM_PROG", "CULT_PROG",
      "HOSPITAL_B", "FAMILY_CEN", "NURSING_HO", "PSZICH_HOM", "ADDICT_HOM", "PHARMACY",
      "OKMANY_IR_", "FIREFIGHTE", "BANK_IN", "MENT__LL_I",
      "ALLASKER", "KOZFOG", "ALTISK_DB", "JOV", "MUNKAJOV", "JOV_ARANY",
      "H_ZTART_SI", "LAK_S_LLOM", "H_ZTART_S2", "K_30_49_AR",
      "KOZSEG", "NAGYKOZSEG", "VAROS", "MEGYEI_JOG", "KERULET"
    )
  } else if (identical(yr, "2022")) {
    c(
      "POP21", "N0_17", "N18_29", "N30_39", "N40_49", "N50_64", "N65_X",
      "N0_17AR21", "N18_29AR21", "N30_39AR21", "N40_49AR21", "N50_64AR21", "N65_XAR21",
      "ALT8", "KOZEP", "UNI", "ALT8_AR", "KOZEP_AR", "UNI_AR",
      "SZJA_2020", "GZDSZRV21", "GAZD_SZERV", "MUNKNEL21", "KOZFOG21",
      "DOCTOR", "DOCTORYN", "DOCTOR1000", "KULTREND10",
      "JARHIVYN", "KORMABYN", "STADIONYN", "ALT_YN", "GAZYN", "VAROSYN",
      "MUNKA180", "MUNKA365", "KOZMUNKA", "GAZFUTES", "GAZFOGY", "USZODAYN",
      "SZJA", "SZJA1000", "ISMRESZ100", "CIVIL", "NONPROFIT", "GZDSZRV10",
      "ALLNEP19", "POPULATION", "N15_X", "N19_X", "N30_X", "VAROS2020"
    )
  } else {
    stop("Ismeretlen év a települési jelöltlistához: ", year)
  }
  if (!is.null(attr_dt)) intersect(cands, names(attr_dt)) else cands
}

#' Kanonikus prioritási sorrend alias / |r| >= 0.98 döntetlenekhez
default_backward_priority_vars <- function() {
  c(
    "N65_XAR18", "N65_XAR21", "UNI_AR", "POP18", "POP21", "SZJA_2018", "SZJA_2020",
    "GZDSZRV18", "GZDSZRV21", "MUNKNEL18", "MUNKNEL21", "KOZFOG18", "KOZFOG21",
    "DOCTOR1000", "MUNKA180",
    "N0_17AR18", "N0_17AR21", "N18_29AR18", "N18_29AR21",
    "N50_64AR18", "N50_64AR21", "N30_39AR18", "N30_39AR21", "N40_49AR18", "N40_49AR21",
    "KOZEP_AR", "ALT8_AR", "KORMABYN", "STADIONYN", "DOCTOR", "UNI", "KOZEP", "ALT8"
  )
}

#' Évpáros változóátnevezési térkép (2018 -> egységesített 2022-es névtér)
default_year_pair_rename_map_18 <- function() {
  c(
    "N65_XAR18"  = "N65_XAR21",
    "UNI_AR"     = "UNI_AR",
    "POP18"      = "POP21",
    "SZJA_2018"  = "SZJA_2020",
    "GZDSZRV18"  = "GZDSZRV21",
    "MUNKNEL18"  = "MUNKNEL21",
    "KOZFOG18"   = "KOZFOG21",
    "N0_17AR18"  = "N0_17AR21",
    "N18_29AR18" = "N18_29AR21",
    "N30_39AR18" = "N30_39AR21",
    "N40_49AR18" = "N40_49AR21",
    "N50_64AR18" = "N50_64AR21"
  )
}

#' Átfogó magyar változócímke-szótár publikációs táblázatokhoz
jaras_full_covariate_labels <- function() {
  c(
    "(Intercept)" = "Constant",
    # Közös / egységesített évpárok (2018 és 2022)
    "N65_XAR21"   = "65 év felettiek aránya",
    "UNI_AR"      = "Felsőfokú végzettségűek aránya",
    "POP21"       = "Lakónépesség száma",
    "SZJA_2020"   = "1 főre jutó SZJA adóalap 1000 forintban",
    "GZDSZRV21"   = "Gazdasági szervezetek száma 1000 főre",
    "MUNKNEL21"   = "Nyilvántartott álláskeresők száma 1000 főre",
    "KOZFOG21"    = "Közfoglalkoztatottak száma 1000 főre",
    "MUNKA180"    = "180 napon túli álláskeresők száma 1000 főre",
    "DOCTOR1000"  = "Háziorvosok száma 1000 főre",
    "N0_17AR21"   = "0–17 évesek aránya",
    "N18_29AR21"  = "18–29 évesek aránya",
    "N30_39AR21"  = "30–39 évesek aránya",
    "N40_49AR21"  = "40–49 évesek aránya",
    "N50_64AR21"  = "50–64 évesek aránya",
    "KOZEP_AR"    = "Középfokú végzettségűek aránya",
    "ALT8_AR"     = "8 általános iskolát végzettek aránya",
    "KORMABYN"    = "Kormányablakok száma (db)",
    "STADIONYN"   = "Sportcsarnokok, sportlétesítmények száma (db)",
    "DOCTOR"      = "Háziorvosok száma (fő)",
    "UNI"         = "Egyetemet végzettek száma (fő)",
    "KOZEP"       = "Középiskolát végzettek száma (fő)",
    "ALT8"        = "8 általánost végzettek száma (fő)",
    # Csak 2018-as adatbázisban szereplő jelöltek (és 2018-as nevű évpárok egyéves mátrixhoz)
    "N65_XAR18"   = "65 év felettiek aránya",
    "POP18"       = "Lakónépesség száma",
    "SZJA_2018"   = "1 főre jutó SZJA adóalap 1000 forintban",
    "GZDSZRV18"   = "Gazdasági szervezetek száma 1000 főre",
    "MUNKNEL18"   = "Nyilvántartott álláskeresők száma 1000 főre",
    "KOZFOG18"    = "Közfoglalkoztatottak száma 1000 főre",
    "N0_17AR18"   = "0–17 évesek aránya",
    "N18_29AR18"  = "18–29 évesek aránya",
    "N30_39AR18"  = "30–39 évesek aránya",
    "N40_49AR18"  = "40–49 évesek aránya",
    "N50_64AR18"  = "50–64 évesek aránya",
    "TERULET_KM"  = "Járás területe (km²)",
    "RESZVENYTA"  = "Részvénytársaságok száma (db)",
    "PHARMACY"    = "Közforgalmú gyógyszertárak száma (db)",
    "LIBRARY"     = "Települési könyvtárak száma (db)",
    "MUSEUM"      = "Múzeumok száma (db)",
    "CINEMA"      = "Mozik száma (db)",
    "FIREFIGHTE"  = "Tűzoltóságok száma (db)",
    "KOZFOG"      = "Közfoglalkoztatottak száma (fő)",
    "OSTERMELOK"  = "Mezőgazdasági őstermelők száma (db)",
    "SZOC_ADO"    = "Szociális adó",
    "OSSZ_ADO_2"  = "Önkormányzati összes adóbevétel / fő",
    "IPAR_ADO_A"  = "Iparűzési adóbevétel / fő",
    "CULT_PROG"   = "Kulturális rendezvények száma (db)",
    "ISM_PROG"    = "Ismeretterjesztő rendezvények száma (db)",
    "FAC_KULT2"   = "Kulturális alapellátás faktor 2",
    "FAC_EGESZ2"  = "Szociális-egészségügyi ellátottság faktor 2",
    "FAC_INTEZ2"  = "Közigazgatási ügyfélszolgálat faktor 2",
    "VAROS2"      = "Városok száma a járásban (db)",
    "VAROS3"      = "Kisvárosok száma (db)",
    # Csak 2022-es adatbázisban szereplő jelöltek
    "CIVIL"       = "Civil szervezetek száma (db)",
    "NONPROFIT"   = "Nonprofit szervezetek száma (db)",
    "USZODAYN"    = "Uszoda, fürdő, gyógyfürdő száma (db)",
    "KULTREND10"  = "Kulturális rendezvények résztvevői 1000 főre",
    "ISMRESZ100"  = "Ismeretterjesztő rendezvények résztvevői 1000 főre",
    "GAZFUTES"    = "Gázfűtési fogyasztók száma (db)",
    "GAZFOGY"     = "Háztartási gázfogyasztók száma (db)",
    "MUNKA365"    = "Egy éven túli álláskeresők száma 1000 főre",
    "SZJA"        = "SZJA adóalapot képező jövedelem (Ft)",
    "SZJA1000"    = "1 főre jutó SZJA adóalap 1000 Ft-ban (2019)",
    # Közös / településszintű kiegészítő exogén változók (aláhúzásjel nélkül)
    "GAZD_SZERV"  = "Regisztrált gazdasági szervezetek száma (db)",
    "DOCTORYN"    = "Háziorvos megléte (0/1)",
    "JARHIVYN"    = "Járási hivatal megléte (0/1)",
    "ALT_YN"      = "Általános iskola megléte (0/1)",
    "GAZYN"       = "Gázfogyasztás / hálózat megléte (0/1)",
    "VAROSYN"     = "Város vagy fővárosi kerület (0/1)",
    "VAROS2020"   = "Város jogállás 2020-ban (0/1)",
    "CULT_1000"   = "Kulturális rendezvények 1000 főre",
    "K_30_49_AR"  = "30–49 évesek aránya",
    "ALLISK_DB"   = "Általános iskolai feladatellátási helyek száma (db)",
    "ALTISK_DB"   = "Általános iskolai feladatellátási helyek száma (db)",
    "KORLATORT_"  = "Kft.-k száma (db)",
    "VALLALKOZA"  = "Vállalkozások száma (db)",
    "ONALLO_VAL"  = "Önálló vállalkozók száma (db)",
    "OSSZ_ADO"    = "Önkormányzati összes adóbevétel",
    "IPAR_ADO"    = "Helyi iparűzési adóbevétel",
    "IDEGFOR_AD"  = "Idegenforgalmi adóbevétel",
    "JOV_ADO"     = "Jövedelemadó-jellegű bevétel",
    "KIADAS"      = "Önkormányzati összes kiadás",
    "KOLCSONTOR"  = "Kölcsöntörlesztés",
    "ONK_FIZETE"  = "Önkormányzati fizetési kötelezettségek",
    "OSSZ_ADO_A"  = "Egy főre jutó összes adóbevétel",
    "IDEGFOR_A2"  = "Egy főre jutó idegenforgalmi adó",
    "JOV_ADO_AR"  = "Egy főre jutó jövedelemadó",
    "KIADAS_ARA"  = "Egy főre jutó önkormányzati kiadás",
    "SZOC_ADO_A"  = "Egy főre jutó szociális mutató",
    "KOLCSONTO2"  = "Egy főre jutó kölcsöntörlesztés",
    "ONK_FIZET2"  = "Egy főre jutó önkormányzati kifizetés",
    "HOSPITAL_B"  = "Kórházi ágyak száma (db)",
    "FAMILY_CEN"  = "Családsegítő központok száma (db)",
    "NURSING_HO"  = "Idősek otthonainak száma (db)",
    "PSZICH_HOM"  = "Pszichiátriai otthonok száma (db)",
    "ADDICT_HOM"  = "Szenvedélybetegek otthonainak száma (db)",
    "OKMANY_IR_"  = "Okmányiroda megléte (0/1)",
    "BANK_IN"     = "Bankfiók megléte (0/1)",
    "MENT__LL_I"  = "Mentőállomás megléte (0/1)",
    "ALLASKER"    = "Nyilvántartott álláskeresők száma (fő)",
    "JOV"         = "Összes SZJA-jövedelem (Ft)",
    "MUNKAJOV"    = "Munkaviszonyból származó SZJA-jövedelem (Ft)",
    "JOV_ARANY"   = "1 főre jutó összes SZJA-jövedelem (Ft)",
    "H_ZTART_SI"  = "Háztartási gázfogyasztók száma (db)",
    "LAK_S_LLOM"  = "Lakásállomány száma (db)",
    "H_ZTART_S2"  = "Gázzal ellátott lakások mutatója",
    "KOZSEG"      = "Község jogállás (0/1)",
    "NAGYKOZSEG"  = "Nagyközség jogállás (0/1)",
    "VAROS"       = "Város jogállás (0/1)",
    "MEGYEI_JOG"  = "Megyei jogú város (0/1)",
    "KERULET"     = "Budapesti kerület (0/1)",
    "KOZMUNKA"    = "Közfoglalkoztatottak 1000 főre (bázis)",
    "ALLNEP19"    = "Állandó népesség 2019 (fő)",
    "POPULATION"  = "Állandó népesség 2020 (fő)",
    "N15_X"       = "15 éves és idősebb népesség (fő)",
    "N19_X"       = "19 éves és idősebb népesség (fő)",
    "N30_X"       = "30 éves és idősebb népesség (fő)",
    "GZDSZRV10"   = "Gazdasági szervezetek 1000 főre (bázis)"
  )
}

#' Közös determinisztikus előszűrés (1–4. lépés) backward elimination jelöltlistákhoz
#'
#' Kizárja a hiányzó / nem numerikus / NA / konstans oszlopokat, majd feloldja
#' a tökéletes lineáris alias-okat, a `max_cor` küszöb feletti korrelációkat és
#' a numerikus kvázi-alias (`VIF > near_alias_vif`) összefüggéseket a kanonikus
#' prioritási sorrend védelmével.
preclean_backward_candidates <- function(attr_dt,
                                         endogen_var,
                                         candidate_vars,
                                         max_cor = 0.98,
                                         near_alias_vif = 1e4,
                                         priority_vars = default_backward_priority_vars()) {
  dt <- data.table::as.data.table(data.table::copy(attr_dt))
  cands <- unique(candidate_vars)

  rank_var <- function(v) {
    p <- match(v, priority_vars)
    ifelse(is.na(p), 99999L, as.integer(p))
  }

  log_rows <- list()
  append_log <- function(stage, action, var_name, reason, metric = NA_real_) {
    log_rows[[length(log_rows) + 1L]] <<- data.frame(
      Stage    = stage,
      Action   = action,
      Variable = var_name,
      Metric   = round(as.numeric(metric), 4),
      Reason   = reason,
      stringsAsFactors = FALSE
    )
  }

  # 1. Alap tisztítás: hiányzó / nem numerikus / NA / konstans oszlopok kizárása
  keep <- character()
  for (v in cands) {
    if (!v %in% names(dt)) {
      append_log("1_alap_tisztitas", "dropped", v, "Nem szerepel az adatbázisban")
    } else if (!is.numeric(dt[[v]])) {
      append_log("1_alap_tisztitas", "dropped", v, paste0("Nem numerikus oszlop (", class(dt[[v]])[1], ")"))
    } else if (anyNA(dt[[v]])) {
      n_na <- sum(is.na(dt[[v]]))
      append_log("1_alap_tisztitas", "dropped", v, sprintf("Hiányzó (NA) értékek: %d / %d", n_na, nrow(dt)), n_na)
    } else if (length(unique(dt[[v]])) <= 1L) {
      append_log("1_alap_tisztitas", "dropped", v, "Konstans (zéró variancia)")
    } else {
      keep <- c(keep, v)
    }
  }
  if (length(keep) == 0L) stop("Nem maradt használható numerikus jelölt változó!")

  # Kanonikus prioritási sorrend: a védett változók állnak elöl
  keep <- keep[order(rank_var(keep), seq_along(keep))]
  n_after_clean <- length(keep)

  # 2. Tökéletes lineáris függőség (stats::alias) feloldása
  repeat {
    m_tmp <- stats::lm(stats::reformulate(keep, response = endogen_var), data = dt)
    al <- stats::alias(m_tmp)$Complete
    if (is.null(al) || nrow(al) == 0L) break
    drop_v <- rownames(al)[nrow(al)]
    append_log("2_alias", "dropped", drop_v, "Tökéletes lineáris függőség (stats::alias)")
    keep <- setdiff(keep, drop_v)
  }
  n_after_alias <- length(keep)

  # 3. Extrém páronkénti korreláció (|r| >= max_cor) feloldása
  repeat {
    if (length(keep) <= 1L) break
    cm <- abs(stats::cor(as.data.frame(dt[, ..keep])))
    diag(cm) <- 0
    mx <- max(cm, na.rm = TRUE)
    if (!is.finite(mx) || mx < max_cor) break
    idx <- which(cm == mx, arr.ind = TRUE)[1, ]
    v1 <- colnames(cm)[idx[1]]
    v2 <- colnames(cm)[idx[2]]
    r1 <- rank_var(v1)
    r2 <- rank_var(v2)
    drop_v <- if (r1 != r2) {
      if (r1 > r2) v1 else v2
    } else if (mean(cm[v1, ]) >= mean(cm[v2, ])) {
      v1
    } else {
      v2
    }
    other_v <- if (identical(drop_v, v1)) v2 else v1
    append_log(
      "3_korrelacio", "dropped", drop_v,
      sprintf("Extrém páronkénti korreláció %s változóval (|r| = %.4f >= %.2f)", other_v, mx, max_cor),
      mx
    )
    keep <- setdiff(keep, drop_v)
  }
  n_after_cor <- length(keep)

  # 4. Numerikus kvázi-alias feloldása (pl. kerekített faktorok, 6. korcsoport-arány)
  repeat {
    if (length(keep) <= 1L) break
    m_tmp <- stats::lm(stats::reformulate(keep, response = endogen_var), data = dt)
    vv <- car::vif(m_tmp)
    max_v <- max(vv, na.rm = TRUE)
    if (!is.finite(max_v) || max_v <= near_alias_vif) break
    top_cands <- names(vv[vv >= 0.5 * max_v])
    drop_v <- top_cands[order(-rank_var(top_cands), -vv[top_cands])][1]
    append_log(
      "4_kvazi_alias", "dropped", drop_v,
      sprintf("Numerikus kvázi-alias a teljes modellben (VIF = %.1f > %.0f)", vv[drop_v], near_alias_vif),
      vv[drop_v]
    )
    keep <- setdiff(keep, drop_v)
  }
  n_after_near_alias <- length(keep)

  list(
    data        = dt,
    keep        = keep,
    log_rows    = log_rows,
    counts_base = list(
      raw              = length(cands),
      after_clean      = n_after_clean,
      after_alias      = n_after_alias,
      after_cor        = n_after_cor,
      after_near_alias = n_after_near_alias
    )
  )
}

#' Többlépcsős backward elimination változószelekció OLS alapon
#'
#' @param attr_dt Adattábla (`data.table` / `data.frame`).
#' @param endogen_var Az endogén változó neve.
#' @param candidate_vars Jelölt exogén változónevek vektora.
#' @param criterion `"bic"` (`k = log(n)`) vagy `"aic"` (`k = 2`).
#' @param max_cor Extrém korrelációs küszöb (`|r| >= max_cor`).
#' @param near_alias_vif Numerikus kvázi-alias küszöb (`VIF > near_alias_vif`).
#' @param max_vif Végső iteratív VIF-határ (`VIF < max_vif`).
#' @param alpha_prune Végső p-érték szűrési határ (`p < alpha_prune`; NULL = kihagyva).
#' @param priority_vars Védett változónevek sorrendje döntetlen esetére.
#' @param log_aic_comparison Készüljön-e AIC összehasonlító szelekció is naplózásra.
#' @return Strukturált lista a kiválasztott változókkal, naplóval és végső OLS-szel.
run_backward_variable_selection <- function(attr_dt,
                                            endogen_var,
                                            candidate_vars,
                                            criterion = c("bic", "aic"),
                                            max_cor = 0.98,
                                            near_alias_vif = 1e4,
                                            max_vif = 5,
                                            alpha_prune = 0.05,
                                            priority_vars = default_backward_priority_vars(),
                                            log_aic_comparison = TRUE) {
  criterion <- match.arg(criterion)
  pre <- preclean_backward_candidates(
    attr_dt        = attr_dt,
    endogen_var    = endogen_var,
    candidate_vars = candidate_vars,
    max_cor        = max_cor,
    near_alias_vif = near_alias_vif,
    priority_vars  = priority_vars
  )
  dt <- pre$data
  keep <- pre$keep
  log_rows <- pre$log_rows

  append_log <- function(stage, action, var_name, reason, metric = NA_real_) {
    log_rows[[length(log_rows) + 1L]] <<- data.frame(
      Stage    = stage,
      Action   = action,
      Variable = var_name,
      Metric   = round(as.numeric(metric), 4),
      Reason   = reason,
      stringsAsFactors = FALSE
    )
  }

  # 5. Backward elimination (BIC vagy AIC)
  df_mod <- as.data.frame(dt[, c(endogen_var, keep), with = FALSE])
  m_full <- stats::lm(stats::reformulate(keep, response = endogen_var), data = df_mod)
  k_pen <- if (identical(criterion, "bic")) log(nrow(df_mod)) else 2
  m_step <- stats::step(m_full, direction = "backward", k = k_pen, trace = 0)
  cur <- setdiff(names(stats::coef(m_step)), "(Intercept)")

  step_dropped <- setdiff(keep, cur)
  for (dv in step_dropped) {
    append_log(
      paste0("5_backward_", criterion), "dropped", dv,
      sprintf("Backward elimination (%s, k = %.2f) kiejtette", toupper(criterion), k_pen)
    )
  }
  n_after_step <- length(cur)

  aic_comp_vars <- NULL
  if (isTRUE(log_aic_comparison)) {
    k_alt <- if (identical(criterion, "bic")) 2 else log(nrow(df_mod))
    m_alt <- stats::step(m_full, direction = "backward", k = k_alt, trace = 0)
    aic_comp_vars <- setdiff(names(stats::coef(m_alt)), "(Intercept)")
  }

  # 6. Iteratív VIF-szűrés (VIF < max_vif)
  while (length(cur) > 1L) {
    mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
    vv <- car::vif(mc)
    if (max(vv, na.rm = TRUE) < max_vif) break
    dv <- names(which.max(vv))
    append_log(
      "6_vif_szures", "dropped", dv,
      sprintf("Iteratív VIF-szűrés (VIF = %.2f >= %.1f)", vv[dv], max_vif),
      vv[dv]
    )
    cur <- setdiff(cur, dv)
  }
  n_after_vif <- length(cur)

  # 7. Végső iteratív p-érték tisztítás (p < alpha_prune)
  if (!is.null(alpha_prune) && is.finite(alpha_prune)) {
    while (length(cur) > 1L) {
      mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
      sm <- summary(mc)$coefficients
      rhs_rows <- setdiff(rownames(sm), "(Intercept)")
      pvals <- sm[rhs_rows, "Pr(>|t|)"]
      if (max(pvals, na.rm = TRUE) < alpha_prune) break
      dv <- names(which.max(pvals))
      append_log(
        "7_p_ertek_tisztitas", "dropped", dv,
        sprintf("Nem szignifikáns OLS együttható (p = %.4f >= %.2f)", pvals[dv], alpha_prune),
        pvals[dv]
      )
      cur <- setdiff(cur, dv)
    }
  }

  # Végső OLS és kollinearitási mutatók
  final_formula <- stats::reformulate(cur, response = endogen_var)
  final_ols <- stats::lm(final_formula, data = df_mod)
  final_ols$call$formula <- final_formula
  final_vif <- if (length(cur) > 1L) car::vif(final_ols) else NULL
  final_coll <- if (length(cur) > 1L) olsrr::ols_coll_diag(final_ols) else NULL

  sm_final <- summary(final_ols)$coefficients
  for (sv in cur) {
    p_fin <- if (sv %in% rownames(sm_final)) sm_final[sv, "Pr(>|t|)"] else NA_real_
    v_fin <- if (!is.null(final_vif) && sv %in% names(final_vif)) final_vif[[sv]] else NA_real_
    append_log(
      "8_vegleges", "selected", sv,
      sprintf("Bent maradt (VIF = %.2f, OLS p = %.4f)", v_fin, p_fin),
      p_fin
    )
  }

  log_df <- data.table::rbindlist(log_rows, fill = TRUE)

  list(
    endogen_var        = endogen_var,
    criterion          = criterion,
    selected_vars      = cur,
    formula            = final_formula,
    candidate_pool     = keep,
    aic_comparison     = aic_comp_vars,
    final_ols          = final_ols,
    final_vif          = final_vif,
    final_coll_diag    = final_coll,
    log_df             = as.data.frame(log_df),
    counts             = list(
      raw              = pre$counts_base$raw,
      after_clean      = pre$counts_base$after_clean,
      after_alias      = pre$counts_base$after_alias,
      after_cor        = pre$counts_base$after_cor,
      after_near_alias = pre$counts_base$after_near_alias,
      after_step       = n_after_step,
      after_vif        = n_after_vif,
      final            = length(cur)
    )
  )
}

#' Backward elimination szelekciós napló exportálása UTF-8 TXT és CSV fájlba
#'
#' @param sel_res `run_backward_variable_selection()` kimenete.
#' @param out_txt TXT fájl útvonala.
#' @param out_csv CSV fájl útvonala.
#' @param title Naplócím.
export_backward_selection_logs <- function(sel_res,
                                           out_txt,
                                           out_csv,
                                           title = "Backward elimination változószelekciós napló") {
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(sel_res$log_df, out_csv)

  cnt <- sel_res$counts
  alt_label <- if (identical(sel_res$criterion, "bic")) "AIC" else "BIC"

  capture_to_txt(
    file_path = out_txt,
    title     = title,
    expr      = {
      cat("Endogén változó:", sel_res$endogen_var, "\n")
      cat("Fő szelekciós kritérium:", toupper(sel_res$criterion), "\n")
      cat(sprintf(
        "Lépcsőzetes szűrés (változószám): Nyers (%d) -> Tisztított (%d) -> Alias-mentes (%d) -> Korreláció-szűrt (%d) -> Kvázi-alias (%d) -> Step %s (%d) -> VIF<5 (%d) -> Végső (%d)\n\n",
        cnt$raw, cnt$after_clean, cnt$after_alias, cnt$after_cor,
        cnt$after_near_alias, toupper(sel_res$criterion), cnt$after_step,
        cnt$after_vif, cnt$final
      ))
      cat("Kiválasztott végső exogén változók (", cnt$final, " db):\n  ",
          paste(sel_res$selected_vars, collapse = ", "), "\n\n", sep = "")
      if (!is.null(sel_res$aic_comparison)) {
        cat("Összehasonlító ", alt_label, " step() kimenet (", length(sel_res$aic_comparison), " db):\n  ",
            paste(sel_res$aic_comparison, collapse = ", "), "\n\n", sep = "")
      }
      cat("--- Végső OLS modell összegzése ---\n")
      print(summary(sel_res$final_ols))
      if (!is.null(sel_res$final_vif)) {
        cat("\n--- Végső VIF értékek ---\n")
        print(sel_res$final_vif)
      }
      if (!is.null(sel_res$final_coll_diag)) {
        cat("\n--- Végső Condition Index / kollinearitás ---\n")
        print(sel_res$final_coll_diag)
      }
      cat("\n--- Teljes kizárási / megtartási napló ---\n")
      print(sel_res$log_df, row.names = FALSE)
    }
  )

  invisible(sel_res$log_df)
}

# ==============================================================================
# MODELLENKÉNTI P-ÉRTÉK RANGSOR SZERINTI BIC BACKWARD ELIMINATION (6 MODELL)
# ==============================================================================

#' Becsült modell (OLS/SLX/SAR/SEM/SDEM/SDM) változóinak effektív p-értéke
#'
#' `SLX`, `SDEM` és `SDM` esetén minden $X_j$ változóra $p_{\text{eff}} = \min(p_{X_j}, p_{WX_j})$.
extract_model_var_pvals <- function(mod, model_name, cur_vars) {
  sm <- summary(mod)
  cm <- if (!is.null(sm$Coef)) sm$Coef else sm$coefficients
  p_col <- ncol(cm)
  rn <- rownames(cm)

  res <- vapply(cur_vars, function(v) {
    px <- if (v %in% rn) as.numeric(cm[v, p_col]) else NA_real_
    if (model_name %in% c("SLX", "SDEM", "SDM")) {
      lag_v <- paste0("lag.", v)
      pwx <- if (lag_v %in% rn) as.numeric(cm[lag_v, p_col]) else NA_real_
      cand <- c(px, pwx)
      cand <- cand[!is.na(cand)]
      if (length(cand) == 0L) 1.0 else min(cand)
    } else {
      if (is.na(px)) 1.0 else px
    }
  }, numeric(1))
  names(res) <- cur_vars
  res
}

#' Egy adott regressziós modell (`OLS`, `SLX`, `SAR`, `SEM`, `SDEM`, `SDM`) becslése
fit_single_model_for_selection <- function(model_name, vars, endogen_var, df_mod, listw, trs = NULL) {
  reg_formula <- stats::reformulate(vars, response = endogen_var)
  if (identical(model_name, "OLS")) {
    m <- stats::lm(reg_formula, data = df_mod)
    m$call$formula <- reg_formula
    return(m)
  }
  switch(
    model_name,
    SLX  = run_spatial_fit_call("lmSLX",      reg_formula, df_mod, listw, trs = trs),
    SAR  = run_spatial_fit_call("lagsarlm",   reg_formula, df_mod, listw, trs = trs),
    SEM  = run_spatial_fit_call("errorsarlm", reg_formula, df_mod, listw, trs = trs),
    SDEM = run_spatial_fit_call("errorsarlm", reg_formula, df_mod, listw, list(etype = "emixed"), trs = trs),
    SDM  = run_spatial_fit_call("lagsarlm",   reg_formula, df_mod, listw, list(type = "mixed"), trs = trs),
    stop("Ismeretlen modell típus: ", model_name)
  )
}

#' Biztonságos induló változószámra szűkítés iteratív OLS p-érték elhagyással
cap_starting_candidates_ols <- function(df_mod, endogen_var, pool_vars, max_vars) {
  cur <- pool_vars
  dropped <- list()
  while (length(cur) > max_vars) {
    mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
    sm <- summary(mc)$coefficients
    rhs <- setdiff(rownames(sm), "(Intercept)")
    pvals <- sm[rhs, "Pr(>|t|)"]
    dv <- names(which.max(pvals))
    dropped[[length(dropped) + 1L]] <- data.frame(
      Stage    = "4b_start_cap",
      Action   = "dropped",
      Variable = dv,
      Metric   = round(as.numeric(pvals[dv]), 4),
      Reason   = sprintf("Kezdeti változókorlát (max %d változó, előzetes OLS p = %.4f)", max_vars, pvals[dv]),
      stringsAsFactors = FALSE
    )
    cur <- setdiff(cur, dv)
  }
  list(vars = cur, dropped_log = dropped)
}

#' Egyetlen térbeli vagy OLS modell p-érték rangsor szerinti BIC backward elimination futtatása
#'
#' @param attr_dt Adattábla.
#' @param listw `listw` Queen súlymátrix.
#' @param endogen_var Endogén változó neve.
#' @param model_name `"OLS"`, `"SLX"`, `"SAR"`, `"SEM"`, `"SDEM"` vagy `"SDM"`.
#' @param candidate_vars Jelölt exogén változónevek.
#' @param criterion `"bic"` (alapértelmezett) vagy `"aic"`.
#' @param max_start_vars Induló maximális változószám (alapértelmezett: 28 OLS/SAR/SEM, 18 SLX/SDEM/SDM).
#' @param lookahead_k Hány további p-érték rangsor szerinti jelöltet próbáljon meg, ha a #1 nem csökkenti a BIC-t.
#' @param precleaned Opcionális előre lefuttatott `preclean_backward_candidates()` kimenet.
#' @return Részletes modell- és szelekcióseredmény-lista.
run_single_model_spatial_backward <- function(attr_dt,
                                              listw,
                                              endogen_var,
                                              model_name = c("OLS", "SLX", "SAR", "SEM", "SDEM", "SDM"),
                                              candidate_vars,
                                              criterion = c("bic", "aic"),
                                              max_start_vars = NULL,
                                              max_cor = 0.98,
                                              near_alias_vif = 1e4,
                                              max_vif = 5,
                                              alpha_prune = 0.05,
                                              lookahead_k = 2L,
                                              priority_vars = default_backward_priority_vars(),
                                              precleaned = NULL,
                                              trs = NULL) {
  model_name <- match.arg(model_name)
  criterion  <- match.arg(criterion)
  if (is.null(max_start_vars)) {
    max_start_vars <- if (model_name %in% c("SLX", "SDEM", "SDM")) 18L else 28L
  }

  pre <- if (!is.null(precleaned)) {
    precleaned
  } else {
    preclean_backward_candidates(
      attr_dt        = attr_dt,
      endogen_var    = endogen_var,
      candidate_vars = candidate_vars,
      max_cor        = max_cor,
      near_alias_vif = near_alias_vif,
      priority_vars  = priority_vars
    )
  }

  dt <- pre$data
  pool <- pre$keep
  log_rows <- pre$log_rows
  append_log <- function(stage, action, var_name, reason, metric = NA_real_) {
    log_rows[[length(log_rows) + 1L]] <<- data.frame(
      Stage    = stage,
      Action   = action,
      Variable = var_name,
      Metric   = round(as.numeric(metric), 4),
      Reason   = reason,
      stringsAsFactors = FALSE
    )
  }

  df_mod <- as.data.frame(dt[, c(endogen_var, pool), with = FALSE])

  # 4/b. Szabadságfok- és konvergenciavédelmi kezdőkorlát
  capped <- cap_starting_candidates_ols(df_mod, endogen_var, pool, max_start_vars)
  cur <- capped$vars
  if (length(capped$dropped_log) > 0L) {
    log_rows <- c(log_rows, capped$dropped_log)
  }
  n_after_cap <- length(cur)

  # Kezdő modell biztonságos illesztése (ha nem konvergál, OLS p szerint szűkítjük tovább)
  get_ic <- function(m) if (identical(criterion, "bic")) stats::BIC(m) else stats::AIC(m)
  safe_fit <- function(vars) {
    tryCatch(
      fit_single_model_for_selection(model_name, vars, endogen_var, df_mod, listw, trs = trs),
      error = function(e) NULL
    )
  }

  cur_mod <- safe_fit(cur)
  while (is.null(cur_mod) && length(cur) > 2L) {
    mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
    sm <- summary(mc)$coefficients
    pvals <- sm[setdiff(rownames(sm), "(Intercept)"), "Pr(>|t|)"]
    dv <- names(which.max(pvals))
    append_log(
      "4c_start_convergence", "dropped", dv,
      sprintf("Kezdeti %s illesztési hiba miatti visszalépés (OLS p = %.4f)", model_name, pvals[dv]),
      pvals[dv]
    )
    cur <- setdiff(cur, dv)
    cur_mod <- safe_fit(cur)
  }
  if (is.null(cur_mod)) stop("A(z) ", model_name, " kezdőmodell nem becsülhető.")

  # 5. P-érték rangsor szerinti BIC/AIC backward elimination
  ic_name <- toupper(criterion)
  stage_bw <- paste0("5_backward_p_", criterion)
  repeat {
    if (length(cur) <= 1L) break
    cur_ic <- get_ic(cur_mod)
    pvals  <- extract_model_var_pvals(cur_mod, model_name, cur)
    ranked <- names(sort(pvals, decreasing = TRUE))
    n_try  <- min(length(ranked), 1L + as.integer(lookahead_k))

    accepted <- FALSE
    for (dv in ranked[seq_len(n_try)]) {
      cand_vars <- setdiff(cur, dv)
      cand_mod  <- safe_fit(cand_vars)
      if (!is.null(cand_mod)) {
        cand_ic <- get_ic(cand_mod)
        if (cand_ic < cur_ic) {
          delta_ic <- cand_ic - cur_ic
          append_log(
            stage_bw, "dropped", dv,
            sprintf(
              "%s p = %.4f | %s: %.2f -> %.2f (Delta = %.2f)",
              model_name, pvals[[dv]], ic_name, cur_ic, cand_ic, delta_ic
            ),
            pvals[[dv]]
          )
          cur <- cand_vars
          cur_mod <- cand_mod
          accepted <- TRUE
          break
        }
      }
    }
    if (!accepted) break
  }
  n_after_bw <- length(cur)

  # 6. Iteratív VIF-szűrés (VIF < max_vif)
  while (length(cur) > 1L) {
    mc <- stats::lm(stats::reformulate(cur, response = endogen_var), data = df_mod)
    vv <- car::vif(mc)
    if (max(vv, na.rm = TRUE) < max_vif) break
    dv <- names(which.max(vv))
    cand_vars <- setdiff(cur, dv)
    cand_mod <- safe_fit(cand_vars)
    if (is.null(cand_mod)) break
    append_log(
      "6_vif_szures", "dropped", dv,
      sprintf("Iteratív VIF-szűrés (VIF = %.2f >= %.1f)", vv[[dv]], max_vif),
      vv[[dv]]
    )
    cur <- cand_vars
    cur_mod <- cand_mod
  }
  n_after_vif <- length(cur)

  # 7. Végső p-érték tisztítás az adott modell saját tesztjei alapján (p < alpha_prune)
  if (!is.null(alpha_prune) && is.finite(alpha_prune)) {
    while (length(cur) > 1L) {
      pvals <- extract_model_var_pvals(cur_mod, model_name, cur)
      if (max(pvals, na.rm = TRUE) < alpha_prune) break
      dv <- names(which.max(pvals))
      cand_vars <- setdiff(cur, dv)
      cand_mod <- safe_fit(cand_vars)
      if (is.null(cand_mod)) break
      append_log(
        "7_p_ertek_tisztitas", "dropped", dv,
        sprintf("Nem szignifikáns %s együttható (p_eff = %.4f >= %.2f)", model_name, pvals[[dv]], alpha_prune),
        pvals[[dv]]
      )
      cur <- cand_vars
      cur_mod <- cand_mod
    }
  }

  # Végső mutatók és diagnosztika
  final_formula <- stats::reformulate(cur, response = endogen_var)
  final_ols <- stats::lm(final_formula, data = df_mod)
  final_ols$call$formula <- final_formula
  final_vif <- if (length(cur) > 1L) car::vif(final_ols) else NULL
  final_coll <- if (length(cur) > 1L) olsrr::ols_coll_diag(final_ols) else NULL
  final_pvals <- extract_model_var_pvals(cur_mod, model_name, cur)

  for (sv in cur) {
    v_fin <- if (!is.null(final_vif) && sv %in% names(final_vif)) final_vif[[sv]] else NA_real_
    append_log(
      "8_vegleges", "selected", sv,
      sprintf("Bent maradt %s modellben (VIF = %.2f, p_eff = %.4f)", model_name, v_fin, final_pvals[[sv]]),
      final_pvals[[sv]]
    )
  }

  fit_stats <- extract_model_fit_stats(cur_mod)
  ll <- stats::logLik(cur_mod)

  list(
    model_name      = model_name,
    endogen_var     = endogen_var,
    criterion       = criterion,
    selected_vars   = cur,
    formula         = final_formula,
    model           = cur_mod,
    fit_stats       = fit_stats,
    aic             = stats::AIC(cur_mod),
    bic             = stats::BIC(cur_mod),
    loglik          = as.numeric(ll),
    df              = as.integer(attr(ll, "df")),
    final_vif       = final_vif,
    final_coll_diag = final_coll,
    final_pvals     = final_pvals,
    log_df          = as.data.frame(data.table::rbindlist(log_rows, fill = TRUE)),
    counts          = c(
      pre$counts_base,
      list(
        after_cap = n_after_cap,
        after_bw  = n_after_bw,
        after_vif = n_after_vif,
        final     = length(cur)
      )
    )
  )
}

#' Mind a 6 modellre (`OLS`, `SLX`, `SAR`, `SEM`, `SDEM`, `SDM`) külön futó backward elimination
run_per_model_spatial_backward <- function(attr_dt,
                                           listw,
                                           endogen_var,
                                           candidate_vars,
                                           models = c("OLS", "SLX", "SAR", "SEM", "SDEM", "SDM"),
                                           criterion = "bic",
                                           max_start_map = c(OLS = 28L, SAR = 28L, SEM = 28L, SLX = 18L, SDEM = 18L, SDM = 18L),
                                           max_cor = 0.98,
                                           near_alias_vif = 1e4,
                                           max_vif = 5,
                                           alpha_prune = 0.05,
                                           lookahead_k = 2L,
                                           priority_vars = default_backward_priority_vars(),
                                           trs = NULL) {
  pre <- preclean_backward_candidates(
    attr_dt        = attr_dt,
    endogen_var    = endogen_var,
    candidate_vars = candidate_vars,
    max_cor        = max_cor,
    near_alias_vif = near_alias_vif,
    priority_vars  = priority_vars
  )

  per_model <- list()
  for (m_nm in models) {
    cap_n <- if (m_nm %in% names(max_start_map)) max_start_map[[m_nm]] else 20L
    per_model[[m_nm]] <- run_single_model_spatial_backward(
      attr_dt        = attr_dt,
      listw          = listw,
      endogen_var    = endogen_var,
      model_name     = m_nm,
      candidate_vars = candidate_vars,
      criterion      = criterion,
      max_start_vars = cap_n,
      max_cor        = max_cor,
      near_alias_vif = near_alias_vif,
      max_vif        = max_vif,
      alpha_prune    = alpha_prune,
      lookahead_k    = lookahead_k,
      priority_vars  = priority_vars,
      precleaned     = pre,
      trs            = trs
    )
  }

  ic_rows <- lapply(models, function(m_nm) {
    res <- per_model[[m_nm]]
    fs <- res$fit_stats
    r2_val <- if (!is.na(fs$nagelkerke_r2)) fs$nagelkerke_r2 else fs$r2
    sp_txt <- if (!is.na(fs$spatial_param_name)) {
      sprintf("%s = %.2f", fs$spatial_param_name, fs$spatial_param_value)
    } else {
      "—"
    }
    data.frame(
      Model         = m_nm,
      k             = length(res$selected_vars),
      df            = res$df,
      LogLik        = res$loglik,
      AIC           = res$aic,
      BIC           = res$bic,
      Fit_R2_or_NK  = r2_val,
      Spatial_Param = sp_txt,
      Selected_Vars = paste(res$selected_vars, collapse = ", "),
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

  # Változó-szelekciós mátrix összeállítása (együttható + szignifikancia csillagok)
  dict_labs <- jaras_full_covariate_labels()
  all_sel_vars <- unique(unlist(lapply(per_model, function(r) r$selected_vars)))
  stars_fn <- function(p) {
    if (is.na(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01)  return("**")
    if (p < 0.05)  return("*")
    ""
  }
  fmt_coef <- function(b, p) {
    if (is.na(b)) return("—")
    ax <- abs(b)
    num_s <- if (ax == 0 || ax >= 0.01) formatC(b, format = "f", digits = 2) else if (ax >= 1e-4) formatC(b, format = "f", digits = 4) else formatC(b, format = "f", digits = 6)
    paste0(num_s, stars_fn(p))
  }

  mat_df <- data.frame(
    Variable = all_sel_vars,
    Valtozo  = vapply(all_sel_vars, function(v) {
      if (v %in% names(dict_labs)) unname(dict_labs[[v]]) else v
    }, character(1)),
    stringsAsFactors = FALSE
  )

  for (m_nm in models) {
    res <- per_model[[m_nm]]
    sm <- summary(res$model)
    cm <- if (!is.null(sm$Coef)) sm$Coef else sm$coefficients
    p_col <- ncol(cm)
    rn <- rownames(cm)
    mat_df[[m_nm]] <- vapply(all_sel_vars, function(v) {
      if (!v %in% res$selected_vars) return("—")
      sx <- if (v %in% rn) fmt_coef(cm[v, 1], cm[v, p_col]) else "—"
      if (m_nm %in% c("SLX", "SDEM", "SDM")) {
        lv <- paste0("lag.", v)
        swx <- if (lv %in% rn) fmt_coef(cm[lv, 1], cm[lv, p_col]) else "—"
        paste0("X: ", sx, " | WX: ", swx)
      } else {
        sx
      }
    }, character(1))
  }

  list(
    endogen_var         = endogen_var,
    criterion           = criterion,
    models_res          = per_model,
    ic_table            = ic_table,
    best_aic            = best_aic,
    best_bic            = best_bic,
    selection_matrix_df = mat_df,
    precleaned          = pre
  )
}

#' Egyéni modell backward szelekciós napló exportálása (TXT + CSV)
export_per_model_selection_log <- function(single_res, out_txt, out_csv, title) {
  dir.create(dirname(out_txt), recursive = TRUE, showWarnings = FALSE)
  dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(single_res$log_df, out_csv)

  cnt <- single_res$counts
  capture_to_txt(
    file_path = out_txt,
    title     = title,
    expr      = {
      cat("Modell típus:", single_res$model_name, "| Endogén változó:", single_res$endogen_var, "\n")
      cat("Szelekciós kritérium:", toupper(single_res$criterion), "(p-érték rangsor szerint)\n")
      cat(sprintf(
        "Szűrési lánc: Nyers (%d) -> Tisztított (%d) -> Alias (%d) -> Korreláció (%d) -> Kvázi-alias (%d) -> Cap (%d) -> Backward (%d) -> VIF<5 (%d) -> Végső (%d)\n\n",
        cnt$raw, cnt$after_clean, cnt$after_alias, cnt$after_cor,
        cnt$after_near_alias, cnt$after_cap, cnt$after_bw, cnt$after_vif, cnt$final
      ))
      cat("Kiválasztott végső változók (", cnt$final, " db):\n  ",
          paste(single_res$selected_vars, collapse = ", "), "\n\n", sep = "")
      cat(sprintf("AIC = %.2f | BIC = %.2f | LogLik = %.2f | df = %d\n\n",
                  single_res$aic, single_res$bic, single_res$loglik, single_res$df))
      cat("--- Végső becsült modell összegzése ---\n")
      if (inherits(single_res$model, "Sarlm")) {
        print(summary(single_res$model, Nagelkerke = TRUE))
      } else {
        print(summary(single_res$model))
      }
      if (!is.null(single_res$final_vif)) {
        cat("\n--- Végső VIF értékek ---\n")
        print(single_res$final_vif)
      }
      if (!is.null(single_res$final_coll_diag)) {
        cat("\n--- Végső Condition Index / kollinearitás ---\n")
        print(single_res$final_coll_diag)
      }
      cat("\n--- Részletes szelekciós napló ---\n")
      print(single_res$log_df, row.names = FALSE)
    }
  )
  invisible(single_res$log_df)
}

#' Egy adott év teljes modellenkénti backward elimination munkafolyamata
#'
#' Mind a 6 modellre (`OLS`, `SLX`, `SAR`, `SEM`, `SDEM`, `SDM`) külön futtatja le
#' a p-érték rangsor szerinti BIC/AIC szelekciót, elmenti az egyéni naplókat,
#' diagnosztikákat és `impacts()` eredményeket, majd a BIC-győztes modellre
#' elkészíti a teljes ábrasort.
run_per_model_jaras_year_analysis <- function(year,
                                              endogen_var,
                                              topic_label,
                                              out_base,
                                              candidate_vars = NULL,
                                              criterion = "bic",
                                              models = c("OLS", "SLX", "SAR", "SEM", "SDEM", "SDM"),
                                              primary_model = "auto",
                                              convert_uni_to_pct = TRUE,
                                              convert_edu_to_pct = TRUE,
                                              impacts_R = 500,
                                              seed = 2022,
                                              selection_opts = list(),
                                              shp_rel = NULL,
                                              gal_rel = NULL,
                                              use_gal_directly = FALSE,
                                              trs = NULL) {
  options(scipen = 7)
  out_dirs <- init_output_dirs(out_base)
  project_root <- find_project_root()

  if (is.null(shp_rel)) shp_rel <- sprintf("shape_file_jaras/%s/jaras.shp", year)
  if (is.null(gal_rel)) gal_rel <- sprintf("shape_file_jaras/%s/jaras.gal", year)
  shp_path <- file.path(project_root, shp_rel)
  gal_path <- file.path(project_root, gal_rel)
  loaded <- load_jaras_data(
    shp_path           = shp_path,
    convert_uni_to_pct = convert_uni_to_pct,
    convert_edu_to_pct = convert_edu_to_pct
  )
  geo_sf <- loaded$geo
  attr_dt <- loaded$data

  if (is.null(candidate_vars)) {
    candidate_vars <- get_jaras_backward_candidates(year)
  }

  id_col <- intersect(c("POLY_ID", "FIRST_JARA", "JARASNEV", "TELEPULES"), names(attr_dt))[1]
  weights <- if (isTRUE(use_gal_directly) && file.exists(gal_path)) {
    gal_nb <- spdep::read.gal(gal_path, region.id = as.character(attr_dt[[id_col]]))
    list(
      nb            = gal_nb,
      listw         = spdep::nb2listw(gal_nb, style = "W", zero.policy = FALSE),
      gal_identical = TRUE
    )
  } else {
    build_queen_weights(
      geo_sf        = geo_sf,
      gal_path      = if (file.exists(gal_path)) gal_path else NULL,
      region_id_col = id_col,
      style         = "W"
    )
  }
  listw <- weights$listw

  # Nagy (N > 500) hálónál egyszer számoljuk ki a Monte Carlo nyomelemeket (`trW`)
  if (length(listw$neighbours) > 500L && is.null(trs)) {
    suppressPackageStartupMessages(library(Matrix))
    set.seed(seed)
    trs <- spatialreg::trW(methods::as(listw, "CsparseMatrix"), type = "MC")
  }

  unit_label <- if (nrow(attr_dt) > 500L) "Települések száma (N):" else "Járások száma (N):"
  capture_to_txt(
    file_path = file.path(out_dirs$txt, "01_adatok_es_sulymatrix.txt"),
    title     = paste0(topic_label, " – Adatbetöltés és Queen súlymátrix"),
    expr      = {
      cat("Betöltött shapefile:", shp_path, "\n")
      cat(unit_label, nrow(attr_dt), "| Változók száma:", ncol(attr_dt), "\n")
      cat("Endogén változó:", endogen_var, "| Jelölt exogén változók száma:", length(candidate_vars), "\n")
      if (!is.null(trs)) {
        cat("Ritkamátrixos (Matrix + trW) gyorsítás aktiválva (N > 500).\n")
      }
      print(summary(weights$nb))
      if (!is.na(weights$gal_identical)) {
        cat("\nQueen szomszédság / GAL egyezés:", weights$gal_identical, "\n")
      }
    }
  )

  # Modellenkénti backward elimination futtatása mind a 6 modellre
  bw_args <- c(
    list(
      attr_dt        = attr_dt,
      listw          = listw,
      endogen_var    = endogen_var,
      candidate_vars = candidate_vars,
      models         = models,
      criterion      = criterion,
      trs            = trs
    ),
    selection_opts
  )
  pm_res <- do.call(run_per_model_spatial_backward, bw_args)

  # Egyéni szelekciós naplók, diagnosztikák és impacts minden modellre
  all_diags <- list()
  all_impacts <- list()
  diag_rows <- list()

  for (m_nm in names(pm_res$models_res)) {
    m_res <- pm_res$models_res[[m_nm]]
    export_per_model_selection_log(
      single_res = m_res,
      out_txt    = file.path(out_dirs$txt,    sprintf("02_%s_backward_log_%s.txt", m_nm, year)),
      out_csv    = file.path(out_dirs$tables, sprintf("%s_backward_log_%s.csv", m_nm, year)),
      title      = sprintf("%s (%s) – %s backward elimination napló", topic_label, year, m_nm)
    )

    d_obj <- run_model_diagnostics(
      model       = m_res$model,
      listw       = listw,
      geo_sf      = NULL,
      endogen_var = NULL,
      model_label = sprintf("%s (%s)", topic_label, m_nm),
      plots_dir   = NULL
    )
    all_diags[[m_nm]] <- d_obj
    diag_rows[[m_nm]] <- cbind(Model = m_nm, d_obj$summary_df)

    all_impacts[[m_nm]] <- compute_model_impacts(
      model      = m_res$model,
      model_name = m_nm,
      listw      = listw,
      R          = impacts_R,
      seed       = seed,
      trs        = trs
    )
  }

  diag_all_df <- do.call(rbind, diag_rows)
  rownames(diag_all_df) <- NULL
  data.table::fwrite(
    diag_all_df,
    file.path(out_dirs$tables, sprintf("diagnosztika_osszes_modell_%s.csv", year))
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "03_osszes_modell_summary_es_diagnosztika.txt"),
    title     = sprintf("%s (%s) – Mind a 6 modell összegzése, diagnosztikája és impacts", topic_label, year),
    expr      = {
      for (m_nm in names(pm_res$models_res)) {
        m_res <- pm_res$models_res[[m_nm]]
        cat("\n", paste(rep("=", 68), collapse = ""), "\n", sep = "")
        cat(sprintf("MODELL: %s (k = %d | df = %d | AIC = %.1f | BIC = %.1f)\n",
                    m_nm, length(m_res$selected_vars), m_res$df, m_res$aic, m_res$bic))
        cat("Változók:", paste(m_res$selected_vars, collapse = ", "), "\n")
        cat(paste(rep("=", 68), collapse = ""), "\n")
        if (inherits(m_res$model, "Sarlm")) {
          print(summary(m_res$model, Nagelkerke = TRUE))
        } else {
          print(summary(m_res$model))
        }
        cat("\n--- Diagnosztikai próbák ---\n")
        print(all_diags[[m_nm]]$summary_df, row.names = FALSE)
        if (!is.null(all_impacts[[m_nm]])) {
          cat("\n--- Spillover hatások (impacts) ---\n")
          print(summary(all_impacts[[m_nm]], zstats = TRUE, short = TRUE))
        }
      }
    }
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, "04_modell_osszehasonlitas_AIC_BIC.txt"),
    title     = sprintf("%s (%s) – Modellenkénti szelekciós AIC / BIC összehasonlítás", topic_label, year),
    expr      = {
      print(pm_res$ic_table, row.names = FALSE)
      cat("\nLegjobb modell AIC alapján:", pm_res$best_aic, "\n")
      cat("Legjobb modell BIC alapján:", pm_res$best_bic, "\n")
    }
  )
  data.table::fwrite(pm_res$ic_table, file.path(out_dirs$tables, sprintf("AIC_BIC_%s.csv", year)))

  # Nyertes modell (BIC alapján) + standardizált változata + azonos változós OLS
  chosen_name <- if (identical(primary_model, "auto")) pm_res$best_bic else primary_model
  chosen_res  <- pm_res$models_res[[chosen_name]]
  best_vars   <- chosen_res$selected_vars

  prep_raw <- prepare_regression_data(attr_dt, endogen_var, best_vars, standardize = FALSE)
  prep_std <- prepare_regression_data(attr_dt, endogen_var, best_vars, standardize = TRUE)

  ols_same <- stats::lm(prep_raw$formula, data = prep_raw$data)
  ols_same$call$formula <- prep_raw$formula
  ols_same_std <- stats::lm(prep_std$formula, data = prep_std$data)
  ols_same_std$call$formula <- prep_std$formula

  primary_mod <- chosen_res$model
  primary_std <- fit_single_model_for_selection(chosen_name, best_vars, endogen_var, prep_std$data, listw, trs = trs)

  imp_raw <- all_impacts[[chosen_name]]
  imp_std <- compute_model_impacts(primary_std, chosen_name, listw, R = impacts_R, seed = seed, trs = trs)

  sm_primary <- if (inherits(primary_mod, "Sarlm")) summary(primary_mod, Nagelkerke = TRUE) else summary(primary_mod)
  coef_mat <- if (!is.null(sm_primary$Coef)) sm_primary$Coef else sm_primary$coefficients
  coef_df <- as.data.frame(coef_mat)
  coef_df$Valtozo <- rownames(coef_df)
  coef_df <- coef_df[, c("Valtozo", setdiff(names(coef_df), "Valtozo"))]
  utils::write.csv(
    coef_df,
    file.path(out_dirs$tables, sprintf("%s_%s_egyutthatok.csv", chosen_name, year)),
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  file_prefix <- paste0(chosen_name, substr(as.character(year), 3, 4))
  diag_best <- run_model_diagnostics(
    model       = primary_mod,
    listw       = listw,
    geo_sf      = geo_sf,
    endogen_var = endogen_var,
    model_label = paste0(topic_label, " (", chosen_name, ")"),
    plots_dir   = out_dirs$plots,
    file_prefix = file_prefix
  )

  capture_to_txt(
    file_path = file.path(out_dirs$txt, sprintf("05_nyertes_%s_diagnosztika.txt", tolower(chosen_name))),
    title     = sprintf("%s (%s) – Nyertes %s modell diagnosztika", topic_label, year, chosen_name),
    expr      = {
      cat("Kiválasztott győztes modell (BIC):", chosen_name, "\n")
      cat("Kiválasztott változók (", length(best_vars), " db): ", paste(best_vars, collapse = ", "), "\n\n", sep = "")
      print(sm_primary)
      cat("\n--- Standardizált ", chosen_name, " modell (béta súlyok) ---\n", sep = "")
      print(if (inherits(primary_std, "Sarlm")) summary(primary_std, Nagelkerke = TRUE) else summary(primary_std))
      if (!is.null(imp_raw)) {
        cat("\n--- Nyers ", chosen_name, " spillover hatások (impacts) ---\n", sep = "")
        print(summary(imp_raw, zstats = TRUE, short = TRUE))
        cat("\n--- Standardizált ", chosen_name, " spillover hatások (impacts) ---\n", sep = "")
        print(summary(imp_std, zstats = TRUE, short = TRUE))
      }
      cat("\n--- Diagnosztikai próbák összesítő táblázata ---\n")
      print(diag_best$summary_df, row.names = FALSE)
      if (!is.null(diag_best$bp)) print(diag_best$bp)
      print(diag_best$moran)
      print(diag_best$ks)
      print(diag_best$shapiro)
    }
  )

  invisible(list(
    year           = year,
    endogen_var    = endogen_var,
    exogen_vars    = best_vars,
    geo            = geo_sf,
    data           = attr_dt,
    weights        = weights,
    per_model_res  = pm_res,
    all_diags      = all_diags,
    all_impacts    = all_impacts,
    primary_name   = chosen_name,
    primary        = primary_mod,
    primary_std    = primary_std,
    ols_same       = ols_same,
    ols_same_std   = ols_same_std,
    impacts_raw    = imp_raw,
    impacts_std    = imp_std,
    trs            = trs,
    diagnostics    = diag_best,
    out_dirs       = out_dirs
  ))
}

