# -*- coding: utf-8 -*-
"""
clean_valtozo_leiras.py

Letisztázza a projekt gyökerében található `Változó_leírás.xlsx` munkafüzetet:
  1. Eltávolítja az elavult piszkozat munkalapokat (`Járás Codebook 2022`, régi `Település Codebook 2022`)
     és a `Település&Járás kapcsolat` felesleges/hibás ellenőrző oszlopait (`D:J`).
  2. Közvetlenül kiolvassa a `shape_file_jaras/{2018,2022}/jaras.dbf` és a
     `shape_file_telepules/{2018,2022}/telepules.dbf` fejlécét és első adatrekordját,
     majd minden változóhoz hozzárendeli a pontos `DBF oszlop` betűjelet (`A`, `B`, ..., `DX`/`BV`/`DP`/`CZ`).
  3. Javítja a leírásokban szereplő `=CONCATENATE(...)` képleteket, elírásokat
     (`listása`, `Ellenzés`, `Jobbis` / MKKP), mértékegységeket és a `Korábbi DBF név` / `Másik évi pár (DBF)`
     oszlopokat, miközben megőrzi az `Eredeti sorrend` értékeket.
  4. Egységes, tiszta Excel-formázással és atomikus cserével menti a `Változó_leírás.xlsx` fájlt.
"""

from __future__ import annotations

import os
import struct
from pathlib import Path
from typing import Any

import openpyxl
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter


PROJECT_ROOT = Path(__file__).resolve().parents[2]
TARGET_XLSX = PROJECT_ROOT / "Változó_leírás.xlsx"


def read_dbf_schema_and_first_row(
    dbf_path: Path, encoding: str = "cp1250"
) -> list[dict[str, Any]]:
    """Kiolvassa egy .dbf fájl mezősémáját (sorrend, betűjel, név, típus) és 1. sorát."""
    with open(dbf_path, "rb") as f:
        header = f.read(32)
        num_rec = struct.unpack("<I", header[4:8])[0]
        hdr_len = struct.unpack("<H", header[8:10])[0]
        rec_len = struct.unpack("<H", header[10:12])[0]

        fields: list[tuple[str, str, int, int]] = []
        while f.tell() < hdr_len - 1:
            desc = f.read(32)
            if not desc or desc[0] == 0x0D:
                break
            name = desc[:11].split(b"\x00")[0].decode("latin1").strip()
            ftype = chr(desc[11])
            flen = desc[16]
            fdec = desc[17]
            fields.append((name, ftype, flen, fdec))

        first_vals: list[Any] = [""] * len(fields)
        if num_rec > 0:
            f.seek(hdr_len)
            rec = f.read(rec_len)
            pos = 1
            for idx, (nm, ft, fl, fd) in enumerate(fields):
                raw = (
                    rec[pos : pos + fl]
                    .replace(b"\x00", b"")
                    .decode(encoding, errors="replace")
                    .strip()
                )
                pos += fl
                if raw == "":
                    first_vals[idx] = None
                elif ft in ("N", "F"):
                    try:
                        first_vals[idx] = int(raw) if fd == 0 and "." not in raw else float(raw)
                        if isinstance(first_vals[idx], float) and first_vals[idx].is_integer() and fd == 0:
                            first_vals[idx] = int(first_vals[idx])
                    except ValueError:
                        first_vals[idx] = raw
                else:
                    first_vals[idx] = raw

    out = []
    for i, (nm, ft, fl, fd) in enumerate(fields, start=1):
        out.append(
            {
                "order": i,
                "col_letter": get_column_letter(i),
                "name": nm,
                "ftype": ft,
                "flen": fl,
                "fdec": fd,
                "type_str": f"{ft},{fl},{fd}",
                "sample": first_vals[i - 1],
            }
        )
    return out


def read_jaras_excel_headers(xlsx_path: Path) -> list[str]:
    """Kiolvassa a `jaras_adatok_<év>.xlsx` Adatbázis lapjának 1. sorát."""
    wb = openpyxl.load_workbook(xlsx_path, read_only=True, data_only=True)
    ws = wb["Adatbázis"]
    row1 = next(ws.iter_rows(min_row=1, max_row=1, values_only=True))
    wb.close()
    return ["" if v is None else str(v).strip() for v in row1]


def extract_old_jaras_metadata(ws) -> list[dict[str, Any]]:
    """Kinyeri a meglévő Járás Codebook munkalap sorainak leírását, korábbi DBF nevét és eredeti sorrendjét."""
    rows = []
    for r in range(3, ws.max_row + 1):
        desc = ws.cell(r, 1).value
        b_val = ws.cell(r, 2).value
        c_val = ws.cell(r, 3).value
        note = ws.cell(r, 7).value
        orig_ord = ws.cell(r, 8).value
        if all(v is None for v in (desc, b_val, c_val, ws.cell(r, 4).value)):
            continue
        rows.append(
            {
                "row": r,
                "desc": desc,
                "b": "" if b_val is None else str(b_val).strip(),
                "c": "" if c_val is None else str(c_val).strip(),
                "note": "" if note is None else str(note).strip(),
                "orig_ord": orig_ord,
            }
        )
    return rows


def extract_telepules_relation(ws) -> list[tuple[Any, Any, Any]]:
    """Kinyeri a Település&Járás kapcsolat tiszta A:C oszlopait."""
    rows = []
    for r in range(2, ws.max_row + 1):
        a = ws.cell(r, 1).value
        b = ws.cell(r, 2).value
        c = ws.cell(r, 3).value
        if a is None and b is None and c is None:
            continue
        rows.append((a, b, c))
    return rows


def read_telepules_codebook(xlsx_path: Path) -> dict[str, list[dict[str, Any]]]:
    """Kiolvassa a telepules_codebook_2018_2022.xlsx mindkét munkalapját."""
    wb = openpyxl.load_workbook(xlsx_path, read_only=True, data_only=True)
    result: dict[str, list[dict[str, Any]]] = {}
    for sname in ("Település 2018 Codebook", "Település 2022 Codebook"):
        ws = wb[sname]
        items = []
        for r_idx, row in enumerate(ws.iter_rows(min_row=2, values_only=True), start=1):
            if not row or row[1] is None:
                continue
            items.append(
                {
                    "order": row[0],
                    "name": str(row[1]).strip(),
                    "role": "" if row[2] is None else str(row[2]).strip(),
                    "unit": "" if row[3] is None else str(row[3]).strip(),
                    "source": "" if row[4] is None else str(row[4]).strip(),
                    "pair": "—" if row[5] is None or str(row[5]).strip() == "" else str(row[5]).strip(),
                    "desc": "" if row[6] is None else str(row[6]).strip(),
                }
            )
        result[sname] = items
    wb.close()
    return result


# --- Járási séma-szótárak ---

ID_VARS = {"POLY_ID", "JARASNEV", "JARASKOZPO", "JARASKOD", "MEGYE"}

VOTE_COUNT_VARS = {
    "JOGOSULT18", "OGY18_MEGJ", "ERVENYES18", "ERVENYTELE",
    "FIDESZ18_L", "ELLENZEK18", "JOBBIK18_L",
    "MSZP18_L", "DK18_L", "LMP18_L", "MOMENT18_L", "EGYUTT18_L",
    "JOGOSULT22", "OGY22_MEGJ", "ERVENYES22",
    "FIDESZ22_L", "ELLENZEK22", "MIHZNK22_L",
    "MKKP22_L", "MEMO22_L", "EGYEB22_L",
}

VOTE_SHARE_VARS = {
    "MGJL18_LA", "ERV18_LA", "ERVT18_LA", "FIDESZ18_A", "ELLEN18_LA", "JOBBIK18_A",
    "MSZP18_LA", "DK18_LA", "LMP18_LA", "MOMENT18_A", "EGYUTT18_A",
    "MGJL_LA", "ERV_LA", "ERVTEL_LA", "FIDESZ_LA", "ELLEN_LA", "MIHZNK_LA",
    "MKKP_LA", "MEMO_LA", "EGYEB_LA",
}

LISA_VARS = {
    "MGJL_CL", "FIDESZ_CL", "ELLEN_CL", "JOBBIK_CL", "OSSZJOBBCL",
    "MIHZNK_CL", "LISA_CL",
}

PAIR_18_TO_22 = {
    "JOGOSULT18": "JOGOSULT22",
    "OGY18_MEGJ": "OGY22_MEGJ",
    "ERVENYES18": "ERVENYES22",
    "FIDESZ18_L": "FIDESZ22_L",
    "ELLENZEK18": "ELLENZEK22",
    "JOBBIK18_L": "MIHZNK22_L",
    "MGJL18_LA": "MGJL_LA",
    "ERV18_LA": "ERV_LA",
    "ERVT18_LA": "ERVTEL_LA",
    "FIDESZ18_A": "FIDESZ_LA",
    "ELLEN18_LA": "ELLEN_LA",
    "JOBBIK18_A": "MIHZNK_LA",
    "JOBBIK_CL": "MIHZNK_CL",
    "POP18": "POP21",
    "N0_17AR18": "N0_17AR21",
    "N18_29AR18": "N18_29AR21",
    "N30_39AR18": "N30_39AR21",
    "N40_49AR18": "N40_49AR21",
    "N50_64AR18": "N50_64AR21",
    "N65_XAR18": "N65_XAR21",
    "GZDSZRV18": "GZDSZRV21",
    "MUNKNEL18": "MUNKNEL21",
    "KOZFOG18": "KOZFOG21",
    "SZJA_2018": "SZJA_2020",
}
PAIR_22_TO_18 = {v: k for k, v in PAIR_18_TO_22.items()}

# Korábbi DBF mezőnevek (a 2018/2022-es tisztítás előtti állapot alapján)
FORMER_DBF_2018 = {
    "OGY18_MEGJ": "ogy18_megjelent_l",
    "ERVENYTELE": "ERVENYTELE",
    "ELLENZEK18": "ellenzek18_l",
    "MGJL18_LA": "RESZVETEL_ / OGY18_MEG5",
    "ERV18_LA": "ERVENYES12",
    "ERVT18_LA": "ERVENYTEL2",
    "FIDESZ18_A": "FIDESZ_AR2 / FIDESZ18_2",
    "ELLEN18_LA": "OSSZEFOGA3 / OSSZEFOG2",
    "JOBBIK18_A": "JOBBIK_ARA / JOBBIK18_2",
    "POP18": "POPULATION",
    "N0_17": "K_0_17",
    "N18_29": "K_18_29",
    "N30_39": "K_30_39",
    "N40_49": "K_40_49",
    "N65_X": "K_65_X",
    "N0_17AR18": "K_0_17_ARA",
    "N18_29AR18": "K_18_29_AR",
    "N30_39AR18": "K_30_39_AR",
    "N40_49AR18": "K_40_49_AR",
    "N50_64AR18": "K_50_64_AR",
    "N65_XAR18": "K65XARA",
    "GZDSZRV18": "GAZD_SZER2",
    "KORMABYN": "KORMAB_IN",
    "STADIONYN": "SPORTCSARN",
    "MUNKNEL18": "ALLASKER_A",
    "KOZFOG18": "KOZFOGARA",
    "DOCTOR1000": "ORV_1000",
    "SZJA_2018": "SZJAMUNK2",
    "MGJL_CL": "RESZVET_CL",
    "UNI": "I_UNI",
    "ALT8_AR": "ALT84",
    "KOZEP_AR": "KOZEP4",
    "UNI_AR": "UNI4",
    "MOMENT18_L": "MOMENTUM18",
    "EGYUTT18_L": "EGYUTT",
    "MSZP18_LA": "MSZP18_L2",
    "DK18_LA": "DK18_L2",
    "LMP18_LA": "LMP18_L2",
    "MOMENT18_A": "MOMENTUM12",
    "EGYUTT18_A": "EGYUTT2",
}

FORMER_DBF_2022 = {
    "UNI": "I_UNI",
    "ALT8_AR": "ALT84",
    "KOZEP_AR": "KOZEP4",
    "UNI_AR": "UNI4",
}

DESC_OVERRIDES_COMMON = {
    "POLY_ID": "Poligon és járás egyedi sorszáma (1–197; térképi összekapcsoló kulcs)",
    "JARASNEV": "Járás (vagy budapesti kerület) hivatalos neve",
    "JARASKOZPO": "Járás székhelye",
    "JARASKOD": "Járás háromjegyű KSH-kódja",
    "MEGYE": "Megye (vagy Budapest)",
    "ERVENYTELE": "Érvénytelen listás szavazólapok száma (db)",
    "ALT8_AR": "Legalább 8 általános iskolát végzettek aránya a 15 éves és idősebb népességben (0–1 arány)",
    "KOZEP_AR": "Középfokú végzettségűek (érettségi/szakma) aránya a 19 éves és idősebb népességben (0–1 arány)",
    "UNI_AR": "Felsőfokú (egyetemi/főiskolai) végzettségűek aránya a 30 éves és idősebb népességben (0–1 arány)",
    "UNI": "Felsőfokú végzettségűek száma a 30 éves és idősebb népességben (fő)",
    "ALT8": "Legalább 8 általános iskolát végzettek száma a 15 éves és idősebb népességben (fő)",
    "KOZEP": "Középfokú végzettségűek száma a 19 éves és idősebb népességben (fő)",
    "MUNKA180": "180 napon túli nyilvántartott álláskeresők száma 1000 lakosra (fő/1000 fő)",
}

DESC_OVERRIDES_2018 = {
    "NEPESSEG20": "Állandó népesség (2016. jan. 1., fő)",
    "NO20160101": "Női népesség (2016. jan. 1., fő)",
    "FERFI20160": "Férfi népesség (2016. jan. 1., fő)",
    "JOGOSULT18": "Választásra jogosultak száma a 2018-as listás választáson (fő)",
    "OGY18_MEGJ": "Megjelent választók száma a 2018-as listás választáson (fő)",
    "ERVENYES18": "Érvényes listás szavazatok száma (2018, db)",
    "FIDESZ18_L": "Fidesz–KDNP listás szavazatok száma (2018, db)",
    "ELLENZEK18": "Ellenzéki összefogás (Jobbik + baloldali/liberális pártok összevont) listás szavazatok száma (2018, db)",
    "JOBBIK18_L": "Jobbik listás szavazatok száma (2018, db)",
    "MGJL18_LA": "Választási részvétel – megjelent választók aránya a választásra jogosultakból (2018, %)",
    "ERV18_LA": "Érvényes szavazatok aránya a megjelentekből (2018, %)",
    "ERVT18_LA": "Érvénytelen szavazatok aránya a megjelentekből (2018, %)",
    "FIDESZ18_A": "Fidesz–KDNP listás szavazati arány az érvényes listás szavazatokból (2018, %)",
    "ELLEN18_LA": "Ellenzéki összefogás (Jobbikkal együtt) listás szavazati arány (2018, %)",
    "JOBBIK18_A": "Jobbik listás szavazati arány az érvényes listás szavazatokból (2018, %)",
    "POP18": "Állandó népesség száma (2017/2018, fő)",
    "N0_17": "0–17 évesek száma (2017, fő)",
    "N18_29": "18–29 évesek száma (2017, fő)",
    "N30_39": "30–39 évesek száma (2017, fő)",
    "N40_49": "40–49 évesek száma (2017, fő)",
    "N50_64": "50–64 évesek száma (2017, fő)",
    "N65_X": "65 éves és idősebbek száma (2017, fő)",
    "N0_17AR18": "0–17 évesek aránya az állandó népességen belül (2017, %)",
    "N18_29AR18": "18–29 évesek aránya az állandó népességen belül (2017, %)",
    "N30_39AR18": "30–39 évesek aránya az állandó népességen belül (2017, %)",
    "N40_49AR18": "40–49 évesek aránya az állandó népességen belül (2017, %)",
    "N50_64AR18": "50–64 évesek aránya az állandó népességen belül (2017, %)",
    "N65_XAR18": "65 éves és idősebbek aránya az állandó népességen belül (2017, %)",
    "GZDSZRV18": "Regisztrált gazdasági szervezetek száma 1000 lakosra (db/1000 fő) [GAZD_SZERV / POP18 * 1000]",
    "DOCTOR": "Háziorvosok száma (fő)",
    "KORMABYN": "Kormányablakok száma a járásban (db; értékek: 0–3)",
    "STADIONYN": "Sportcsarnokok / sportlétesítmények száma a járásban (db; értékek: 0–28)",
    "MUNKNEL18": "Nyilvántartott álláskeresők száma 1000 főre (fő/1000 lakos) [ALLASKER / POP18 * 1000]",
    "KOZFOG18": "Közfoglalkoztatottak száma 1000 főre (fő/1000 lakos) [KOZFOG / POP18 * 1000]",
    "DOCTOR1000": "Háziorvosok száma 1000 főre vetítve (fő/1000 lakos) [DOCTOR / POP18 * 1000]",
    "SZJA_2018": "1 főre jutó SZJA-adóalap munkaviszonyból (ezer Ft/fő) [SZJAMUNK / 1000]",
    "TERULET_KM": "Járás területe (km²)",
    "OSSZ_ADO": "Összes önkormányzati adóbevétel (ezer Ft)",
    "IPAR_ADO": "Helyi iparűzési adóbevétel (ezer Ft)",
    "IDEGFOR_AD": "Idegenforgalmi adóbevétel (ezer Ft)",
    "JOV_ADO": "Jövedelemadó-bevétel (ezer Ft)",
    "KIADAS": "Önkormányzati összes kiadás (ezer Ft)",
    "SZOC_ADO": "Szociális célú adó / szociális tétel (ezer Ft)",
    "KOLCSONTOR": "Önkormányzati kölcsöntörlesztés (ezer Ft)",
    "ONK_FIZETE": "Önkormányzati kifizetések / személyi kiadások (ezer Ft)",
    "GAZD_SZERV": "Regisztrált gazdasági szervezetek száma (db)",
    "RESZVETELS": "Választási részvételi arány 0–1 skálán (2 tizedesjegyre kerekítve/csonkítva) [MGJL18_LA / 100]",
    "MSZP18_L": "MSZP–Párbeszéd listás szavazatok száma (2018, db)",
    "DK18_L": "DK listás szavazatok száma (2018, db)",
    "LMP18_L": "LMP listás szavazatok száma (2018, db)",
    "MOMENT18_L": "Momentum listás szavazatok száma (2018, db)",
    "EGYUTT18_L": "Együtt listás szavazatok száma (2018, db)",
    "MSZP18_LA": "MSZP–Párbeszéd listás szavazati arány (2018, %)",
    "DK18_LA": "DK listás szavazati arány (2018, %)",
    "LMP18_LA": "LMP listás szavazati arány (2018, %)",
    "MOMENT18_A": "Momentum listás szavazati arány (2018, %)",
    "EGYUTT18_A": "Együtt listás szavazati arány (2018, %)",
    "K_30_49_AR": "30–49 évesek összevont aránya a népességen belül (%) [N30_39AR18 + N40_49AR18]",
}

DESC_OVERRIDES_2022 = {
    "NEPESSEG20": "Népesség (2016) – a 2022-es DBF-ben csupa 0 (2018-as séma-kompatibilitás miatt megtartva)",
    "NO20160101": "Női népesség (2016) – a 2022-es DBF-ben csupa 0 (2018-as séma-kompatibilitás miatt megtartva)",
    "FERFI20160": "Férfi népesség (2016) – a 2022-es DBF-ben csupa 0 (2018-as séma-kompatibilitás miatt megtartva)",
    "JOGOSULT22": "Választásra jogosultak száma a 2022-es listás választáson (fő)",
    "OGY22_MEGJ": "Megjelent választók száma a 2022-es listás választáson (fő)",
    "ERVENYES22": "Érvényes listás szavazatok száma (2022, db)",
    "FIDESZ22_L": "Fidesz–KDNP listás szavazatok száma (2022, db)",
    "ELLENZEK22": "Egységben Magyarországért (ellenzéki összefogás) listás szavazatok száma (2022, db)",
    "MIHZNK22_L": "Mi Hazánk Mozgalom listás szavazatok száma (2022, db)",
    "MGJL_LA": "Választási részvétel – megjelent választók aránya a választásra jogosultakból (2022, %)",
    "ERV_LA": "Érvényes szavazatok aránya a megjelentekből (2022, %)",
    "ERVTEL_LA": "Érvénytelen szavazatok aránya a megjelentekből (2022, %)",
    "FIDESZ_LA": "Fidesz–KDNP listás szavazati arány az érvényes pártlistás szavazatokból (2022, %)",
    "ELLEN_LA": "Egységben Magyarországért (ellenzéki összefogás) listás szavazati arány (2022, %)",
    "MIHZNK_LA": "Mi Hazánk Mozgalom listás szavazati arány (2022, %)",
    "POP21": "Állandó népesség száma (2021. jan. 1., fő)",
    "N0_17": "0–17 évesek száma (2021, fő)",
    "N18_29": "18–29 évesek száma (2021, fő)",
    "N30_39": "30–39 évesek száma (2021, fő)",
    "N40_49": "40–49 évesek száma (2021, fő)",
    "N50_64": "50–64 évesek száma (2021, fő)",
    "N65_X": "65 éves és idősebbek száma (2021, fő)",
    "N0_17AR21": "0–17 évesek aránya az állandó népességen belül (2021, %)",
    "N18_29AR21": "18–29 évesek aránya az állandó népességen belül (2021, %)",
    "N30_39AR21": "30–39 évesek aránya az állandó népességen belül (2021, %)",
    "N40_49AR21": "40–49 évesek aránya az állandó népességen belül (2021, %)",
    "N50_64AR21": "50–64 évesek aránya az állandó népességen belül (2021, %)",
    "N65_XAR21": "65 éves és idősebbek aránya az állandó népességen belül (2021, %)",
    "KORMABYN": "Kormányablakok száma a járásban (db; értékek: 0–4)",
    "STADIONYN": "Sportcsarnokkal / sportpályával rendelkező települések száma a járásban (db; értékek: 0–33)",
    "DOCTOR": "Háziorvosok száma a járásban (fő)",
    "DOCTOR1000": "Háziorvosok száma 1000 főre vetítve (fő/1000 lakos)",
    "GZDSZRV21": "Regisztrált gazdasági szervezetek száma 1000 főre (db/1000 fő, 2021)",
    "SZJA_2020": "1 főre jutó SZJA-adóalap munkaviszonyból (ezer Ft/fő, 2020)",
    "KOZFOG21": "Közfoglalkoztatottak száma 1000 főre (fő/1000 lakos, 2021)",
    "MUNKNEL21": "Nyilvántartott álláskeresők száma 1000 főre (fő/1000 lakos, 2021)",
    "MKKP22_L": "Magyar Kétfarkú Kutya Párt (MKKP) listás szavazatok száma (2022, db)",
    "MEMO22_L": "Megoldás Mozgalom (MEMO) listás szavazatok száma (2022, db)",
    "EGYEB22_L": "Egyéb pártok (Normális Élet Pártja stb.) összevont listás szavazatok száma (2022, db)",
    "MKKP_LA": "Magyar Kétfarkú Kutya Párt (MKKP) listás szavazati arány (2022, %)",
    "MEMO_LA": "Megoldás Mozgalom (MEMO) listás szavazati arány (2022, %)",
    "EGYEB_LA": "Egyéb pártok összevont listás szavazati arány (2022, %)",
    "KOZMUNKA": "Közfoglalkoztatottak száma 1000 főre (fő/1000 fő, korábbi/2019-es verzió)",
    "MUNKA365": "Egy éven túl nyilvántartott álláskeresők száma 1000 főre (fő/1000 lakos)",
    "GAZFUTES": "Háztartási fűtési gázfogyasztók száma (db)",
    "GAZFOGY": "Háztartási gázfogyasztók száma összesen (db)",
    "USZODAYN": "Uszodával / fürdővel rendelkező települések száma a járásban (db; értékek: 0–2)",
    "ALLNEP19": "Állandó népesség (2019. jan. 1., fő)",
    "SZJA": "SZJA adóalapot képező jövedelem munkaviszonyból (2019, Ft)",
    "SZJA1000": "1 főre jutó SZJA-adóalap munkaviszonyból (ezer Ft/fő, 2019; korábbi verzió)",
    "KULTREND10": "Kulturális rendezvényeken részt vevők száma 1000 lakosra (fő/1000 fő)",
    "ISMRESZ100": "Ismeretterjesztő rendezvényeken részt vevők száma 1000 lakosra (fő/1000 fő)",
    "CIVIL": "Civil szervezetek száma 1000 főre vetítve (db/1000 fő)",
    "NONPROFIT": "Nonprofit szervezetek száma 1000 főre vetítve (db/1000 fő)",
    "GZDSZRV100": "Regisztrált gazdasági szervezetek száma 1000 főre (db/1000 fő, GFO'14, 2019; korábbi verzió)",
    "POPULATION": "Állandó népesség száma (2020, fő; korábbi verzió)",
    "LISA_CL": "2022-es választási részvétel (MGJL_LA) korai GeoDa Local Moran's I (LISA) klaszterkód (0=Nem szign., 1=HH, 2=LL, 3=LH, 4=HL; 195/197 járásban azonos a MGJL_CL-lel)",
}

NOTES_COMMON = {
    "ALT8_AR": "ALT8_AR = KOZEP_AR + UNI_AR; az R regressziós modellekben [0, 100] százalékpontra átszámítva (UNI_AR * 100).",
    "KOZEP_AR": "ALT8_AR = KOZEP_AR + UNI_AR (egymásba ágyazott kumulatív végzettségi arányok).",
    "UNI_AR": "Az R modellek az [0, 1] skálát [0, 100] százalékpontra szorozzák (load_jaras_data).",
}


def classify_jaras_role(name: str, year: str) -> str:
    if name in ID_VARS:
        return "Azonosító"
    if (year == "2022" and name in {"NEPESSEG20", "NO20160101", "FERFI20160"}) or (
        year == "2018" and name == "THEATER"
    ):
        return "Örökölt / inaktív"
    if name in VOTE_COUNT_VARS:
        return "Endogén (szavazatszám)"
    if name in VOTE_SHARE_VARS:
        return "Endogén (arány, %)"
    if name == "RESZVETELS":
        return "Endogén (arány, 0–1)"
    if name in LISA_VARS:
        return "LISA klaszter (GeoDa)"
    return "Exogén"


def build_jaras_rows(
    year: str,
    dbf_fields: list[dict[str, Any]],
    excel_headers: list[str],
    old_rows: list[dict[str, Any]],
    other_year_names: set[str],
) -> list[list[Any]]:
    pair_map = PAIR_18_TO_22 if year == "2018" else PAIR_22_TO_18
    former_map = FORMER_DBF_2018 if year == "2018" else FORMER_DBF_2022
    year_overrides = DESC_OVERRIDES_2018 if year == "2018" else DESC_OVERRIDES_2022

    rows_out: list[list[Any]] = []
    for idx, f in enumerate(dbf_fields):
        nm = f["name"]
        old = old_rows[idx] if idx < len(old_rows) else {"desc": "", "c": "", "orig_ord": None}
        xl_h = excel_headers[idx] if idx < len(excel_headers) else ""
        role = classify_jaras_role(nm, year)

        # Leírás meghatározása
        if nm in year_overrides:
            desc = year_overrides[nm]
        elif nm in DESC_OVERRIDES_COMMON:
            desc = DESC_OVERRIDES_COMMON[nm]
        else:
            desc = str(old["desc"]).strip() if old["desc"] is not None else ""
            # Biztonsági tisztítás az elírások ellen
            desc = desc.replace("listása", "listás").replace("Ellenzés", "Ellenzéki").replace("Jobbis", "Jobbik")

        # Évközi egyezés és pár
        if nm in other_year_names:
            in_both = "Igen"
            other_pair = nm
        elif nm in pair_map and pair_map[nm] in other_year_names:
            in_both = "Párral rendelkezik"
            other_pair = pair_map[nm]
        else:
            in_both = "Nem"
            other_pair = "—"

        # Korábbi DBF név
        if nm in former_map:
            former = former_map[nm]
        else:
            old_c_base = old["c"].split(",")[0].strip() if old["c"] else ""
            if old_c_base and old_c_base.upper() != nm.upper():
                former = old_c_base
            else:
                former = "—"

        # Megjegyzés
        notes = []
        if nm in NOTES_COMMON:
            notes.append(NOTES_COMMON[nm])
        if nm in {"JOBBIK18_L", "JOBBIK18_A", "JOBBIK_CL", "MIHZNK22_L", "MIHZNK_LA", "MIHZNK_CL"}:
            notes.append("Jobbik (2018) ↔ Mi Hazánk (2022) tartalmi összehasonlító pár.")
        if year == "2022" and nm in {"NEPESSEG20", "NO20160101", "FERFI20160"}:
            notes.append("2022-ben csupa 0 (séma-kompatibilitás miatt megtartva).")
        if year == "2018" and nm == "THEATER":
            notes.append("Mind a 197 járásban hiányzó/üres (regreszióból kizárva).")
        if year == "2018" and nm in {"PSZICH_HOM", "ADDICT_HOM", "OKMANY_IR_"}:
            notes.append("Karakterként tárolt részleges intézményi oszlop (üres = nincs/NA).")
        if year == "2022" and nm in {"POPULATION", "KOZMUNKA", "SZJA1000", "GZDSZRV100"}:
            notes.append("Korábbi adatváltozat; a fő 2022-es modellekben a 2020/2021-es frissített oszlopok szerepelnek.")
        if nm == "DOCTOR1000":
            notes.append("1000 főre számolva [DOCTOR / POP * 1000].")

        note_str = " ".join(notes) if notes else "—"

        rows_out.append(
            [
                f["order"],
                f["col_letter"],
                nm,
                f["type_str"],
                xl_h,
                role,
                desc,
                f["sample"],
                in_both,
                other_pair,
                former,
                note_str,
                old["orig_ord"],
            ]
        )
    return rows_out


def build_telepules_rows(
    dbf_fields: list[dict[str, Any]], cb_items: list[dict[str, Any]]
) -> list[list[Any]]:
    assert len(dbf_fields) == len(cb_items), (
        f"Település DBF ({len(dbf_fields)}) és codebook ({len(cb_items)}) hossza eltér!"
    )
    rows_out = []
    for f, item in zip(dbf_fields, cb_items):
        assert f["name"] == item["name"], f"Eltérés: {f['name']} != {item['name']}"
        rows_out.append(
            [
                f["order"],
                f["col_letter"],
                f["name"],
                f["type_str"],
                item["role"],
                item["unit"],
                item["desc"],
                f["sample"],
                item["pair"],
                item["source"],
            ]
        )
    return rows_out


# --- Excel-formázás ---

FONT_HDR = Font(name="Calibri", size=10, bold=True, color="FFFFFF")
FONT_STD = Font(name="Calibri", size=10, color="111111")
FONT_BOLD = Font(name="Calibri", size=10, bold=True, color="1F4E78")
FONT_MONO_LIKE = Font(name="Calibri", size=10, bold=True, color="111111")

FILL_HDR = PatternFill("solid", fgColor="1F4E78")
FILL_COL_LETTER = PatternFill("solid", fgColor="EEF3F8")
FILL_YES = PatternFill("solid", fgColor="D9E1F2")
FILL_PAIR = PatternFill("solid", fgColor="E2EFDA")
FILL_INACTIVE = PatternFill("solid", fgColor="F2F2F2")
FILL_ENDOGEN = PatternFill("solid", fgColor="FFF2CC")
FILL_LISA = PatternFill("solid", fgColor="FCE4D6")
FILL_ALT_ROW = PatternFill("solid", fgColor="FAFAFA")

THIN_SIDE = Side(style="thin", color="D9D9D9")
BORDER_CELL = Border(left=THIN_SIDE, right=THIN_SIDE, top=THIN_SIDE, bottom=THIN_SIDE)

ALIGN_LEFT = Alignment(horizontal="left", vertical="center", wrap_text=True)
ALIGN_CENTER = Alignment(horizontal="center", vertical="center", wrap_text=True)
ALIGN_RIGHT = Alignment(horizontal="right", vertical="center")
ALIGN_HDR = Alignment(horizontal="center", vertical="center", wrap_text=True)


def write_formatted_sheet(
    ws,
    headers: list[str],
    rows: list[list[Any]],
    col_widths: list[int],
    center_cols: set[int],
    right_cols: set[int],
    wrap_cols: set[int],
    freeze_cell: str,
    dbf_col_idx: int | None = None,
    name_col_idx: int | None = None,
    role_col_idx: int | None = None,
    both_col_idx: int | None = None,
) -> None:
    ws.views.sheetView[0].showGridLines = True
    ws.append(headers)
    ws.row_dimensions[1].height = 28

    for c_idx in range(1, len(headers) + 1):
        cell = ws.cell(1, c_idx)
        cell.font = FONT_HDR
        cell.fill = FILL_HDR
        cell.alignment = ALIGN_HDR
        cell.border = BORDER_CELL

    for r_offset, row_vals in enumerate(rows, start=2):
        ws.append(row_vals)
        role_val = str(row_vals[role_col_idx - 1]) if role_col_idx else ""
        both_val = str(row_vals[both_col_idx - 1]) if both_col_idx else ""
        is_inactive = "inaktív" in role_val.lower()

        for c_idx in range(1, len(headers) + 1):
            cell = ws.cell(r_offset, c_idx)
            cell.border = BORDER_CELL
            cell.font = FONT_STD

            if c_idx in center_cols:
                cell.alignment = ALIGN_CENTER
            elif c_idx in right_cols:
                cell.alignment = ALIGN_RIGHT
            else:
                cell.alignment = ALIGN_LEFT if c_idx in wrap_cols else Alignment(horizontal="left", vertical="center")

            if dbf_col_idx and c_idx == dbf_col_idx:
                cell.font = FONT_BOLD
                cell.fill = FILL_COL_LETTER
            elif name_col_idx and c_idx == name_col_idx:
                cell.font = FONT_MONO_LIKE
                if is_inactive:
                    cell.fill = FILL_INACTIVE
            elif role_col_idx and c_idx == role_col_idx:
                if "Endogén" in role_val:
                    cell.fill = FILL_ENDOGEN
                elif "LISA" in role_val:
                    cell.fill = FILL_LISA
                elif is_inactive:
                    cell.fill = FILL_INACTIVE
            elif both_col_idx and c_idx == both_col_idx:
                if both_val == "Igen":
                    cell.fill = FILL_YES
                elif both_val == "Párral rendelkezik":
                    cell.fill = FILL_PAIR
            elif is_inactive:
                cell.fill = FILL_INACTIVE
            elif r_offset % 2 == 1:
                cell.fill = FILL_ALT_ROW

    for c_idx, width in enumerate(col_widths, start=1):
        ws.column_dimensions[get_column_letter(c_idx)].width = width

    ws.freeze_panes = freeze_cell
    last_col_let = get_column_letter(len(headers))
    ws.auto_filter.ref = f"A1:{last_col_let}{len(rows) + 1}"


def main() -> None:
    # 1. Meglévő fájl beolvasása memóriába
    old_wb = openpyxl.load_workbook(TARGET_XLSX, data_only=False)
    old_18 = extract_old_jaras_metadata(old_wb["Járás 2018 Codebook"])
    old_22 = extract_old_jaras_metadata(old_wb["Járás 2022 Codebook"])
    tj_rows = extract_telepules_relation(old_wb["Település&Járás kapcsolat"])
    old_wb.close()

    # 2. DBF és adatfájlok beolvasása
    jaras18_dbf = read_dbf_schema_and_first_row(PROJECT_ROOT / "shape_file_jaras/2018/jaras.dbf", "cp1250")
    jaras22_dbf = read_dbf_schema_and_first_row(PROJECT_ROOT / "shape_file_jaras/2022/jaras.dbf", "cp1250")
    jaras18_xl = read_jaras_excel_headers(PROJECT_ROOT / "shape_file_jaras/2018/jaras_adatok_2018.xlsx")
    jaras22_xl = read_jaras_excel_headers(PROJECT_ROOT / "shape_file_jaras/2022/jaras_adatok_2022.xlsx")

    tel18_dbf = read_dbf_schema_and_first_row(PROJECT_ROOT / "shape_file_telepules/2018/telepules.dbf", "utf-8")
    tel22_dbf = read_dbf_schema_and_first_row(PROJECT_ROOT / "shape_file_telepules/2022/telepules.dbf", "utf-8")
    tel_cb = read_telepules_codebook(PROJECT_ROOT / "shape_file_telepules/telepules_codebook_2018_2022.xlsx")

    names18 = {f["name"] for f in jaras18_dbf}
    names22 = {f["name"] for f in jaras22_dbf}

    rows_j18 = build_jaras_rows("2018", jaras18_dbf, jaras18_xl, old_18, names22)
    rows_j22 = build_jaras_rows("2022", jaras22_dbf, jaras22_xl, old_22, names18)
    rows_t18 = build_telepules_rows(tel18_dbf, tel_cb["Település 2018 Codebook"])
    rows_t22 = build_telepules_rows(tel22_dbf, tel_cb["Település 2022 Codebook"])

    # 3. Új letisztázott munkafüzet összeállítása
    wb = openpyxl.Workbook()
    ws_j18 = wb.active
    ws_j18.title = "Járás 2018 Codebook"
    ws_j22 = wb.create_sheet("Járás 2022 Codebook")
    ws_t18 = wb.create_sheet("Település 2018 Codebook")
    ws_t22 = wb.create_sheet("Település 2022 Codebook")
    ws_tj = wb.create_sheet("Település&Járás kapcsolat")

    jaras_headers = [
        "Sorrend",
        "DBF oszlop",
        "Változó neve (DBF)",
        "DBF típus",
        "Excel fejléc (jaras_adatok)",
        "Szerep",
        "Leírás",
        "Példa (Ajkai járás)",
        "Mindkét évben (2018 & 2022)",
        "Másik évi pár (DBF)",
        "Korábbi DBF név",
        "Megjegyzés",
        "Eredeti sorrend",
    ]
    jaras_widths = [9, 11, 20, 11, 22, 21, 58, 18, 22, 18, 24, 46, 14]

    for ws_j, rows_j in ((ws_j18, rows_j18), (ws_j22, rows_j22)):
        write_formatted_sheet(
            ws=ws_j,
            headers=jaras_headers,
            rows=rows_j,
            col_widths=jaras_widths,
            center_cols={1, 2, 4, 9, 13},
            right_cols={8},
            wrap_cols={6, 7, 11, 12},
            freeze_cell="D2",
            dbf_col_idx=2,
            name_col_idx=3,
            role_col_idx=6,
            both_col_idx=9,
        )

    tel_headers = [
        "Sorrend",
        "DBF oszlop",
        "Változó neve (DBF)",
        "DBF típus",
        "Szerep",
        "Mértékegység",
        "Leírás",
        "Példa (1. sor)",
        "Másik évi pár (DBF)",
        "Forrás",
    ]
    tel_widths = [9, 11, 20, 11, 21, 15, 56, 18, 18, 28]

    for ws_t, rows_t in ((ws_t18, rows_t18), (ws_t22, rows_t22)):
        write_formatted_sheet(
            ws=ws_t,
            headers=tel_headers,
            rows=rows_t,
            col_widths=tel_widths,
            center_cols={1, 2, 4, 6},
            right_cols={8},
            wrap_cols={5, 7, 10},
            freeze_cell="D2",
            dbf_col_idx=2,
            name_col_idx=3,
            role_col_idx=5,
        )

    write_formatted_sheet(
        ws=ws_tj,
        headers=["POLY_ID", "Település", "Járás"],
        rows=[list(r) for r in tj_rows],
        col_widths=[11, 28, 30],
        center_cols={1},
        right_cols=set(),
        wrap_cols=set(),
        freeze_cell="A2",
    )

    tmp_path = PROJECT_ROOT / "Változó_leírás_tmp.xlsx"
    wb.save(tmp_path)
    os.replace(tmp_path, TARGET_XLSX)

    print(
        f"Sikeresen frissítve: {TARGET_XLSX}\n"
        f"  - Járás 2018 Codebook: {len(rows_j18)} sor (A..{jaras18_dbf[-1]['col_letter']})\n"
        f"  - Járás 2022 Codebook: {len(rows_j22)} sor (A..{jaras22_dbf[-1]['col_letter']})\n"
        f"  - Település 2018 Codebook: {len(rows_t18)} sor (A..{tel18_dbf[-1]['col_letter']})\n"
        f"  - Település 2022 Codebook: {len(rows_t22)} sor (A..{tel22_dbf[-1]['col_letter']})\n"
        f"  - Település&Járás kapcsolat: {len(tj_rows)} sor (A:C)"
    )


if __name__ == "__main__":
    main()
