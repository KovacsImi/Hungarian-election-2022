# -*- coding: utf-8 -*-
"""
build_jaras_html_report.py

Önálló (single-file), publikációs és portfólió-minőségű, magyar nyelvű interaktív
HTML report generálása a 2018-as és 2022-es magyar országgyűlési választások
eredeti (nem backward elimination alapú, fix 5 exogén változós), járási szintű
(N = 197) térbeli ökonometriai elemzéséből.

Minden statisztikai adatot közvetlenül a `outputs/{Részvétel,Fidesz,Ellenzek,MiHazank-Jobbik}/Jaras/`
és `shape_file_jaras/{2018,2022}/jaras.dbf` fájlokból olvas be.
Az elkészült fájlt bájtszinten azonosan menti ide:
  1. outputs/reports/election_spatial_report.html
  2. C:/Users/hp/Antigravity/Github Pages/KovacsImi.github.io/projects/election_spatial_report.html
(A portfólió index.html fájlját NEM módosítja.)
"""

from __future__ import annotations

import base64
import csv
import html
import io
import json
import math
import os
import re
import shutil
import statistics
import struct
from pathlib import Path
from typing import Any

from PIL import Image


PROJECT_ROOT = Path(__file__).resolve().parents[2]
OUT_REPORT_LOCAL = PROJECT_ROOT / "outputs" / "reports" / "election_spatial_report.html"
OUT_REPORT_GHPAGES = Path(
    r"C:\Users\hp\Antigravity\Github Pages\KovacsImi.github.io\projects\election_spatial_report.html"
)


# ------------------------------------------------------------------------------
# 1. Adatbeolvasó függvények (DBF, CSV, TXT, R-kód)
# ------------------------------------------------------------------------------

def read_dbf_records(dbf_path: Path, encoding: str = "cp1250") -> list[dict[str, Any]]:
    """Beolvassa egy .dbf fájl összes rekordját pontos típuskonverzióval."""
    with open(dbf_path, "rb") as f:
        hdr = f.read(32)
        nrec = struct.unpack("<I", hdr[4:8])[0]
        hdr_len = struct.unpack("<H", hdr[8:10])[0]
        rec_len = struct.unpack("<H", hdr[10:12])[0]
        fields: list[tuple[str, str, int, int]] = []
        while f.tell() < hdr_len - 1:
            desc = f.read(32)
            if not desc or desc[0] == 0x0D:
                break
            nm = desc[:11].split(b"\x00")[0].decode("latin1").strip()
            fields.append((nm, chr(desc[11]), desc[16], desc[17]))

        f.seek(hdr_len)
        rows: list[dict[str, Any]] = []
        for _ in range(nrec):
            rec = f.read(rec_len)
            pos = 1
            row: dict[str, Any] = {}
            for nm, ft, fl, fd in fields:
                raw = (
                    rec[pos : pos + fl]
                    .replace(b"\x00", b"")
                    .decode(encoding, errors="replace")
                    .strip()
                )
                pos += fl
                if raw == "":
                    row[nm] = None
                elif ft in ("N", "F"):
                    try:
                        val = int(raw) if fd == 0 and "." not in raw else float(raw)
                        row[nm] = val
                    except ValueError:
                        row[nm] = raw
                else:
                    row[nm] = raw
            rows.append(row)
    return rows


def read_csv_dicts(path: Path) -> list[dict[str, str]]:
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def read_gal_adjacency(gal_path: Path) -> dict[int, list[int]]:
    """Beolvassa a GeoDa .gal Queen szomszédsági fájlt (POLY_ID -> szomszédok)."""
    adj: dict[int, list[int]] = {}
    with open(gal_path, "r", encoding="utf-8") as f:
        header = f.readline().split()
        n = int(header[1])
        for _ in range(n):
            pid, deg = map(int, f.readline().split())
            nbrs = list(map(int, f.readline().split())) if deg > 0 else []
            adj[pid] = nbrs
    return adj


def douglas_peucker(pts: list[tuple[float, float]], eps: float) -> list[tuple[float, float]]:
    """Egyszerűsíti a vetített poligon-gyűrűt Douglas–Peucker algoritmussal."""
    if len(pts) <= 2:
        return pts
    x1, y1 = pts[0]
    x2, y2 = pts[-1]
    dx, dy = x2 - x1, y2 - y1
    d2 = dx * dx + dy * dy
    max_d = -1.0
    idx = 0
    for i in range(1, len(pts) - 1):
        px, py = pts[i]
        if d2 == 0.0:
            dist = math.hypot(px - x1, py - y1)
        else:
            t = max(0.0, min(1.0, ((px - x1) * dx + (py - y1) * dy) / d2))
            dist = math.hypot(px - (x1 + t * dx), py - (y1 + t * dy))
        if dist > max_d:
            max_d = dist
            idx = i
    if max_d > eps:
        left = douglas_peucker(pts[: idx + 1], eps)
        right = douglas_peucker(pts[idx:], eps)
        return left[:-1] + right
    return [pts[0], pts[-1]]


def load_jaras_svg_geometry(
    shp_path: Path,
    dbf_rows: list[dict[str, Any]],
    width: float = 800.0,
    pad: float = 12.0,
    eps: float = 0.8,
) -> dict[str, Any]:
    """Kinyeri és leegyszerűsíti a 197 járási poligont SVG path-okká a .shp fájlból."""
    paths: dict[str, str] = {}
    with open(shp_path, "rb") as f:
        hdr = f.read(100)
        minx, miny, maxx, maxy = struct.unpack("<4d", hdr[36:68])
        cos_lat = math.cos(math.radians((miny + maxy) / 2.0))
        scale = (width - 2.0 * pad) / ((maxx - minx) * cos_lat)
        height = (maxy - miny) * scale + 2.0 * pad

        def proj(lon: float, lat: float) -> tuple[float, float]:
            return (pad + (lon - minx) * cos_lat * scale, pad + (maxy - lat) * scale)

        bx0, by0, bx1, by1 = 1e9, 1e9, -1e9, -1e9
        rec_idx = 0
        while True:
            rh = f.read(8)
            if len(rh) < 8:
                break
            _, rlen = struct.unpack(">II", rh)
            body = f.read(rlen * 2)
            stype = struct.unpack("<I", body[:4])[0]
            if stype != 5:
                rec_idx += 1
                continue
            b_x0, b_y0, b_x1, b_y1 = struct.unpack("<4d", body[4:36])
            n_parts, n_pts = struct.unpack("<II", body[36:44])
            parts = list(struct.unpack(f"<{n_parts}I", body[44 : 44 + 4 * n_parts])) + [n_pts]
            pts_off = 44 + 4 * n_parts
            raw_pts = [
                struct.unpack("<2d", body[pts_off + 16 * i : pts_off + 16 * (i + 1)])
                for i in range(n_pts)
            ]
            proj_pts = [proj(x, y) for x, y in raw_pts]

            d_segs = []
            for pi in range(n_parts):
                ring = proj_pts[parts[pi] : parts[pi + 1]]
                simp = douglas_peucker(ring, eps)
                if len(simp) < 4:
                    simp = ring if len(ring) <= 6 else [ring[0], ring[len(ring) // 3], ring[(2 * len(ring)) // 3], ring[-1]]
                seg = "M" + "L".join(f"{x:.1f},{y:.1f}" for x, y in simp[:-1]) + "Z"
                d_segs.append(seg)

            row = dbf_rows[rec_idx]
            pid = int(row["POLY_ID"])
            paths[str(pid)] = "".join(d_segs)

            if row.get("MEGYE") == "Budapest":
                px0, py1 = proj(b_x0, b_y0)
                px1, py0 = proj(b_x1, b_y1)
                bx0, by0 = min(bx0, px0), min(by0, py0)
                bx1, by1 = max(bx1, px1), max(by1, py1)
            rec_idx += 1

    # Budapest viewBox pontos képaránnyal (W/H)
    bp_pad_y = 8.0
    bp_h = (by1 - by0) + 2.0 * bp_pad_y
    bp_w = bp_h * (width / height)
    bp_cx = (bx0 + bx1) / 2.0
    bp_cy = (by0 + by1) / 2.0
    bp_vb = f"{bp_cx - bp_w / 2.0:.1f} {bp_cy - bp_h / 2.0:.1f} {bp_w:.1f} {bp_h:.1f}"

    return {
        "viewBox": f"0 0 {width:.0f} {height:.1f}",
        "bpViewBox": bp_vb,
        "paths": paths,
    }


def compute_spatial_residuals(
    by_pid: dict[int, dict[str, Any]],
    adj: dict[int, list[int]],
    model_coefs: dict[str, dict[str, float]],
    winner: str,
    y_col: str,
    ex_cols: tuple[str, str, str, str],
) -> dict[int, tuple[float, float]]:
    """Kiszámítja a pontos SEM vagy SAR reziduálisokat (e) és illesztett értékeket (y_hat)."""
    c_n65, c_pop, c_szja, c_gzd = ex_cols
    pids = sorted(by_pid.keys())
    y = {p: float(by_pid[p][y_col]) for p in pids}
    xb = {
        p: (
            model_coefs["(Intercept)"]["est"]
            + model_coefs["N65_XAR21"]["est"] * float(by_pid[p][c_n65])
            + model_coefs["UNI_AR"]["est"] * (float(by_pid[p]["UNI_AR"]) * 100.0)
            + model_coefs["POP21"]["est"] * float(by_pid[p][c_pop])
            + model_coefs["SZJA_2020"]["est"] * float(by_pid[p][c_szja])
            + model_coefs["GZDSZRV21"]["est"] * float(by_pid[p][c_gzd])
        )
        for p in pids
    }
    if winner == "SEM":
        lam = model_coefs["lambda"]["est"]
        u = {p: y[p] - xb[p] for p in pids}
        res = {
            p: u[p] - lam * (sum(u[q] for q in adj[p]) / len(adj[p]) if adj[p] else 0.0)
            for p in pids
        }
    else:
        rho = model_coefs["rho"]["est"]
        res = {
            p: y[p] - rho * (sum(y[q] for q in adj[p]) / len(adj[p]) if adj[p] else 0.0) - xb[p]
            for p in pids
        }
    return {p: (round(res[p], 3), round(y[p] - res[p], 2)) for p in pids}


def compute_qq_plot_data(
    districts: list[dict[str, Any]],
    key_yr: str,
    sw_stat: float,
    sw_p: float,
) -> dict[str, Any]:
    """Kiszámítja a standardizált reziduálisok Q-Q kvantiliseit és a 95%-os CI sávot."""
    vals = [d["res"][key_yr][0] for d in districts]
    mean_v = statistics.mean(vals)
    sd_v = statistics.stdev(vals)
    std_pairs = sorted(((d["res"][key_yr][0] - mean_v) / sd_v, d["id"]) for d in districts)
    n = len(std_pairs)
    nd = statistics.NormalDist(0.0, 1.0)

    def r_quantile(sorted_vals: list[float], prob: float) -> float:
        h = (len(sorted_vals) - 1) * prob
        lo = int(math.floor(h))
        hi = int(math.ceil(h))
        return sorted_vals[lo] + (h - lo) * (sorted_vals[hi] - sorted_vals[lo])

    ord_vals = [sr for sr, _ in std_pairs]
    ps = [(i + 0.5) / n for i in range(n)]
    zs = [nd.inv_cdf(p) for p in ps]

    q25, q75 = r_quantile(ord_vals, 0.25), r_quantile(ord_vals, 0.75)
    z25, z75 = nd.inv_cdf(0.25), nd.inv_cdf(0.75)
    slope = (q75 - q25) / (z75 - z25)
    intercept = q25 - slope * z25
    crit = nd.inv_cdf(0.975)

    pts = []
    upper = []
    lower = []
    for (sr, pid), p, z in zip(std_pairs, ps, zs):
        fit_y = intercept + slope * z
        se = (slope / nd.pdf(z)) * math.sqrt(p * (1.0 - p) / n)
        pts.append([round(z, 3), round(sr, 3), pid])
        upper.append([round(z, 3), round(fit_y + crit * se, 3)])
        lower.append([round(z, 3), round(fit_y - crit * se, 3)])

    x_min = round(zs[0] - 0.25, 2)
    x_max = round(zs[-1] + 0.25, 2)
    y_min = round(min(min(ord_vals), min(v[1] for v in lower)) - 0.35, 2)
    y_max = round(max(max(ord_vals), max(v[1] for v in upper)) + 0.35, 2)
    line = [
        [x_min, round(intercept + slope * x_min, 3)],
        [x_max, round(intercept + slope * x_max, 3)],
    ]
    return {
        "pts": pts,
        "upper": upper,
        "lower": lower,
        "line": line,
        "xMin": x_min,
        "xMax": x_max,
        "yMin": y_min,
        "yMax": y_max,
        "swW": round(sw_stat, 4),
        "swP": round(sw_p, 4),
    }


def read_lisa_csv(path: Path) -> dict[int, dict[str, Any]]:
    out: dict[int, dict[str, Any]] = {}
    for r in read_csv_dicts(path):
        pid = int(float(r["POLY_ID"]))
        out[pid] = {
            "val": float(r["Ertek"]),
            "cluster": r["LISA_Cluster"],
            "p": float(r["p_used"]),
            "sig": r["Szignifikancia"],
            "lmi": float(r["Local_Morans_I"]),
        }
    return out


def parse_lisa_summary(path: Path) -> dict[str, Any]:
    txt = path.read_text(encoding="utf-8", errors="replace")
    m_z = re.search(r"standard deviate\s*=\s*([-0-9.eE]+),\s*p-value\s*([<=]\s*[^\s]+)", txt)
    m_mi = re.search(
        r"Moran I statistic\s+Expectation\s+Variance\s*\n\s*([-0-9.eE]+)\s+([-0-9.eE]+)\s+([-0-9.eE]+)",
        txt,
    )
    m_cl = re.search(
        r"Not Significant\s+High-High\s+Low-Low\s+Low-High\s+High-Low\s*\n\s*(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)",
        txt,
    )
    return {
        "moran_i": float(m_mi.group(1)) if m_mi else 0.0,
        "z": float(m_z.group(1)) if m_z else 0.0,
        "p_str": m_z.group(2).strip() if m_z else "",
        "ns": int(m_cl.group(1)) if m_cl else 0,
        "hh": int(m_cl.group(2)) if m_cl else 0,
        "ll": int(m_cl.group(3)) if m_cl else 0,
        "lh": int(m_cl.group(4)) if m_cl else 0,
        "hl": int(m_cl.group(5)) if m_cl else 0,
    }


def parse_collinearity_txt(path: Path) -> dict[str, Any]:
    txt = path.read_text(encoding="utf-8", errors="replace")
    vifs: dict[str, float] = {}
    m_vif = re.search(r"--- VIF \(Variancia Inflációs Faktor\) ---\s*\n(.*?)\n\s*\n", txt, re.S)
    if m_vif:
        lines = [ln.strip() for ln in m_vif.group(1).strip().splitlines() if ln.strip()]
        if len(lines) >= 2:
            keys = lines[0].split()
            vals = [float(x) for x in lines[1].split()]
            vifs = dict(zip(keys, vals))

    m_ci = re.search(r"Eigenvalue and Condition Index.*?\n-+\n(.*?)\n\s*\n", txt, re.S)
    max_ci = 0.0
    if m_ci:
        ci_vals = []
        for ln in m_ci.group(1).strip().splitlines()[1:]:
            parts = ln.split()
            if len(parts) >= 3:
                try:
                    ci_vals.append(float(parts[2]))
                except ValueError:
                    pass
        if ci_vals:
            max_ci = max(ci_vals)

    m_kmo = re.search(r"Overall MSA\s*=\s*([0-9.]+)", txt)
    return {
        "vifs": vifs,
        "max_ci": max_ci,
        "kmo": float(m_kmo.group(1)) if m_kmo else 0.0,
    }


def parse_spatial_tests_txt(path: Path) -> dict[str, Any]:
    txt = path.read_text(encoding="utf-8", errors="replace")
    m_z = re.search(r"Moran I statistic standard deviate\s*=\s*([-0-9.eE]+),\s*p-value\s*([<=]\s*[^\s]+)", txt)
    m_obs = re.search(r"Observed Moran I\s+Expectation\s+Variance\s*\n\s*([-0-9.eE]+)", txt)

    tests = {}
    for key in ("RSerr", "RSlag", "adjRSerr", "adjRSlag"):
        m = re.search(rf"{key}\s*=\s*([-0-9.eE]+),\s*df\s*=\s*\d+,\s*p-value\s*([<=]?\s*[^\s]+)", txt)
        if m:
            p_raw = m.group(2).replace("=", "").strip()
            tests[key] = {"stat": float(m.group(1)), "p_str": p_raw}
    return {
        "ols_moran_i": float(m_obs.group(1)) if m_obs else 0.0,
        "ols_moran_z": float(m_z.group(1)) if m_z else 0.0,
        "ols_moran_p": m_z.group(2).replace("=", "").strip() if m_z else "",
        "rs": tests,
    }


def parse_diagnostics_txt(path: Path) -> dict[str, list[dict[str, Any]]]:
    txt = path.read_text(encoding="utf-8", errors="replace")
    blocks = re.split(r"---\s*(2018|2022)[^-]*---", txt)
    res: dict[str, list[dict[str, Any]]] = {"2018": [], "2022": []}
    for i in range(1, len(blocks), 2):
        yr = blocks[i]
        body = blocks[i + 1].strip()
        rows = []
        for ln in body.splitlines()[1:]:
            ln = ln.strip()
            if not ln:
                continue
            m = re.match(r"^(.*?)\s+([-0-9.eE]+)\s+([-0-9.eE]+)\s+(TRUE|FALSE)$", ln)
            if m:
                rows.append(
                    {
                        "test": m.group(1).strip(),
                        "stat": float(m.group(2)),
                        "p": float(m.group(3)),
                        "pass": m.group(4) == "TRUE",
                    }
                )
        res[yr] = rows
    return res


def parse_stargazer_stats(txt_path: Path) -> dict[str, list[str]]:
    """Kinyeri a Nagelkerke R2, Lambda/Rho, R2, Adjusted R2 értékeket a stargazer txt-ből."""
    txt = txt_path.read_text(encoding="utf-8", errors="replace")
    stats: dict[str, list[str]] = {}
    for label in ("Nagelkerke R2", "Lambda", "Rho", "R2", "Adjusted R2"):
        m = re.search(rf"^{re.escape(label)}\s+(.*)$", txt, re.M)
        if m:
            vals = re.findall(r"[-0-9.]+", m.group(1))
            stats[label] = vals
    return stats


def parse_queen_summary(path: Path) -> dict[str, Any]:
    txt = path.read_text(encoding="utf-8", errors="replace")
    m_reg = re.search(r"Number of regions:\s*(\d+)", txt)
    m_lnk = re.search(r"Number of nonzero links:\s*(\d+)", txt)
    m_pct = re.search(r"Percentage nonzero weights:\s*([0-9.]+)", txt)
    m_avg = re.search(r"Average number of links:\s*([0-9.]+)", txt)
    return {
        "n": int(m_reg.group(1)) if m_reg else 197,
        "links": int(m_lnk.group(1)) if m_lnk else 1080,
        "pct": float(m_pct.group(1)) if m_pct else 2.78286,
        "avg": float(m_avg.group(1)) if m_avg else 5.482234,
    }


def load_regression_bundle(csv_path: Path, txt_path: Path) -> dict[str, Any]:
    rows = read_csv_dicts(csv_path)
    by_model: dict[str, dict[str, dict[str, float]]] = {}
    for r in rows:
        mod = r["model"]
        term = r["term"]
        by_model.setdefault(mod, {})[term] = {
            "est": float(r["estimate"]),
            "se": float(r["std.error"]),
            "stat": float(r["statistic"]),
            "p": float(r["p.value"]),
        }
    sg = parse_stargazer_stats(txt_path)
    return {"by_model": by_model, "stargazer": sg}


# ------------------------------------------------------------------------------
# 2. Képtömörítés (Base64 WebP / PNG fallback)
# ------------------------------------------------------------------------------

def encode_image_b64(img_path: Path, max_width: int = 1200, quality: int = 78) -> str:
    with Image.open(img_path) as im:
        if im.mode not in ("RGB", "RGBA"):
            im = im.convert("RGB")
        w, h = im.size
        if w > max_width:
            new_h = int(round(h * (max_width / w)))
            im = im.resize((max_width, new_h), Image.Resampling.LANCZOS)
        buf = io.BytesIO()
        try:
            im.save(buf, format="WEBP", quality=quality, method=6)
            mime = "image/webp"
        except Exception:
            buf = io.BytesIO()
            im.save(buf, format="PNG", optimize=True)
            mime = "image/png"
    b64 = base64.b64encode(buf.getvalue()).decode("ascii")
    return f"data:{mime};base64,{b64}"


# ------------------------------------------------------------------------------
# 3. Formázó segédfüggvények
# ------------------------------------------------------------------------------

def stars(p: float) -> str:
    if p < 0.001:
        return "***"
    if p < 0.01:
        return "**"
    if p < 0.05:
        return "*"
    return ""


def fmt_coef(val: float, p: float, is_std: bool = False) -> str:
    s = stars(p)
    av = abs(val)
    if is_std:
        num = f"{val:.2f}"
    elif av >= 10:
        num = f"{val:.2f}"
    elif av >= 0.05:
        num = f"{val:.2f}"
    elif av >= 0.001:
        num = f"{val:.3f}"
    elif av >= 0.00001:
        num = f"{val:.5f}"
    elif av == 0:
        num = "0.00"
    else:
        num = f"{val:.2e}"
    star_html = f'<span class="sig-star">{s}</span>' if s else ""
    return f"{num}{star_html}"


def fmt_p_hu(p_val: Any) -> str:
    if isinstance(p_val, str):
        return html.escape(p_val)
    if p_val < 0.0001:
        return "&lt; 0,0001"
    return f"{p_val:.4f}".replace(".", ",")


def fmt_num_hu(val: float, dec: int = 2) -> str:
    s = f"{val:,.{dec}f}"
    return s.replace(",", " ").replace(".", ",")


def extract_r_snippet(rel_path: str, start_line: int, end_line: int) -> str:
    p = PROJECT_ROOT / rel_path
    lines = p.read_text(encoding="utf-8", errors="replace").splitlines()
    return "\n".join(lines[start_line - 1 : end_line])


# ------------------------------------------------------------------------------
# 4. Teljes riport-összeállítás
# ------------------------------------------------------------------------------

TERM_ORDER = ["(Intercept)", "N65_XAR21", "UNI_AR", "POP21", "SZJA_2020", "GZDSZRV21"]
TERM_LABELS = {
    "(Intercept)": "Konstans (Constant)",
    "N65_XAR21": "65 év felettiek aránya (%)",
    "UNI_AR": "Felsőfokú végzettségűek aránya (%)",
    "POP21": "Lakónépesség száma (fő)",
    "SZJA_2020": "1 főre jutó SZJA-adóalap (ezer Ft/fő)",
    "GZDSZRV21": "Gazdasági szervezetek száma (db / 1000 fő)",
}


def build_all_data() -> dict[str, Any]:
    # --- DBF adatok ---
    dbf18 = read_dbf_records(PROJECT_ROOT / "shape_file_jaras/2018/jaras.dbf")
    dbf22 = read_dbf_records(PROJECT_ROOT / "shape_file_jaras/2022/jaras.dbf")
    by_pid18 = {int(r["POLY_ID"]): r for r in dbf18}
    by_pid22 = {int(r["POLY_ID"]): r for r in dbf22}

    # --- Leíró statisztikák ---
    def desc_stats(vals: list[float]) -> dict[str, float]:
        return {
            "mean": statistics.mean(vals),
            "sd": statistics.stdev(vals),
            "median": statistics.median(vals),
            "min": min(vals),
            "max": max(vals),
        }

    desc_specs = [
        ("Választási részvétel (%)", [float(r["MGJL18_LA"]) for r in dbf18], [float(r["MGJL_LA"]) for r in dbf22], "Endogén"),
        ("Fidesz–KDNP listás arány (%)", [float(r["FIDESZ18_A"]) for r in dbf18], [float(r["FIDESZ_LA"]) for r in dbf22], "Endogén"),
        ("Ellenzéki összefogás arány (%)", [float(r["ELLEN18_LA"]) for r in dbf18], [float(r["ELLEN_LA"]) for r in dbf22], "Endogén"),
        ("Ellenzék (2018 Jobbik nélkül, %)", [float(r["ELLEN18_LA"]) - float(r["JOBBIK18_A"]) for r in dbf18], [float(r["ELLEN_LA"]) for r in dbf22], "Endogén"),
        ("Jobbik (2018) / Mi Hazánk (2022) (%)", [float(r["JOBBIK18_A"]) for r in dbf18], [float(r["MIHZNK_LA"]) for r in dbf22], "Endogén"),
        ("65 év felettiek aránya (%)", [float(r["N65_XAR18"]) for r in dbf18], [float(r["N65_XAR21"]) for r in dbf22], "Exogén"),
        ("Felsőfokú végzettségűek aránya (%)", [float(r["UNI_AR"]) * 100.0 for r in dbf18], [float(r["UNI_AR"]) * 100.0 for r in dbf22], "Exogén"),
        ("Lakónépesség (fő)", [float(r["POP18"]) for r in dbf18], [float(r["POP21"]) for r in dbf22], "Exogén"),
        ("1 főre jutó SZJA-adóalap (ezer Ft/fő)", [float(r["SZJA_2018"]) for r in dbf18], [float(r["SZJA_2020"]) for r in dbf22], "Exogén"),
        ("Gazdasági szervezetek (db / 1000 fő)", [float(r["GZDSZRV18"]) for r in dbf18], [float(r["GZDSZRV21"]) for r in dbf22], "Exogén"),
    ]
    descriptives = [
        {"label": lbl, "role": role, "s18": desc_stats(v18), "s22": desc_stats(v22)}
        for lbl, v18, v22, role in desc_specs
    ]

    # --- Queen súlymátrix & térképgeometria ---
    queen = parse_queen_summary(PROJECT_ROOT / "outputs/Fidesz/Jaras/2022/txt/01_adatok_es_sulymatrix.txt")
    adj = read_gal_adjacency(PROJECT_ROOT / "shape_file_jaras/2022/jaras.gal")
    map_geom = load_jaras_svg_geometry(PROJECT_ROOT / "shape_file_jaras/2022/jaras.shp", dbf22)

    # --- LISA klaszterek CSV-kből ---
    lisa_csvs = {
        "resz_18": read_lisa_csv(PROJECT_ROOT / "outputs/Részvétel/Jaras/LISA/tables/Reszvetel_2018_LISA_eredmenyek.csv"),
        "resz_22": read_lisa_csv(PROJECT_ROOT / "outputs/Részvétel/Jaras/LISA/tables/Reszvetel_2022_LISA_eredmenyek.csv"),
        "fid_18": read_lisa_csv(PROJECT_ROOT / "outputs/Fidesz/Jaras/LISA/tables/Fidesz_2018_LISA_eredmenyek.csv"),
        "fid_22": read_lisa_csv(PROJECT_ROOT / "outputs/Fidesz/Jaras/LISA/tables/Fidesz_2022_LISA_eredmenyek.csv"),
        "ell_18": read_lisa_csv(PROJECT_ROOT / "outputs/Ellenzek/Jaras/LISA/tables/Ellenzek_2018_LISA_eredmenyek.csv"),
        "ell_nj": read_lisa_csv(PROJECT_ROOT / "outputs/Ellenzek/Jaras/LISA/tables/Ellenzek_2018_NoJobbik_LISA_eredmenyek.csv"),
        "ell_22": read_lisa_csv(PROJECT_ROOT / "outputs/Ellenzek/Jaras/LISA/tables/Ellenzek_2022_LISA_eredmenyek.csv"),
        "mhz_18": read_lisa_csv(PROJECT_ROOT / "outputs/MiHazank-Jobbik/Jaras/LISA/tables/Jobbik_2018_LISA_eredmenyek.csv"),
        "mhz_22": read_lisa_csv(PROJECT_ROOT / "outputs/MiHazank-Jobbik/Jaras/LISA/tables/MiHazank_2022_LISA_eredmenyek.csv"),
    }

    # --- Témák metaadatai és kimenetei ---
    topic_defs = [
        {
            "key": "reszvetel",
            "short_key": "resz",
            "folder": "Részvétel",
            "title": "Választási részvétel",
            "short": "Részvétel",
            "map_heading": "Részvételi eredmények (2018 vs. 2022)",
            "reg_heading": "A részvételi regressziós modell együtthatói",
            "winner": "SEM",
            "param_label": "Lambda",
            "y18": "MGJL18_LA",
            "y22": "MGJL_LA",
            "ic_csv": "outputs/Részvétel/Jaras/Egyben/tables/Reszvetel_18_22_AIC_BIC.csv",
            "reg_csv": "outputs/Részvétel/Jaras/Egyben/tables/Reszvetel_18_22_regresszios_tabla.csv",
            "reg_txt": "outputs/Részvétel/Jaras/Egyben/txt/03_Reszvetel_18_22_regresszios_tabla.txt",
            "diag_txt": "outputs/Részvétel/Jaras/Egyben/txt/02_Reszvetel_18_22_SEM_diagnosztika.txt",
            "lisa18_txt": "outputs/Részvétel/Jaras/LISA/txt/Reszvetel_2018_LISA_osszegzes.txt",
            "lisa22_txt": "outputs/Részvétel/Jaras/LISA/txt/Reszvetel_2022_LISA_osszegzes.txt",
            "pref": "SEM",
        },
        {
            "key": "fidesz",
            "short_key": "fid",
            "folder": "Fidesz",
            "title": "Fidesz–KDNP listás támogatottság",
            "short": "Fidesz–KDNP",
            "map_heading": "Fidesz–KDNP eredmények (2018 vs. 2022)",
            "reg_heading": "A Fidesz–KDNP regressziós modell együtthatói",
            "winner": "SEM",
            "param_label": "Lambda",
            "y18": "FIDESZ18_A",
            "y22": "FIDESZ_LA",
            "ic_csv": "outputs/Fidesz/Jaras/Egyben/tables/Fidesz_18_22_AIC_BIC.csv",
            "reg_csv": "outputs/Fidesz/Jaras/Egyben/tables/Fidesz_18_22_regresszios_tabla.csv",
            "reg_txt": "outputs/Fidesz/Jaras/Egyben/txt/03_Fidesz_18_22_regresszios_tabla.txt",
            "diag_txt": "outputs/Fidesz/Jaras/Egyben/txt/02_Fidesz_18_22_SEM_diagnosztika.txt",
            "lisa18_txt": "outputs/Fidesz/Jaras/LISA/txt/Fidesz_2018_LISA_osszegzes.txt",
            "lisa22_txt": "outputs/Fidesz/Jaras/LISA/txt/Fidesz_2022_LISA_osszegzes.txt",
            "pref": "SEM",
        },
        {
            "key": "ellenzek",
            "short_key": "ell",
            "folder": "Ellenzek",
            "title": "Ellenzéki összefogás listás támogatottsága",
            "short": "Ellenzék",
            "map_heading": "Ellenzéki eredmények (2018 vs. 2022)",
            "reg_heading": "Az ellenzéki regressziós modell együtthatói",
            "winner": "SEM",
            "param_label": "Lambda",
            "y18": "ELLEN18_LA",
            "y22": "ELLEN_LA",
            "ic_csv": "outputs/Ellenzek/Jaras/Egyben/tables/Ellenzek_18_22_AIC_BIC.csv",
            "reg_csv": "outputs/Ellenzek/Jaras/Egyben/tables/Ellenzek_18_22_regresszios_tabla.csv",
            "reg_txt": "outputs/Ellenzek/Jaras/Egyben/txt/03_Ellenzek_18_22_regresszios_tabla.txt",
            "diag_txt": "outputs/Ellenzek/Jaras/Egyben/txt/02_Ellenzek_18_22_SEM_diagnosztika.txt",
            "lisa18_txt": "outputs/Ellenzek/Jaras/LISA/txt/Ellenzek_2018_LISA_osszegzes.txt",
            "lisa22_txt": "outputs/Ellenzek/Jaras/LISA/txt/Ellenzek_2022_LISA_osszegzes.txt",
            "pref": "SEM",
        },
        {
            "key": "mihazank",
            "short_key": "mhz",
            "folder": "MiHazank-Jobbik",
            "title": "Mi Hazánk (2022) és Jobbik (2018) támogatottsága",
            "short": "Mi Hazánk – Jobbik",
            "map_heading": "Mi Hazánk – Jobbik eredmények (2018 vs. 2022)",
            "reg_heading": "A Mi Hazánk – Jobbik regressziós modell együtthatói",
            "winner": "SAR",
            "param_label": "Rho",
            "y18": "JOBBIK18_A",
            "y22": "MIHZNK_LA",
            "ic_csv": "outputs/MiHazank-Jobbik/Jaras/Egyben/tables/MiHazank_Jobbik_18_22_AIC_BIC.csv",
            "reg_csv": "outputs/MiHazank-Jobbik/Jaras/Egyben/tables/MiHazank_Jobbik_18_22_regresszios_tabla.csv",
            "reg_txt": "outputs/MiHazank-Jobbik/Jaras/Egyben/txt/03_MiHazank_Jobbik_18_22_regresszios_tabla.txt",
            "diag_txt": "outputs/MiHazank-Jobbik/Jaras/Egyben/txt/02_MiHazank_Jobbik_18_22_SAR_diagnosztika.txt",
            "lisa18_txt": "outputs/MiHazank-Jobbik/Jaras/LISA/txt/Jobbik_2018_LISA_osszegzes.txt",
            "lisa22_txt": "outputs/MiHazank-Jobbik/Jaras/LISA/txt/MiHazank_2022_LISA_osszegzes.txt",
            "pref": "SAR",
        },
    ]

    topics_data: dict[str, Any] = {}
    res_by_topic_yr: dict[str, dict[int, tuple[float, float]]] = {}
    res_bounds: dict[str, float] = {}
    for td in topic_defs:
        fld = td["folder"]
        pref = td["pref"]
        k = td["key"]
        sk = td["short_key"]
        win = td["winner"]
        reg_bundle = load_regression_bundle(PROJECT_ROOT / td["reg_csv"], PROJECT_ROOT / td["reg_txt"])
        diag_bundle = parse_diagnostics_txt(PROJECT_ROOT / td["diag_txt"])

        r18_map = compute_spatial_residuals(
            by_pid18, adj, reg_bundle["by_model"][f"2018 {win}"], win, td["y18"],
            ("N65_XAR18", "POP18", "SZJA_2018", "GZDSZRV18"),
        )
        r22_map = compute_spatial_residuals(
            by_pid22, adj, reg_bundle["by_model"][f"2022 {win}"], win, td["y22"],
            ("N65_XAR21", "POP21", "SZJA_2020", "GZDSZRV21"),
        )
        res_by_topic_yr[f"{sk}18"] = r18_map
        res_by_topic_yr[f"{sk}22"] = r22_map
        res_bounds[f"{sk}18"] = round(max(abs(v[0]) for v in r18_map.values()), 3)
        res_bounds[f"{sk}22"] = round(max(abs(v[0]) for v in r22_map.values()), 3)

        topics_data[k] = {
            **td,
            "ic_rows": read_csv_dicts(PROJECT_ROOT / td["ic_csv"]),
            "reg": reg_bundle,
            "diag": diag_bundle,
            "col18": parse_collinearity_txt(PROJECT_ROOT / f"outputs/{fld}/Jaras/2018/txt/02_ols_es_kollinearitas.txt"),
            "col22": parse_collinearity_txt(PROJECT_ROOT / f"outputs/{fld}/Jaras/2022/txt/02_ols_es_kollinearitas.txt"),
            "st18": parse_spatial_tests_txt(PROJECT_ROOT / f"outputs/{fld}/Jaras/2018/txt/03_terbeli_dependencia_tesztek.txt"),
            "st22": parse_spatial_tests_txt(PROJECT_ROOT / f"outputs/{fld}/Jaras/2022/txt/03_terbeli_dependencia_tesztek.txt"),
            "lisa18": parse_lisa_summary(PROJECT_ROOT / td["lisa18_txt"]),
            "lisa22": parse_lisa_summary(PROJECT_ROOT / td["lisa22_txt"]),
        }

    # --- Ellenzek 2018 Jobbik nélkül kontroll ---
    topics_data["ellenzek_nj"] = {
        "ic_rows": read_csv_dicts(PROJECT_ROOT / "outputs/Ellenzek/Jaras/Egyben/tables/Ellenzek_NoJobbik_18_22_AIC_BIC.csv"),
        "reg": load_regression_bundle(
            PROJECT_ROOT / "outputs/Ellenzek/Jaras/Egyben/tables/Ellenzek_NoJobbik_18_22_regresszios_tabla.csv",
            PROJECT_ROOT / "outputs/Ellenzek/Jaras/Egyben/txt/05_Ellenzek_NoJobbik_18_22_regresszios_tabla.txt",
        ),
        "diag": parse_diagnostics_txt(PROJECT_ROOT / "outputs/Ellenzek/Jaras/Egyben/txt/02_Ellenzek_NoJobbik_18_22_SEM_diagnosztika.txt"),
        "lisa_nj": parse_lisa_summary(PROJECT_ROOT / "outputs/Ellenzek/Jaras/LISA/txt/Ellenzek_2018_NoJobbik_LISA_osszegzes.txt"),
    }

    # --- 197 járás JSON a kereshető táblához + presetekhez + interaktív térképekhez ---
    districts = []
    for pid in sorted(by_pid22.keys()):
        r22 = by_pid22[pid]
        r18 = by_pid18[pid]
        districts.append(
            {
                "id": pid,
                "jaras": r22["JARASNEV"],
                "szekhely": r22["JARASKOZPO"],
                "megye": r22["MEGYE"],
                # 2018 & 2022 megfigyelt értékek
                "resz18": round(float(r18["MGJL18_LA"]), 2),
                "resz22": round(float(r22["MGJL_LA"]), 2),
                "fid18": round(float(r18["FIDESZ18_A"]), 2),
                "fid22": round(float(r22["FIDESZ_LA"]), 2),
                "ell18": round(float(r18["ELLEN18_LA"]), 2),
                "ell18_nj": round(float(r18["ELLEN18_LA"]) - float(r18["JOBBIK18_A"]), 2),
                "ell22": round(float(r22["ELLEN_LA"]), 2),
                "mhz18": round(float(r18["JOBBIK18_A"]), 2),
                "mhz22": round(float(r22["MIHZNK_LA"]), 2),
                # 2022-es 5 exogén
                "n65": round(float(r22["N65_XAR21"]), 2),
                "uni": round(float(r22["UNI_AR"]) * 100.0, 2),
                "pop": int(round(float(r22["POP21"]))),
                "szja": round(float(r22["SZJA_2020"]), 1),
                "gzd": round(float(r22["GZDSZRV21"]), 1),
                # 2018-as 5 exogén
                "n65_18": round(float(r18["N65_XAR18"]), 2),
                "uni_18": round(float(r18["UNI_AR"]) * 100.0, 2),
                "pop_18": int(round(float(r18["POP18"]))),
                "szja_18": round(float(r18["SZJA_2018"]), 1),
                "gzd_18": round(float(r18["GZDSZRV18"]), 1),
                # 2022 LISA klaszterek (táblához)
                "cl_resz22": lisa_csvs["resz_22"][pid]["cluster"],
                "cl_fid22": lisa_csvs["fid_22"][pid]["cluster"],
                "cl_ell22": lisa_csvs["ell_22"][pid]["cluster"],
                "cl_mhz22": lisa_csvs["mhz_22"][pid]["cluster"],
                "cl_resz18": lisa_csvs["resz_18"][pid]["cluster"],
                "cl_fid18": lisa_csvs["fid_18"][pid]["cluster"],
                "cl_ell18": lisa_csvs["ell_18"][pid]["cluster"],
                "cl_mhz18": lisa_csvs["mhz_18"][pid]["cluster"],
                # Kompakt LISA tuple-ök [cluster, lmi, p]
                "lisa": {
                    "resz18": [lisa_csvs["resz_18"][pid]["cluster"], round(lisa_csvs["resz_18"][pid]["lmi"], 3), round(lisa_csvs["resz_18"][pid]["p"], 4)],
                    "resz22": [lisa_csvs["resz_22"][pid]["cluster"], round(lisa_csvs["resz_22"][pid]["lmi"], 3), round(lisa_csvs["resz_22"][pid]["p"], 4)],
                    "fid18": [lisa_csvs["fid_18"][pid]["cluster"], round(lisa_csvs["fid_18"][pid]["lmi"], 3), round(lisa_csvs["fid_18"][pid]["p"], 4)],
                    "fid22": [lisa_csvs["fid_22"][pid]["cluster"], round(lisa_csvs["fid_22"][pid]["lmi"], 3), round(lisa_csvs["fid_22"][pid]["p"], 4)],
                    "ell18": [lisa_csvs["ell_18"][pid]["cluster"], round(lisa_csvs["ell_18"][pid]["lmi"], 3), round(lisa_csvs["ell_18"][pid]["p"], 4)],
                    "ell18_nj": [lisa_csvs["ell_nj"][pid]["cluster"], round(lisa_csvs["ell_nj"][pid]["lmi"], 3), round(lisa_csvs["ell_nj"][pid]["p"], 4)],
                    "ell22": [lisa_csvs["ell_22"][pid]["cluster"], round(lisa_csvs["ell_22"][pid]["lmi"], 3), round(lisa_csvs["ell_22"][pid]["p"], 4)],
                    "mhz18": [lisa_csvs["mhz_18"][pid]["cluster"], round(lisa_csvs["mhz_18"][pid]["lmi"], 3), round(lisa_csvs["mhz_18"][pid]["p"], 4)],
                    "mhz22": [lisa_csvs["mhz_22"][pid]["cluster"], round(lisa_csvs["mhz_22"][pid]["lmi"], 3), round(lisa_csvs["mhz_22"][pid]["p"], 4)],
                },
                # Kompakt reziduum tuple-ök [res_val, fit_val]
                "res": {
                    key_yr: list(res_by_topic_yr[key_yr][pid])
                    for key_yr in ("resz18", "resz22", "fid18", "fid22", "ell18", "ell22", "mhz18", "mhz22")
                },
            }
        )

    obs_bounds = {}
    for sk in ("resz", "fid", "ell"):
        vals_both = [d[f"{sk}18"] for d in districts] + [d[f"{sk}22"] for d in districts]
        b = [round(min(vals_both), 1), round(max(vals_both), 1)]
        obs_bounds[f"{sk}18"] = b
        obs_bounds[f"{sk}22"] = b
    obs_bounds["mhz18"] = [round(min(d["mhz18"] for d in districts), 1), round(max(d["mhz18"] for d in districts), 1)]
    obs_bounds["mhz22"] = [round(min(d["mhz22"] for d in districts), 1), round(max(d["mhz22"] for d in districts), 1)]

    map_meta = {
        "obsBounds": obs_bounds,
        "resBounds": res_bounds,
    }

    qq_data = {}
    for td in topic_defs:
        sk = td["short_key"]
        diag = topics_data[td["key"]]["diag"]
        for yr_s, yr_f in (("18", "2018"), ("22", "2022")):
            sw_row = diag[yr_f][3]
            qq_data[f"{sk}{yr_s}"] = compute_qq_plot_data(
                districts, f"{sk}{yr_s}", sw_row["stat"], sw_row["p"]
            )

    # --- SAR impacts (Mi Hazánk - Jobbik) ---
    topics_data["mihazank"]["impacts_nyers"] = read_csv_dicts(
        PROJECT_ROOT / "outputs/MiHazank-Jobbik/Jaras/Egyben/tables/MiHazank_Jobbik_18_22_SAR_impacts_nyers.csv"
    )
    topics_data["mihazank"]["impacts_std"] = read_csv_dicts(
        PROJECT_ROOT / "outputs/MiHazank-Jobbik/Jaras/Egyben/tables/MiHazank_Jobbik_18_22_SAR_impacts_std.csv"
    )

    # --- Szimulátor koefficiensek (nyers becsült paraméterek közvetlenül a CSV-kből) ---
    sim_coeffs = {}
    for k in ("reszvetel", "fidesz", "ellenzek", "mihazank"):
        win = topics_data[k]["winner"]
        bm = topics_data[k]["reg"]["by_model"]
        m18 = bm[f"2018 {win}"]
        m22 = bm[f"2022 {win}"]
        extra_key = "lambda" if win == "SEM" else "rho"
        sim_coeffs[k] = {
            "type": win,
            "m18": {t: m18[t]["est"] for t in TERM_ORDER + [extra_key]},
            "m22": {t: m22[t]["est"] for t in TERM_ORDER + [extra_key]},
        }

    # --- Szimulátor presetek valódi 2022 jaras.dbf adatokból ---
    mean_ex = {
        "n65": round(statistics.mean([d["n65"] for d in districts]), 2),
        "uni": round(statistics.mean([d["uni"] for d in districts]), 2),
        "pop": int(round(statistics.mean([d["pop"] for d in districts]))),
        "szja": round(statistics.mean([d["szja"] for d in districts]), 1),
        "gzd": round(statistics.mean([d["gzd"] for d in districts]), 1),
    }
    preset_names = ["Budapest 02. kerület", "Győri járás", "Ózdi járás", "Fehérgyarmati járás", "Mórahalmi járás"]
    d_by_name = {d["jaras"]: d for d in districts}
    presets = [{"name": "Országos járási átlag", **mean_ex}]
    for nm in preset_names:
        d = d_by_name[nm]
        presets.append({"name": nm, "n65": d["n65"], "uni": d["uni"], "pop": d["pop"], "szja": d["szja"], "gzd": d["gzd"]})

    slider_bounds = {
        "n65": {"min": round(min(d["n65"] for d in districts), 1), "max": round(max(d["n65"] for d in districts), 1), "step": 0.1, "def": mean_ex["n65"]},
        "uni": {"min": round(min(d["uni"] for d in districts), 1), "max": round(max(d["uni"] for d in districts), 1), "step": 0.1, "def": mean_ex["uni"]},
        "pop": {"min": min(d["pop"] for d in districts), "max": max(d["pop"] for d in districts), "step": 500, "def": mean_ex["pop"]},
        "szja": {"min": round(min(d["szja"] for d in districts), 0), "max": round(max(d["szja"] for d in districts), 0), "step": 10, "def": round(mean_ex["szja"])},
        "gzd": {"min": round(min(d["gzd"] for d in districts), 0), "max": round(max(d["gzd"] for d in districts), 0), "step": 5, "def": round(mean_ex["gzd"])},
    }

    # --- R-kód függelék ---
    r_snippets = {
        "workflow": extract_r_snippet("codes/Fidesz/Jaras/run_fidesz_jaras_pipeline.R", 1, 51),
        "helpers": extract_r_snippet("codes/utils/00_spatial_helpers.R", 240, 415),
        "lisa": extract_r_snippet("codes/utils/01_lisa_mapping.R", 15, 115),
        "impacts": extract_r_snippet("codes/utils/02_reporting_tables.R", 370, 445),
    }

    return {
        "descriptives": descriptives,
        "queen": queen,
        "districts": districts,
        "map_geom": map_geom,
        "map_meta": map_meta,
        "qq_data": qq_data,
        "topics": topics_data,
        "sim_coeffs": sim_coeffs,
        "presets": presets,
        "slider_bounds": slider_bounds,
        "r_snippets": r_snippets,
    }


# ------------------------------------------------------------------------------
# 5. HTML komponens renderelők
# ------------------------------------------------------------------------------

def render_ic_table(ic_rows: list[dict[str, str]], winner: str) -> str:
    cols = list(ic_rows[0].keys())
    th = "".join(f"<th>{html.escape(c)}</th>" for c in cols)
    trs = []
    for row in ic_rows:
        is_win = row[cols[0]].strip() == winner
        cls = ' class="winner-row"' if is_win else ""
        badge = ' <span class="badge badge-cyan">Nyertes (BIC)</span>' if is_win else ""
        tds = []
        for idx, c in enumerate(cols):
            val = html.escape(row[c])
            if idx == 0:
                tds.append(f"<td><strong>{val}</strong>{badge}</td>")
            elif idx == 1:
                tds.append(f'<td class="num">{val}</td>')
            else:
                v_num = val.replace(",", "").strip()
                try:
                    v_fmt = f"{int(round(float(v_num))):,}".replace(",", " ")
                except ValueError:
                    v_fmt = val
                tds.append(f'<td class="num">{v_fmt}</td>')
        trs.append(f"<tr{cls}>{''.join(tds)}</tr>")
    return f"""
    <div class="table-wrap">
      <table class="data-table">
        <thead><tr>{th}</tr></thead>
        <tbody>{''.join(trs)}</tbody>
      </table>
    </div>"""


def render_reg_table(
    reg_bundle: dict[str, Any],
    winner: str,
    param_label: str,
    col18_label: str,
    col22_label: str,
) -> str:
    bm = reg_bundle["by_model"]
    sg = reg_bundle["stargazer"]
    m_keys = ["2018 OLS", "2018 OLS (Std)", f"2018 {winner}", f"2018 {winner} (Std)",
              "2022 OLS", "2022 OLS (Std)", f"2022 {winner}", f"2022 {winner} (Std)"]

    trs = []
    for term in TERM_ORDER:
        tds = [f"<td>{html.escape(TERM_LABELS[term])}</td>"]
        for mk in m_keys:
            d = bm[mk][term]
            is_std = "(Std)" in mk
            cls = "num spatial-col" if winner in mk else "num"
            tds.append(f'<td class="{cls}">{fmt_coef(d["est"], d["p"], is_std=is_std)}</td>')
        trs.append(f"<tr>{''.join(tds)}</tr>")

    # Alsó illeszkedési sorok (stargazer txt-ből pontosan)
    nk = sg.get("Nagelkerke R2", [])
    par = sg.get(param_label, [])
    r2 = sg.get("R2", [])
    ar2 = sg.get("Adjusted R2", [])

    def map_sg(vals: list[str], target_indices: list[int]) -> list[str]:
        out = ["—"] * 8
        for v, ti in zip(vals, target_indices):
            out[ti] = v.replace(".", ",")
        return out

    nk_row = map_sg(nk, [2, 3, 6, 7])
    par_row = map_sg(par, [2, 3, 6, 7])
    r2_row = map_sg(r2, [0, 1, 4, 5])
    ar2_row = map_sg(ar2, [0, 1, 4, 5])

    footer_specs = [
        ("Nagelkerke R²", nk_row),
    ]
    if param_label != "Rho":
        footer_specs.append((f"Térbeli paraméter ({param_label})", par_row))
    footer_specs.append(("Korrigált R² (Adj. R²)", ar2_row))
    ftrs = []
    for lbl, arr in footer_specs:
        tds = [f"<td><strong>{lbl}</strong></td>"]
        for idx, v in enumerate(arr):
            cls = "num spatial-col" if idx in (2, 3, 6, 7) else "num"
            tds.append(f'<td class="{cls}"><strong>{v}</strong></td>')
        ftrs.append(f'<tr class="summary-row">{"".join(tds)}</tr>')

    win_desc = "Spatial Error (SEM)" if winner == "SEM" else "Spatial Lag (SAR)"
    return f"""
    <div class="table-wrap">
      <table class="data-table reg-table">
        <thead>
          <tr>
            <th rowspan="3" style="vertical-align: middle;">Magyarázó változó</th>
            <th colspan="4">{html.escape(col18_label)}</th>
            <th colspan="4">{html.escape(col22_label)}</th>
          </tr>
          <tr>
            <th colspan="2">OLS</th>
            <th colspan="2" class="spatial-th">{win_desc}</th>
            <th colspan="2">OLS</th>
            <th colspan="2" class="spatial-th">{win_desc}</th>
          </tr>
          <tr>
            <th>Nyers (b)</th><th>Std (β)</th><th class="spatial-th">Nyers (b)</th><th class="spatial-th">Std (β)</th>
            <th>Nyers (b)</th><th>Std (β)</th><th class="spatial-th">Nyers (b)</th><th class="spatial-th">Std (β)</th>
          </tr>
        </thead>
        <tbody>
          {''.join(trs)}
          {''.join(ftrs)}
        </tbody>
      </table>
      <p class="table-note">Szignifikancia: <code>*p&lt;0,05; **p&lt;0,01; ***p&lt;0,001</code>. Az együtthatók és illeszkedési mutatók közvetlenül a becsült modellekből származnak.</p>
    </div>"""


def render_impacts_table(rows: list[dict[str, str]], is_std: bool) -> str:
    by_grp: dict[str, dict[str, dict[str, str]]] = {}
    vars_order = []
    for r in rows:
        g = r["Group"]
        v = r["Variable"]
        if v not in vars_order:
            vars_order.append(v)
        by_grp.setdefault(g, {})[v] = r
    groups = list(by_grp.keys())
    g1, g2 = groups[0], groups[1]

    trs = []
    for v in vars_order:
        r1 = by_grp[g1][v]
        r2 = by_grp[g2][v]
        tds = [f"<td>{html.escape(r1['Valtozo'])}</td>"]
        for r in (r1, r2):
            for col_est, col_p in (("Direct", "Direct_p"), ("Indirect", "Indirect_p"), ("Total", "Total_p")):
                tds.append(f'<td class="num">{fmt_coef(float(r[col_est]), float(r[col_p]), is_std=is_std)}</td>')
        trs.append(f"<tr>{''.join(tds)}</tr>")

    return f"""
    <div class="table-wrap">
      <table class="data-table">
        <thead>
          <tr>
            <th rowspan="2" style="vertical-align: middle;">Változó</th>
            <th colspan="3">{html.escape(g1)}</th>
            <th colspan="3">{html.escape(g2)}</th>
          </tr>
          <tr>
            <th>Direkt</th><th>Indirekt (Spillover)</th><th>Totál</th>
            <th>Direkt</th><th>Indirekt (Spillover)</th><th>Totál</th>
          </tr>
        </thead>
        <tbody>{''.join(trs)}</tbody>
      </table>
      <p class="table-note">Szimulációs p-értékek alapján számítva (<code>*p&lt;0,05; **p&lt;0,01; ***p&lt;0,001</code>).</p>
    </div>"""


def render_rs_col_table(t: dict[str, Any]) -> str:
    col18, col22 = t["col18"], t["col22"]
    st18, st22 = t["st18"], t["st22"]
    rs_keys = [
        ("OLS reziduális Moran's I", "moran"),
        ("Rao's Score – Spatial Error (RSerr)", "RSerr"),
        ("Rao's Score – Spatial Lag (RSlag)", "RSlag"),
        ("Robusztus RS – Error (adjRSerr)", "adjRSerr"),
        ("Robusztus RS – Lag (adjRSlag)", "adjRSlag"),
    ]
    trs = []
    for lbl, rk in rs_keys:
        if rk == "moran":
            s18 = f'I = {fmt_num_hu(st18["ols_moran_i"], 3)} (Z = {fmt_num_hu(st18["ols_moran_z"], 2)})'
            p18 = fmt_p_hu(st18["ols_moran_p"])
            s22 = f'I = {fmt_num_hu(st22["ols_moran_i"], 3)} (Z = {fmt_num_hu(st22["ols_moran_z"], 2)})'
            p22 = fmt_p_hu(st22["ols_moran_p"])
        else:
            s18 = fmt_num_hu(st18["rs"][rk]["stat"], 2)
            p18 = fmt_p_hu(st18["rs"][rk]["p_str"])
            s22 = fmt_num_hu(st22["rs"][rk]["stat"], 2)
            p22 = fmt_p_hu(st22["rs"][rk]["p_str"])
        trs.append(
            f"<tr><td>{lbl}</td><td class='num'>{s18}</td><td class='num'>{p18}</td>"
            f"<td class='num'>{s22}</td><td class='num'>{p22}</td></tr>"
        )
    max_vif18 = max(col18["vifs"].values()) if col18["vifs"] else 0.0
    max_vif22 = max(col22["vifs"].values()) if col22["vifs"] else 0.0
    return f"""
    <div class="meta-pills-row">
      <span class="meta-pill">2018 Max VIF: <strong>{fmt_num_hu(max_vif18, 2)}</strong> | KMO: <strong>{fmt_num_hu(col18['kmo'], 2)}</strong> | Max CI: <strong>{fmt_num_hu(col18['max_ci'], 1)}</strong></span>
      <span class="meta-pill">2022 Max VIF: <strong>{fmt_num_hu(max_vif22, 2)}</strong> | KMO: <strong>{fmt_num_hu(col22['kmo'], 2)}</strong> | Max CI: <strong>{fmt_num_hu(col22['max_ci'], 1)}</strong></span>
    </div>
    <div class="table-wrap">
      <table class="data-table">
        <thead>
          <tr><th>Térbeli dependencia teszt (OLS)</th><th>2018 Statisztika</th><th>2018 p-érték</th><th>2022 Statisztika</th><th>2022 p-érték</th></tr>
        </thead>
        <tbody>{''.join(trs)}</tbody>
      </table>
    </div>"""


def render_diag_table(diag: dict[str, list[dict[str, Any]]]) -> str:
    trs = []
    for d18, d22 in zip(diag["2018"], diag["2022"]):
        b18 = '<span class="badge badge-green">Megfelelt</span>' if d18["pass"] else '<span class="badge badge-warn">Eltérés (p&lt;0,05)</span>'
        b22 = '<span class="badge badge-green">Megfelelt</span>' if d22["pass"] else '<span class="badge badge-warn">Eltérés (p&lt;0,05)</span>'
        trs.append(
            f"<tr><td>{html.escape(d18['test'])}</td>"
            f"<td class='num'>{fmt_num_hu(d18['stat'], 3)}</td><td class='num'>{fmt_p_hu(d18['p'])}</td><td class='center'>{b18}</td>"
            f"<td class='num'>{fmt_num_hu(d22['stat'], 3)}</td><td class='num'>{fmt_p_hu(d22['p'])}</td><td class='center'>{b22}</td></tr>"
        )
    return f"""
    <div class="table-wrap">
      <table class="data-table">
        <thead>
          <tr>
            <th>Diagnosztikai próba (nyertes modell)</th>
            <th>2018 Stat.</th><th>2018 p</th><th>2018 Státusz</th>
            <th>2022 Stat.</th><th>2022 p</th><th>2022 Státusz</th>
          </tr>
        </thead>
        <tbody>{''.join(trs)}</tbody>
      </table>
    </div>"""


def render_lisa_strip(lisa: dict[str, Any], label: str) -> str:
    return f"""
    <div class="lisa-strip">
      <div class="lisa-stat"><span>{label} Globális Moran's I:</span> <strong>{fmt_num_hu(lisa['moran_i'], 3)}</strong> (Z = {fmt_num_hu(lisa['z'], 2)}, p {html.escape(lisa['p_str'])})</div>
      <div class="lisa-pills">
        <span class="lisa-pill hh">HH: {lisa['hh']}</span>
        <span class="lisa-pill ll">LL: {lisa['ll']}</span>
        <span class="lisa-pill lh">LH: {lisa['lh']}</span>
        <span class="lisa-pill hl">HL: {lisa['hl']}</span>
        <span class="lisa-pill ns">Nem szign.: {lisa['ns']}</span>
      </div>
    </div>"""


def render_interactive_map_card(
    map_id: str,
    mode: str,
    topic_short_key: str,
    year: str,
    title: str,
    subtitle: str = "",
    pair_id: str = "",
) -> str:
    sub_html = f'<div class="imap-sub">{html.escape(subtitle)}</div>' if subtitle else ""
    return f"""
      <figure class="fig-card imap-card">
        {sub_html}
        <div class="imap-stage" id="{map_id}" data-mode="{mode}" data-topic="{topic_short_key}" data-year="{year}" data-title="{html.escape(title)}" data-subtitle="{html.escape(subtitle)}" data-pair="{pair_id}"></div>
        <div class="imap-legend" id="{map_id}-legend"></div>
        <figcaption>
          <span>{html.escape(title)}</span>
          <span class="map-act-bar">
            <button type="button" class="map-act-btn" onclick="toggleMapBudapest('{map_id}', this)" title="Budapest kerületeinek nagyítása">📍 Budapest</button>
            <button type="button" class="map-act-btn" onclick="openMapLightbox('{map_id}')" title="Teljes képernyős interaktív térkép">🔍 Nagyítás</button>
          </span>
        </figcaption>
      </figure>"""


def render_interactive_qq_card(
    qq_id: str,
    key_yr: str,
    title: str,
    subtitle: str,
) -> str:
    return f"""
      <figure class="fig-card imap-card">
        <div class="imap-sub">{html.escape(subtitle)}</div>
        <div class="iqq-stage" id="{qq_id}" data-qq-key="{key_yr}" data-title="{html.escape(title)}" data-subtitle="{html.escape(subtitle)}"></div>
        <div class="imap-legend">
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-point);border-radius:50%;"></span>Adatpontok</span>
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-line);height:3px;"></span>Elméleti egyenes</span>
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-ci-fill);border-color:var(--qq-ci-stroke);"></span>95% CI sáv</span>
        </div>
        <figcaption>
          <span>{html.escape(title)}</span>
          <span class="map-act-bar">
            <button type="button" class="map-act-btn" onclick="openQqLightbox('{qq_id}')" title="Teljes képernyős Q–Q diagram">🔍 Nagyítás</button>
          </span>
        </figcaption>
      </figure>"""


def render_topic_section(
    sec_id: str,
    sec_num: str,
    t: dict[str, Any],
    narrative_html: str,
    lisa_interp_html: str = "",
    reg_interp_html: str = "",
    extra_html: str = "",
) -> str:
    k = t["key"]
    sk = t["short_key"]
    win = t["winner"]

    lisa_cap18 = f"{t['short']} 2018 – LISA klasztertérkép" if k != "mihazank" else "Jobbik 2018 – LISA klasztertérkép"
    lisa_cap22 = f"{t['short']} 2022 – LISA klasztertérkép" if k != "mihazank" else "Mi Hazánk 2022 – LISA klasztertérkép"
    lisa_grid_html = f"""
      <div class="fig-grid-2">
        <div class="lisa-col">
          {render_lisa_strip(t["lisa18"], "2018")}
          {render_interactive_map_card(f"imap-lisa-{k}-18", "lisa", sk, "18", lisa_cap18, pair_id=f"imap-lisa-{k}-22")}
        </div>
        <div class="lisa-col">
          {render_lisa_strip(t["lisa22"], "2022")}
          {render_interactive_map_card(f"imap-lisa-{k}-22", "lisa", sk, "22", lisa_cap22, pair_id=f"imap-lisa-{k}-18")}
        </div>
      </div>"""

    lisa_interp_block = f'<div class="narrative-box">{lisa_interp_html}</div>' if lisa_interp_html else ""
    reg_interp_block = f'<div class="narrative-box">{reg_interp_html}</div>' if reg_interp_html else ""

    col18_lbl = f"{t['short']} 2018" if k != "mihazank" else "Jobbik 2018"
    col22_lbl = f"{t['short']} 2022" if k != "mihazank" else "Mi Hazánk 2022"

    obs18_cap = "2018 – Tényleges eredmény (%)" if k != "mihazank" else "Jobbik 2018 – Tényleges eredmény (%)"
    obs22_cap = "2022 – Tényleges eredmény (%)" if k != "mihazank" else "Mi Hazánk 2022 – Tényleges eredmény (%)"

    def moran_sub(yr: str) -> str:
        rows = t["diag"].get(yr, [])
        if len(rows) > 1:
            return f"Reziduális Moran's I = {fmt_num_hu(rows[1]['stat'], 4)} (p = {fmt_num_hu(rows[1]['p'], 3)})"
        return ""

    def sw_sub(yr: str) -> str:
        rows = t["diag"].get(yr, [])
        if len(rows) > 3:
            return f"Shapiro–Wilk W = {fmt_num_hu(rows[3]['stat'], 4)} (p = {fmt_num_hu(rows[3]['p'], 3)})"
        return "95%-os konfidencia-intervallum"

    return f"""
    <section id="{sec_id}" class="glass-card section-card">
      <div class="section-header">
        <span class="section-num">{sec_num}</span>
        <div>
          <h2>{html.escape(t['title'])}</h2>
          <p class="section-sub">Kiválasztott nyertes modell (BIC): <strong>{win}</strong> &bull; N = 197 járás &bull; Queen súlymátrix (W)</p>
        </div>
      </div>

      <h3>{html.escape(t['map_heading'])}</h3>
      <div class="fig-grid-2">
        {render_interactive_map_card(f"imap-obs-{k}-18", "obs", sk, "18", obs18_cap, pair_id=f"imap-obs-{k}-22")}
        {render_interactive_map_card(f"imap-obs-{k}-22", "obs", sk, "22", obs22_cap, pair_id=f"imap-obs-{k}-18")}
      </div>

      <div class="narrative-box">
        {narrative_html}
      </div>

      <h3>LISA (Local Moran's I) térbeli klaszterek (2018 vs. 2022)</h3>
      {lisa_grid_html}
      {lisa_interp_block}

      <h3>AIC–BIC táblázat</h3>
      <details class="table-fold">
        <summary>📊 6-modelles AIC–BIC összehasonlítás (Nyertes: {win})</summary>
        <div class="table-fold-body">
          {render_ic_table(t['ic_rows'], win)}
        </div>
      </details>

      <h3>{html.escape(t['reg_heading'])}</h3>
      {reg_interp_block}
      {render_reg_table(t['reg'], win, t['param_label'], col18_lbl, col22_lbl)}

      {extra_html}

      <h3>Reziduális diagnosztika ({win})</h3>
      <div class="tab-group">
        <div class="tab-bar">
          <button class="tab-btn active" onclick="switchTab(this, 'diag-{k}-22')">2022 Reziduum &amp; Q–Q</button>
          <button class="tab-btn" onclick="switchTab(this, 'diag-{k}-18')">2018 Reziduum &amp; Q–Q</button>
        </div>

        <div id="diag-{k}-22" class="tab-panel active">
          <div class="fig-grid-2">
            {render_interactive_qq_card(f"iqq-{k}-22", f"{sk}22", f"2022 Q–Q plot ({win}, 95% CI)", sw_sub("2022"))}
            {render_interactive_map_card(f"imap-res-{k}-22", "res", sk, "22", f"2022 Reziduálisok térképe ({win})", subtitle=moran_sub("2022"))}
          </div>
        </div>

        <div id="diag-{k}-18" class="tab-panel">
          <div class="fig-grid-2">
            {render_interactive_qq_card(f"iqq-{k}-18", f"{sk}18", f"2018 Q–Q plot ({win}, 95% CI)", sw_sub("2018"))}
            {render_interactive_map_card(f"imap-res-{k}-18", "res", sk, "18", f"2018 Reziduálisok térképe ({win})", subtitle=moran_sub("2018"))}
          </div>
        </div>
      </div>

      {render_diag_table(t['diag'])}
    </section>"""


# ------------------------------------------------------------------------------
# 6. Fő HTML sablon és generálás
# ------------------------------------------------------------------------------

def build_html(data: dict[str, Any]) -> str:
    topics = data["topics"]
    resz = topics["reszvetel"]
    fid = topics["fidesz"]
    ell = topics["ellenzek"]
    ell_nj = topics["ellenzek_nj"]
    mhz = topics["mihazank"]
    queen = data["queen"]
    sb = data["slider_bounds"]

    # Gyors segéd az aktuális NK R2 és Lambda/Rho kinyeréséhez KPI-hoz és szintézishez
    def sg_val(t_obj: dict[str, Any], key: str, idx: int) -> str:
        arr = t_obj["reg"]["stargazer"].get(key, [])
        return arr[idx].replace(".", ",") if idx < len(arr) else "—"

    # Leíró statisztikai táblázat
    desc_rows_html = []
    for d in data["descriptives"]:
        s18, s22 = d["s18"], d["s22"]
        dec = 0 if "Lakónépesség" in d["label"] else (1 if "SZJA" in d["label"] or "Gazdasági" in d["label"] else 2)
        role_cls = "badge-amber" if d["role"] == "Endogén" else "badge-cyan"
        desc_rows_html.append(
            f"<tr><td>{html.escape(d['label'])}</td><td><span class='badge {role_cls}'>{d['role']}</span></td>"
            f"<td class='num'>{fmt_num_hu(s18['mean'], dec)}</td><td class='num'>{fmt_num_hu(s18['sd'], dec)}</td>"
            f"<td class='num'>{fmt_num_hu(s18['min'], dec)}–{fmt_num_hu(s18['max'], dec)}</td>"
            f"<td class='num'>{fmt_num_hu(s22['mean'], dec)}</td><td class='num'>{fmt_num_hu(s22['sd'], dec)}</td>"
            f"<td class='num'>{fmt_num_hu(s22['min'], dec)}–{fmt_num_hu(s22['max'], dec)}</td></tr>"
        )

    # Ellenzék 2018 Jobbik nélkül extra szekcióblokk
    nj_lisa = ell_nj["lisa_nj"]
    ell_extra = f"""
      <div class="callout-card">
        <h3>Kontrollvizsgálat: 2018-as ellenzéki összefogás a Jobbik nélkül (vs. 2022)</h3>
        <p>Az OTDK dolgozat egyik kulcskérdése, hogy a 2022-es hatpárti <em>Egységben Magyarországért</em> listája miért szerepelt mintegy 700 ezer szavazattal gyengébben a 2018-as külön induló pártok összegénél. Ha a 2018-as baloldali-liberális-zöld pártok (MSZP–Párbeszéd + DK + LMP + Momentum + Együtt) eredményét a Jobbik nélkül összegezzük, a 2018-as térbeli eloszlás és a <code>SEM</code> paraméterek rendkívül közel kerülnek a 2022-es valósághoz (<code>Nagelkerke R² = {sg_val(ell_nj, 'Nagelkerke R2', 0)}</code>, <code>λ = {sg_val(ell_nj, 'Lambda', 0)}</code>; 2018 Jobbik nélkül globális Moran's I = <strong>{fmt_num_hu(nj_lisa['moran_i'], 3)}</strong> vs. 2022: <strong>{fmt_num_hu(ell['lisa22']['moran_i'], 3)}</strong>).</p>
        <div class="tab-group">
          <div class="tab-bar">
            <button class="tab-btn active" onclick="switchTab(this, 'nj-reg-tab')">NoJobbik Regressziós tábla</button>
            <button class="tab-btn" onclick="switchTab(this, 'nj-ic-tab')">NoJobbik AIC / BIC &amp; Diagnosztika</button>
            <button class="tab-btn" onclick="switchTab(this, 'nj-lisa-tab')">2018 Jobbik nélkül LISA térkép</button>
          </div>
          <div id="nj-reg-tab" class="tab-panel active">
            {render_reg_table(ell_nj['reg'], 'SEM', 'Lambda', 'Pszeudo Összefogás 2018 (Jobbik nélkül)', 'Összefogás 2022')}
          </div>
          <div id="nj-ic-tab" class="tab-panel">
            {render_ic_table(ell_nj['ic_rows'], 'SEM')}
            {render_diag_table(ell_nj['diag'])}
          </div>
          <div id="nj-lisa-tab" class="tab-panel">
            <div class="fig-grid-2">
              <div class="lisa-col">
                {render_lisa_strip(nj_lisa, '2018 Jobbik nélkül')}
                {render_interactive_map_card('imap-lisa-ell-nj', 'lisa', 'ell_nj', '18', '2018 (Jobbik nélkül) – LISA klasztertérkép', pair_id='imap-lisa-ell-nj22')}
              </div>
              <div class="lisa-col">
                {render_lisa_strip(ell['lisa22'], '2022 Összefogás')}
                {render_interactive_map_card('imap-lisa-ell-nj22', 'lisa', 'ell', '22', '2022 Összefogás – LISA klasztertérkép', pair_id='imap-lisa-ell-nj')}
              </div>
            </div>
          </div>
        </div>
      </div>"""

    # Mi Hazánk SAR impacts() extra szekcióblokk
    mhz_extra = f"""
      <div class="callout-card">
        <h3>SAR Spillover hatáselemzés: Direkt, Indirekt és Totál hatások</h3>
        <p>Mivel a <code>SAR</code> modell tartalmazza a szomszédos járások függő változóját (\\(\\rho W y\\)), a regressziós \\(\\hat{{\\beta}}\\) együtthatók önmagukban nem értelmezhetők teljes parciális hatásként. A <strong>direkt hatás</strong> a saját járáson belüli (visszacsatolásokkal korrigált) hatást, az <strong>indirekt (spillover) hatás</strong> a szomszédos járásokból átszűrődő multiplikátor-hatást mutatja: mind 2018-ban (Jobbik, \\(\\rho = {sg_val(mhz, 'Rho', 0)}\\)), mind 2022-ben (Mi Hazánk, \\(\\rho = {sg_val(mhz, 'Rho', 2)}\\)) a szomszédsági továbbgyűrűzés több mint kétszerese a közvetlen hatásnak.</p>
        <div class="tab-group">
          <div class="tab-bar">
            <button class="tab-btn active" onclick="switchTab(this, 'imp-std-tab')">Standardizált hatások (β)</button>
            <button class="tab-btn" onclick="switchTab(this, 'imp-raw-tab')">Nyers hatások (százalékpont)</button>
          </div>
          <div id="imp-std-tab" class="tab-panel active">
            {render_impacts_table(mhz['impacts_std'], is_std=True)}
          </div>
          <div id="imp-raw-tab" class="tab-panel">
            {render_impacts_table(mhz['impacts_nyers'], is_std=False)}
          </div>
        </div>
      </div>"""

    # Narratívák az OTDK dolgozat alapján, a pontos újrafuttatott eredményekkel összhangban
    narr_resz = f"""
    <p>A választási részvétel mind 2018-ban, mind 2022-ben a <code>SEM</code> (Spatial Error Model) specifikációban érte el a legjobb illeszkedést (BIC: <strong>968</strong> ill. <strong>963</strong>; <code>Nagelkerke R² = {sg_val(resz, 'Nagelkerke R2', 0)} → {sg_val(resz, 'Nagelkerke R2', 2)}</code>, <code>λ = {sg_val(resz, 'Lambda', 0)} → {sg_val(resz, 'Lambda', 2)}</code>). A két választás között a térbeli szerkezet figyelemreméltóan stabil maradt: a magas részvételű (<em>High-High</em>) klaszterek Budapesten, az agglomerációban és a Nyugat-/Közép-Dunántúlon összpontosulnak (<strong>{resz['lisa18']['hh']} → {resz['lisa22']['hh']}</strong> járás), míg az alacsony részvételű (<em>Low-Low</em>) térségek Északkelet-Magyarországon és a Tiszántúlon rajzolódnak ki.</p>
    <p>A standardizált együtthatók alapján messze a legerősebb pozitív meghatározó az <strong>1 főre jutó SZJA-adóalap</strong> (\\(\\beta = +0{{,}}54^{{***}}\\) és \\(+0{{,}}53^{{***}}\\)), amelyet a <strong>felsőfokú végzettségűek aránya</strong> (\\(\\beta = +0{{,}}27^{{***}}\\)) és a <strong>65 év felettiek aránya</strong> (\\(\\beta = +0{{,}}25^{{***}}\\) → \\(+0{{,}}26^{{***}}\\)) követ, valamint az 1000 főre jutó gazdasági szervezetek száma is pozitív (\\(\\beta = +0{{,}}16^{{**}}\\) → \\(+0{{,}}14^{{**}}\\)). 2022-ben a népességszám enyhe negatív hatása is szignifikánssá vált (\\(\\beta = -0{{,}}11^{{**}}\\)).</p>"""

    narr_fid = f"""
    <p>A Fidesz–KDNP listás támogatottsága 2018-ról 2022-re országosan és járási szinten is erősödött, miközben a társadalmi-gazdasági meghatározottság ugrásszerűen felerősödött: a <code>SEM</code> modell magyarázóereje <code>Nagelkerke R² = {sg_val(fid, 'Nagelkerke R2', 0)}</code>-ről (<code>λ = {sg_val(fid, 'Lambda', 0)}</code>) <strong>{sg_val(fid, 'Nagelkerke R2', 2)}</strong>-re (<code>λ = {sg_val(fid, 'Lambda', 2)}</code>) nőtt. A LISA térképek alapján 2022-ben a magas támogatottságú (<em>High-High</em>) magterület markánsan Északkelet-Magyarországra és Szabolcs-Szatmár-Bereg járásaira tolódott (míg a nyugat-magyarországi kiemelkedés a szomszédos járásokhoz viszonyítva mérséklődött), az alacsony támogatottságú (<em>Low-Low</em>, 32 járás) pólust pedig Budapest és az agglomeráció alkotja.</p>
    <p>Mindkét évben az <strong>1 főre jutó SZJA-adóalap</strong> a legerősebb negatív prediktor (\\(\\beta = -0{{,}}36^{{***}}\\) → <strong>\\(-0{{,}}51^{{***}}\\)</strong>): a szerényebb jövedelmű járásokban jóval magasabb a kormánypárti támogatottság. Szintén negatív hatású a <strong>65 év felettiek aránya</strong> (\\(\\beta = -0{{,}}22^{{***}}\\) → \\(-0{{,}}29^{{***}}\\)), a <strong>lakónépesség</strong> (\\(-0{{,}}18^{{***}}\\) → \\(-0{{,}}12^{{***}}\\)) és a <strong>felsőfokú végzettségűek aránya</strong> (\\(-0{{,}}13^{{*}}\\) → \\(-0{{,}}16^{{***}}\\)), miközben a többi tényező kontrollálása mellett az <strong>1000 főre jutó gazdasági szervezetek száma</strong> pozitív előjellel jelenik meg (\\(\\beta = +0{{,}}19^{{**}}\\) → \\(+0{{,}}17^{{***}}\\)).</p>"""

    narr_ell = f"""
    <p>Az egyesült ellenzék listás eredménye nagy vonalakban a Fidesz–KDNP tükörképe: a <code>SEM</code> modell magyarázóereje 2018-as teljes ellenzéki pszeudo-összefogáshoz képest (<code>Nagelkerke R² = {sg_val(ell, 'Nagelkerke R2', 0)}</code>) 2022-re <strong>{sg_val(ell, 'Nagelkerke R2', 2)}</strong>-re (<code>λ = {sg_val(ell, 'Lambda', 2)}</code>) emelkedett. A LISA-elemzésben Budapest és az agglomeráció, valamint a nagyobb egyetemi városok járásai (Szeged, Pécs, Dunaújváros) alkotják a <em>High-High</em> magot (29 járás 2022-ben), szemben az északkeleti <em>Low-Low</em> tömbbel (17 járás).</p>
    <p>A legerősebb pozitív tényező mindkét évben az <strong>1 főre jutó SZJA-adóalap</strong> (\\(\\beta = +0{{,}}38^{{***}}\\) → \\(+0{{,}}45^{{***}}\\)), ezt követi a <strong>65 év felettiek aránya</strong> (\\(+0{{,}}24^{{***}}\\) → \\(+0{{,}}29^{{***}}\\)) és a <strong>lakónépesség</strong> (\\(+0{{,}}22^{{***}}\\) → \\(+0{{,}}18^{{***}}\\)), 2022-re pedig a <strong>felsőfokú végzettségűek aránya</strong> is szignifikáns pozitívvá válik (\\(+0{{,}}11^{{*}}\\)). A gazdasági szervezetek száma kontrollváltozóként negatív (\\(-0{{,}}17^{{**}}\\) → \\(-0{{,}}16^{{**}}\\)).</p>"""

    narr_mhz = f"""
    <p>A többi témától eltérően a 2018-as Jobbik és a 2022-es Mi Hazánk esetén mind a robusztus Rao's Score teszt (<code>adjRSlag</code>: p &lt; 0,000001), mind a BIC kritérium a <strong>Spatial Autoregressive (<code>SAR</code>)</strong> modellt hozta ki nyertesnek (2018 BIC: <strong>1 037</strong>, <code>ρ = {sg_val(mhz, 'Rho', 0)}</code>, <code>NK R² = {sg_val(mhz, 'Nagelkerke R2', 0)}</code>; 2022 BIC: <strong>624</strong>, <code>ρ = {sg_val(mhz, 'Rho', 2)}</code>, <code>NK R² = {sg_val(mhz, 'Nagelkerke R2', 2)}</code>). Ez arra utal, hogy a radikális jobboldali támogatottságban erős regionális-szomszédsági átterjedési (spillover) dinamika működik.</p>
    <p>Területileg a két párt bázisa részben átrendeződött (Budapesten mindkettő átlag alatti, míg az Alföld déli–középső része, különösen a Mórahalmi és Csongrád-Csanád / Jász-Nagykun-Szolnok megyei járások közös bázispontok). A 2018-as Jobbik modellben a <strong>gazdasági szervezetek száma</strong> (direkt \\(\\beta = -0{{,}}24^{{***}}\\), totál \\(-0{{,}}64^{{***}}\\)) és a <strong>nyers OLS-ben az SZJA-adóalap</strong> is erős negatív hatású volt (\\(\\beta_{{OLS}} = -0{{,}}40^{{***}}\\), ami a <code>SAR</code>-ban térbeli kontroll mellett elhalványul). 2022-ben a Mi Hazánk <code>SAR</code> modelljében az 5 exogén mutató közül <strong>egyedül a gazdasági szervezetek alacsonyabb sűrűsége maradt statisztikailag szignifikáns</strong> (direkt \\(\\beta = -0{{,}}19^{{**}}\\), indirekt \\(-0{{,}}39^{{*}}\\), totál \\(-0{{,}}58^{{**}}\\)).</p>"""

    lisa_interp_resz = """
    <p><strong>A LISA-térképek értelmezése:</strong> A választási részvétel térbeli szerkezete 2018 és 2022 között rendkívül stabil, erősen kétpólusú képet mutat. A <strong>magas részvételű (<em>High-High</em>) klaszterek</strong> (38 &rarr; 40 járás) egyértelműen két nagy térségben összpontosulnak: <strong>Budapest szinte teljes területén és a Pest megyei agglomerációban</strong> (Budapest 19 &rarr; 18 kerület, élén a XII. kerület 82,54% &rarr; 83,11%, a II. kerület 81,59% &rarr; 81,66% és a XVI. kerület 80,35% &rarr; 81,01% értékével; Pest megye 8 járása), valamint <strong>Nyugat-Dunántúlon</strong> (Vas megye 5 járása és Győr-Moson-Sopron 3 &rarr; 5 járása, továbbá Komárom-Esztergom 2 járása).</p>
    <p>Ezzel szemben az <strong>alacsony részvételű (<em>Low-Low</em>) összefüggő zóna</strong> (19 &rarr; 29 járás) <strong>Északkelet-Magyarországon és a Tiszántúlon</strong> húzódik (2022-re már Borsod-Abaúj-Zemplén 9, Szabolcs-Szatmár-Bereg 7, Hajdú-Bihar 5 és Jász-Nagykun-Szolnok 4 járásával; a legalacsonyabb részvétellel a Cigándi [50,14% &rarr; 51,35%] és az Ózdi járásban [56,38% &rarr; 55,13%]). Figyelemre méltóak a <strong><em>High-Low</em> városi kiugrók</strong> (Debrecen, Nyíregyháza, Szolnok, Tiszaújváros, 2018-ban Pécs): ezek a nagyobb egyetemi és ipari központok környezetüknél lényegesen aktívabb szavazói szigetet alkotnak a keleti régióban.</p>"""

    reg_interp_resz = f"""
    <p><strong>A térbeli regressziós együtthatók magyarázata (SEM):</strong> A részvételi modellben a <code>SEM</code> illeszkedése kiemelkedő (<code>Nagelkerke R² = {sg_val(resz, 'Nagelkerke R2', 0)} &rarr; {sg_val(resz, 'Nagelkerke R2', 2)}</code>), a szignifikáns \\(\\lambda = {sg_val(resz, 'Lambda', 0)} \\to {sg_val(resz, 'Lambda', 2)}\\) hibatag-paraméter pedig arra utal, hogy a járások részvételi szintjében megmaradó, a modell által nem mért lokális kulturális és intézményi hatások is pozitívan korrelálnak a szomszédos járásokéval. A <strong>nyers együtthatók (<em>b</em>)</strong> a magyarázó változó 1 egységnyi növekedéséhez tartozó várható részvétel-változást mutatják százalékpontban (más tényezők változatlansága mellett), míg a <strong>standardizált együtthatók (<em>&beta;</em>)</strong> az 1 szórásnyi elmozdulás hatását adva összemérhetővé teszik az öt változó relatív erejét:</p>
    <p>Mindkét évben az <strong>1 főre jutó SZJA-adóalap</strong> a legerősebb hajtóerő (\\(\\beta = +0{{,}}54^{{***}}\\) &rarr; \\(+0{{,}}53^{{***}}\\); nyers becslés szerint minden +100 eFt/fő jövedelemnövekedés 2018-ban +1,22, 2022-ben +0,85 százalékponttal magasabb részvétellel jár). Közel azonos súllyal növeli a részvételt a <strong>felsőfokú végzettségűek aránya</strong> (\\(\\beta = +0{{,}}27^{{***}}\\); +1 százalékpont diplomás &rarr; +0,30 &rarr; +0,32 %p részvétel) és a <strong>65 év felettiek aránya</strong> (\\(\\beta = +0{{,}}25^{{***}}\\) &rarr; \\(+0{{,}}26^{{***}}\\); +1 %p időskorú &rarr; +0,54 %p részvétel). Az <strong>1000 főre jutó gazdasági szervezetek száma</strong> mérsékelt pozitív hatású (\\(\\beta = +0{{,}}16^{{**}}\\) &rarr; \\(+0{{,}}14^{{**}}\\)), míg a <strong>lakónépesség</strong> csak 2022-ben válik enyhén negatívvá (\\(\\beta = -0{{,}}11^{{**}}\\)).</p>"""

    lisa_interp_fid = """
    <p><strong>A LISA-térképek értelmezése:</strong> A Fidesz–KDNP területi bázisának kétpólusú eloszlása látványos keleti súlypont-eltolódást mutat 2018 és 2022 között. A <strong>magas támogatottságú (<em>High-High</em>) klaszterek</strong> száma 28-ról 19 járásra tömörült: 2018-ban a kormánypárt két erős magterülettel rendelkezett — egyrészt <strong>Szabolcs-Szatmár-Bereg</strong> járásaiban (9 járás), másrészt <strong>Nyugat-Dunántúlon</strong> (Vas megye 6 járása, élén a Vasvári járással [67,34%], valamint Győr-Moson-Sopron 5 járása, köztük a Téti járás [66,54%]). 2022-re a magas arányok tovább nőttek (csúcsok: Kunhegyesi járás 73,97%, Fehérgyarmati 73,58%, Baktalórántházai 71,98%), azonban a lokális csúcspont markánsan <strong>Északkelet-Magyarországra koncentrálódott</strong> (Szabolcs-Szatmár-Bereg 9, Borsod-Abaúj-Zemplén 3 és Hajdú-Bihar 2 járása).</p>
    <p>Az <strong>alacsony támogatottságú (<em>Low-Low</em>) pólus</strong> mindkét választáson rendkívül stabilan 32 járásból áll: ide tartozik <strong>Budapest mind a 23 kerülete</strong> (legalacsonyabb a XIII. [31,08% &rarr; 33,35%] és a XIV. kerület [35,50% &rarr; 37,24%]) valamint a környező <strong>Pest megyei agglomeráció</strong> (8 &rarr; 7 járás). A keleti és alföldi <em>High-High</em> tengerből ugyanakkor 2022-re 7 járás szignifikáns <strong><em>Low-High</em> városi szigetként</strong> vált ki (Debrecen, Nyíregyháza, Szolnok, Sátoraljaújhely).</p>"""

    reg_interp_fid = f"""
    <p><strong>A térbeli regressziós együtthatók magyarázata (SEM):</strong> A Fidesz–KDNP esetében a <code>SEM</code> modell magyarázóereje jelentősen erősödött két ciklus között (<code>Nagelkerke R² = {sg_val(fid, 'Nagelkerke R2', 0)} &rarr; {sg_val(fid, 'Nagelkerke R2', 2)}</code>), a rendkívül magas \\(\\lambda = {sg_val(fid, 'Lambda', 0)} \\to {sg_val(fid, 'Lambda', 2)}\\) érték pedig azt jelzi, hogy az öt társadalmi-gazdasági változón túlmutató regionális történelmi-kulturális mintázatok is szorosan együtt mozognak a szomszédos járásokban. A <strong>nyers együtthatók (<em>b</em>)</strong> a konkrét százalékpontos elmozdulást, míg a <strong>standardizált együtthatók (<em>&beta;</em>)</strong> az egyes törésvonalak egymáshoz viszonyított súlyát számszerűsítik:</p>
    <p>A legerősebb negatív meghatározó mindkét évben az <strong>1 főre jutó SZJA-adóalap</strong>, amelynek hatása 2022-re tovább élesedett (\\(\\beta = -0{{,}}36^{{***}}\\) &rarr; \\(-0{{,}}51^{{***}}\\); +100 eFt/fő jövedelem mellett átlagosan 1,20 &rarr; 1,31 százalékponttal alacsonyabb Fidesz-arány). Szintén erős negatív hatású a <strong>65 év felettiek aránya</strong> (\\(\\beta = -0{{,}}22^{{***}}\\) &rarr; \\(-0{{,}}29^{{***}}\\); +1 %p időskorú &rarr; &minus;0,68 &rarr; &minus;0,93 %p), a <strong>felsőfokú végzettségűek aránya</strong> (\\(\\beta = -0{{,}}13^{{*}}\\) &rarr; \\(-0{{,}}16^{{***}}\\); +1 %p diplomás &rarr; &minus;0,21 &rarr; &minus;0,30 %p) és a <strong>lakónépesség</strong> (\\(\\beta = -0{{,}}18^{{***}}\\) &rarr; \\(-0{{,}}12^{{***}}\\)). Érdekesség, hogy a jövedelem és az iskolázottság kiszűrése után az <strong>1000 főre jutó gazdasági szervezetek száma</strong> mindkét évben szignifikáns <em>pozitív</em> parciális előjellel jelenik meg (\\(\\beta = +0{{,}}19^{{**}}\\) &rarr; \\(+0{{,}}17^{{***}}\\); +100 vállalkozás/1000 fő &rarr; kb. +2,0 %p).</p>"""

    lisa_interp_ell = """
    <p><strong>A LISA-térképek értelmezése:</strong> Az egyesült ellenzék szavazati megoszlása szinte pontos tükörképe a kormánypárti térképnek, ám jóval koncentráltabb városi-agglomerációs fókusszal. A <strong>magas támogatottságú (<em>High-High</em>) magot</strong> (31 &rarr; 29 járás) kizárólag a <strong>főváros összes (23) kerülete</strong> és közvetlen <strong>Pest megyei agglomerációja</strong> (8 &rarr; 6 járás) alkotja, legkiemelkedőbb eredményekkel a XIII. (64,86% &rarr; 55,80%), a XIV. (60,49% &rarr; 51,56%) és 2022-ben a II. kerületben (49,80%).</p>
    <p>Az <strong>alacsony támogatottságú (<em>Low-Low</em>) klaszterek</strong> (26 &rarr; 17 járás) 2018-ban még kettős bázisra épültek (Szabolcs-Szatmár-Bereg 7 járása mellett Vas 5 és Győr-Moson-Sopron 4 járása), majd 2022-re elsősorban <strong>Északkelet-Magyarország periferikus vidéki járásaiban</strong> maradtak fenn (Szabolcs-Szatmár-Bereg 8 járása, köztük a Baktalórántházai [19,83%], Fehérgyarmati és Csengeri járás; míg a legmélyebb pont a Kunhegyesi [19,36%] és a Vasvári [19,63%] járás volt). A vidéki <strong><em>High-Low</em> szigetek</strong> (4 &rarr; 7 járás: Pécs, Debrecen, Nyíregyháza, Kalocsa) jól jelzik, hogy a nagyobb vidéki városokban az ellenzék lényegesen erősebb maradt, mint az őket körülvevő vidékiesebb járásokban.</p>"""

    reg_interp_ell = f"""
    <p><strong>A térbeli regressziós együtthatók magyarázata (SEM):</strong> A két választás között az ellenzéki <code>SEM</code> modell magyarázóereje jelentősen nőtt (<code>Nagelkerke R² = {sg_val(ell, 'Nagelkerke R2', 0)} &rarr; {sg_val(ell, 'Nagelkerke R2', 2)}</code>), a rendkívül magas \\(\\lambda = {sg_val(ell, 'Lambda', 0)} \\to {sg_val(ell, 'Lambda', 2)}\\) érték pedig azt mutatja, hogy a szomszédos járások hibatagjai között erős térbeli közös mozgás érvényesül a 5 exogén mutatón felül is. A <strong>nyers (<em>b</em>)</strong> és <strong>standardizált (<em>&beta;</em>)</strong> együtthatók a Fidesz–KDNP ellentétes tükörképét rajzolják ki:</p>
    <p>A legmeghatározóbb pozitív tényező mindkét évben az <strong>1 főre jutó SZJA-adóalap</strong> (\\(\\beta = +0{{,}}38^{{***}}\\) &rarr; \\(+0{{,}}45^{{***}}\\); +100 eFt/fő jövedelem &rarr; +1,21 &rarr; +1,05 %p), ezt követi a <strong>65 év felettiek aránya</strong> (\\(\\beta = +0{{,}}24^{{***}}\\) &rarr; \\(+0{{,}}29^{{***}}\\); +1 %p &rarr; +0,73 &rarr; +0,85 %p) és a nagyobb városokat jelző <strong>lakónépesség</strong> (\\(\\beta = +0{{,}}22^{{***}}\\) &rarr; \\(+0{{,}}18^{{***}}\\)). A <strong>felsőfokú végzettségűek aránya</strong> 2018-ban önállóan még nem volt szignifikáns (\\(+0{{,}}09\\)), 2022-re viszont a magasabb diplomás arány már szignifikánsan emelte az ellenzéki összefogás szavazatarányát (\\(\\beta = +0{{,}}11^{{*}}\\), nyers +0,18 %p / 1 %p diplomás). A <strong>gazdasági szervezetek száma</strong> kontrollváltozóként mindvégig enyhén negatív hatású (\\(\\beta = -0{{,}}17^{{**}}\\) &rarr; \\(-0{{,}}16^{{**}}\\)).</p>"""

    lisa_interp_mhz = """
    <p><strong>A LISA-térképek értelmezése:</strong> A négy vizsgált dimenzió közül itt figyelhető meg a legnagyobb földrajzi áthelyeződés 2018 (Jobbik) és 2022 (Mi Hazánk) között. 2018-ban a Jobbik <strong>magas támogatottságú (<em>High-High</em>) fellegvárai</strong> (36 járás) egybefüggő észak-magyarországi és közép-tiszavidéki tömböt alkottak (Borsod-Abaúj-Zemplén 12, Heves 7 és Jász-Nagykun-Szolnok 6 járása; csúcsok a Gyöngyösi [33,91%], a Törökszentmiklósi [33,37%] és a Putnoki járásban [31,14%]). Ezzel szemben 2022-re a Mi Hazánk <strong><em>High-High</em> magterülete</strong> (24 járás) markánsan délre, a <strong>Dél-Alföldre</strong> helyeződött át (Bács-Kiskun 8, Csongrád-Csanád 4, Békés 4 járása; élén a Mórahalmi [12,59%] és a Jánoshalmai járással [11,03%], valamint Nógrádban Balassagyarmattal [10,44%]).</p>
    <p>Mindkét párt <strong>alacsony támogatottságú (<em>Low-Low</em>) centruma</strong> (33 &rarr; 31 járás) változatlanul <strong>Budapest belső és külső kerületeiben</strong> (21 kerület, legalacsonyabb az I., II. és XII. kerület: 7,65–7,73% &rarr; 2,47–2,58%) és a nyugati/fővárosi agglomerációban található; 2022-ben ehhez társult még Szabolcs-Szatmár-Bereg 4 keleti járása. Dél-Magyarországon 2022-ben 4 szignifikáns <strong><em>Low-High</em> városi sziget</strong> is megjelenik (köztük Szeged és Hódmezővásárhely járása), amelyek jóval mérsékeltebb radikális jobboldali eredményt produkáltak környezetüknél.</p>"""

    reg_interp_mhz = f"""
    <p><strong>A térbeli regressziós együtthatók magyarázata (SAR):</strong> A többi dimenziótól eltérően itt a <code>SAR</code> (Spatial Autoregressive) modell győzött (<code>Nagelkerke R² = {sg_val(mhz, 'Nagelkerke R2', 0)} &rarr; {sg_val(mhz, 'Nagelkerke R2', 2)}</code>), erős pozitív térbeli autoregresszív paraméterrel (\\(\\rho = {sg_val(mhz, 'Rho', 0)} \\to {sg_val(mhz, 'Rho', 2)}\\)). Módszertanilag döntő fontosságú, hogy a <code>SAR</code> modell táblázatában szereplő <strong>nyers (<em>b</em>) és standardizált (<em>&beta;</em>) együtthatók csak a közvetlen „kiinduló” hatást</strong> ragadják meg, nem a teljes ceteris paribus változást — mivel egy járás elmozdulása a szomszédos járások \\(\\rho W y\\) tagján keresztül többlépcsős visszacsatolást indít el (a teljes direkt, indirekt és totál hatásokat közvetlenül az alábbi spillover táblázat mutatja be).</p>
    <p>Ennek figyelembevételével a térbeli késleltetés bevonása után a 2018-as és 2022-es modellekben az öt társadalmi-gazdasági változó közül <strong>kizárólag az 1000 főre jutó gazdasági szervezetek száma maradt statisztikailag szignifikáns</strong> (2018: \\(\\beta = -0{{,}}21^{{***}}\\), nyers \\(b = -0{{,}}015\\); 2022: \\(\\beta = -0{{,}}16^{{**}}\\), nyers \\(b = -0{{,}}0035\\)): vagyis mindkét párt gyengébb az élénk vállalkozói aktivitású térségekben. Az életkor, a diplomás arány, a népesség és az SZJA-adóalap önálló parciális hatása a szomszédsági átterjedés kiszűrése mellett statisztikailag elhalványul (nem szignifikáns).</p>"""

    sec_51 = render_topic_section("sec-reszvetel", "7.1", resz, narr_resz, lisa_interp_html=lisa_interp_resz, reg_interp_html=reg_interp_resz)
    sec_52 = render_topic_section("sec-fidesz", "7.2", fid, narr_fid, lisa_interp_html=lisa_interp_fid, reg_interp_html=reg_interp_fid)
    sec_53 = render_topic_section("sec-ellenzek", "7.3", ell, narr_ell, lisa_interp_html=lisa_interp_ell, reg_interp_html=reg_interp_ell, extra_html=ell_extra)
    sec_54 = render_topic_section("sec-mihazank", "7.4", mhz, narr_mhz, lisa_interp_html=lisa_interp_mhz, reg_interp_html=reg_interp_mhz, extra_html=mhz_extra)

    # Szintézis mátrix (4 téma standardizált béta + modellilleszkedés)
    def get_beta_cell(t_obj: dict[str, Any], yr: str, term: str) -> str:
        win = t_obj["winner"]
        d = t_obj["reg"]["by_model"][f"{yr} {win} (Std)"][term]
        return fmt_coef(d["est"], d["p"], is_std=True)

    synth_rows = []
    for term in TERM_ORDER[1:]:
        synth_rows.append(
            f"<tr><td>{html.escape(TERM_LABELS[term])}</td>"
            f"<td class='num'>{get_beta_cell(resz, '2018', term)}</td><td class='num'>{get_beta_cell(resz, '2022', term)}</td>"
            f"<td class='num'>{get_beta_cell(fid, '2018', term)}</td><td class='num'>{get_beta_cell(fid, '2022', term)}</td>"
            f"<td class='num'>{get_beta_cell(ell, '2018', term)}</td><td class='num'>{get_beta_cell(ell, '2022', term)}</td>"
            f"<td class='num'>{get_beta_cell(mhz, '2018', term)}</td><td class='num'>{get_beta_cell(mhz, '2022', term)}</td></tr>"
        )

    megyek_sorted = sorted({d["megye"] for d in data["districts"]})
    megye_opts = "".join(f'<option value="{html.escape(m)}">{html.escape(m)}</option>' for m in megyek_sorted)
    preset_btns = "".join(
        f'<button class="preset-btn{" active" if i == 0 else ""}" onclick="applyPreset({i}, this)">{html.escape(p["name"])}</button>'
        for i, p in enumerate(data["presets"])
    )

    js_data_json = json.dumps(
        {
            "districts": data["districts"],
            "mapGeom": data["map_geom"],
            "mapMeta": data["map_meta"],
            "qqData": data["qq_data"],
            "simCoeffs": data["sim_coeffs"],
            "presets": data["presets"],
        },
        ensure_ascii=False,
    )

    return f"""<!DOCTYPE html>
<html lang="hu" data-theme="dark">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <title>Imre Kovács — Választási Magatartás Térbeli Ökonometriai Elemzése (2018–2022)</title>

  <link rel="preconnect" href="https://fonts.googleapis.com" />
  <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin />
  <link href="https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700&family=Outfit:wght@500;600;700;800&family=Fira+Code:wght@400;500;600&display=swap" rel="stylesheet" />

  <script>
    window.MathJax = {{
      tex: {{
        inlineMath: [['\\\\(', '\\\\)']],
        displayMath: [['$$', '$$'], ['\\\\[', '\\\\]']],
        processEscapes: true
      }},
      options: {{
        skipHtmlTags: ['script', 'noscript', 'style', 'textarea', 'pre', 'code']
      }}
    }};
  </script>
  <script async src="https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml.js"></script>

  <style>
    /* KovacsImi Portfolio Dark Glassmorphism Design System */
    :root {{
      --bg-base:        #0a0e1a;
      --bg-surface:     #0f1528;
      --bg-card:        rgba(15, 21, 40, 0.74);
      --bg-glass:       rgba(255, 255, 255, 0.04);
      --bg-glass-hover: rgba(255, 255, 255, 0.09);
      --border-glass:   rgba(255, 255, 255, 0.09);
      --border-glow:    rgba(0, 212, 255, 0.35);

      --accent-cyan:    #00d4ff;
      --accent-purple:  #7c3aed;
      --accent-pink:    #ec4899;
      --accent-emerald: #10b981;
      --accent-amber:   #f59e0b;
      --accent-danger:  #ef4444;
      --accent-grad:    linear-gradient(135deg, #00d4ff 0%, #7c3aed 100%);

      --text-primary:   #f0f4ff;
      --text-secondary: #9fb0d9;
      --text-muted:     #67789e;

      --map-ns-fill:      #263147;
      --map-stroke:       rgba(148, 163, 184, 0.42);
      --map-hover-stroke: #00d4ff;
      --map-stage-bg:     rgba(7, 11, 22, 0.58);
      --tooltip-bg:       rgba(10, 14, 26, 0.94);

      --qq-bg:            rgba(7, 11, 22, 0.72);
      --qq-grid:          rgba(148, 163, 184, 0.16);
      --qq-axis:          rgba(148, 163, 184, 0.50);
      --qq-label:         #cbd5e1;
      --qq-point:         #38bdf8;
      --qq-point-stroke:  #0a0e1a;
      --qq-line:          #f87171;
      --qq-ci-fill:       rgba(56, 189, 248, 0.22);
      --qq-ci-stroke:     #60a5fa;

      --shadow-card:    0 10px 36px rgba(0, 0, 0, 0.48);
      --radius-card:    18px;
      --radius-pill:    999px;
      --transition:     0.25s cubic-bezier(0.4, 0, 0.2, 1);
      --nav-height:     68px;
    }}

    [data-theme="light"] {{
      --bg-base:        #f4f7fc;
      --bg-surface:     #e7eef8;
      --bg-card:        rgba(255, 255, 255, 0.92);
      --bg-glass:       rgba(15, 23, 42, 0.04);
      --bg-glass-hover: rgba(15, 23, 42, 0.08);
      --border-glass:   rgba(15, 23, 42, 0.10);
      --border-glow:    rgba(0, 140, 210, 0.40);

      --text-primary:   #0f172a;
      --text-secondary: #334155;
      --text-muted:     #64748b;

      --map-ns-fill:      #e2e8f0;
      --map-stroke:       rgba(71, 85, 105, 0.50);
      --map-hover-stroke: #0f172a;
      --map-stage-bg:     #f8fafc;
      --tooltip-bg:       rgba(255, 255, 255, 0.96);

      --qq-bg:            #f8fafc;
      --qq-grid:          rgba(100, 116, 139, 0.18);
      --qq-axis:          rgba(71, 85, 105, 0.52);
      --qq-label:         #334155;
      --qq-point:         #1f3a5f;
      --qq-point-stroke:  #ffffff;
      --qq-line:          #d62728;
      --qq-ci-fill:       rgba(76, 120, 168, 0.18);
      --qq-ci-stroke:     #2166ac;

      --shadow-card:    0 8px 30px rgba(15, 23, 42, 0.08);
    }}

    *, *::before, *::after {{ box-sizing: border-box; margin: 0; padding: 0; }}
    html {{ scroll-behavior: smooth; font-size: 16px; }}
    body {{
      font-family: 'Inter', -apple-system, BlinkMacSystemFont, sans-serif;
      background: var(--bg-base);
      color: var(--text-primary);
      line-height: 1.66;
      overflow-x: hidden;
      transition: background-color var(--transition), color var(--transition);
    }}
    body::before {{
      content: "";
      position: fixed;
      inset: 0;
      z-index: -1;
      background:
        radial-gradient(ellipse 60% 45% at 15% 10%, rgba(0, 212, 255, 0.10), transparent 60%),
        radial-gradient(ellipse 50% 40% at 85% 20%, rgba(124, 58, 237, 0.11), transparent 60%);
      pointer-events: none;
    }}

    h1, h2, h3, h4 {{ font-family: 'Outfit', sans-serif; line-height: 1.25; }}
    h2 {{ font-size: clamp(1.35rem, 2.2vw, 1.75rem); margin-bottom: 0.4rem; }}
    h3 {{ font-size: 1.12rem; margin: 1.6rem 0 0.75rem; color: var(--accent-cyan); }}
    p {{
      color: var(--text-secondary);
      margin-bottom: 0.85rem;
      text-align: justify;
      text-justify: inter-word;
      hyphens: auto;
      -webkit-hyphens: auto;
    }}
    code {{
      font-family: 'Fira Code', monospace;
      font-size: 0.86em;
      background: var(--bg-glass);
      border: 1px solid var(--border-glass);
      padding: 0.12rem 0.42rem;
      border-radius: 6px;
      color: var(--accent-cyan);
    }}

    /* Navbar */
    #navbar {{
      position: sticky;
      top: 0;
      z-index: 1000;
      height: var(--nav-height);
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 1rem;
      padding: 0 clamp(1rem, 3vw, 2.5rem);
      background: rgba(10, 14, 26, 0.78);
      backdrop-filter: blur(18px);
      -webkit-backdrop-filter: blur(18px);
      border-bottom: 1px solid var(--border-glass);
    }}
    [data-theme="light"] #navbar {{ background: rgba(255, 255, 255, 0.86); }}
    .nav-brand {{ display: flex; align-items: center; gap: 12px; text-decoration: none; color: var(--text-primary); }}
    .nav-logo-badge {{
      width: 38px; height: 38px; border-radius: 11px;
      background: var(--accent-grad); color: #fff;
      font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 1rem;
      display: grid; place-items: center;
      box-shadow: 0 0 20px rgba(0, 212, 255, 0.25);
    }}
    .nav-title-group {{ display: flex; flex-direction: column; }}
    .nav-title {{ font-family: 'Outfit', sans-serif; font-weight: 700; font-size: 0.98rem; line-height: 1.1; }}
    .nav-subtitle {{ font-size: 0.73rem; color: var(--text-muted); }}
    .nav-actions {{ display: flex; align-items: center; gap: 0.55rem; flex-wrap: wrap; }}
    .nav-btn, .theme-toggle-btn {{
      display: inline-flex; align-items: center; gap: 6px;
      padding: 0.42rem 0.88rem;
      border-radius: var(--radius-pill);
      background: var(--bg-glass);
      border: 1px solid var(--border-glass);
      color: var(--text-primary);
      font-size: 0.82rem; font-weight: 500;
      text-decoration: none; cursor: pointer;
      transition: var(--transition);
    }}
    .nav-btn:hover, .theme-toggle-btn:hover {{
      background: var(--bg-glass-hover);
      border-color: var(--border-glow);
      transform: translateY(-1px);
    }}

    /* Single-column Layout + Hamburger Slide-Over Drawer TOC (zero scroll reflow) */
    .page-shell {{
      max-width: 1180px;
      margin: 1.8rem auto 3.5rem;
      padding: 0 clamp(0.9rem, 2.5vw, 2rem);
    }}
    .hamburger-btn {{
      display: inline-flex;
      align-items: center;
      gap: 0.5rem;
    }}
    .hamburger-icon {{
      width: 16px;
      height: 12px;
      display: inline-flex;
      flex-direction: column;
      justify-content: space-between;
      flex-shrink: 0;
    }}
    .hamburger-icon span {{
      display: block;
      height: 2px;
      width: 100%;
      background: currentColor;
      border-radius: 2px;
      transition: transform 0.22s ease, opacity 0.22s ease;
    }}
    .hamburger-btn.open .hamburger-icon span:nth-child(1) {{
      transform: translateY(5px) rotate(45deg);
    }}
    .hamburger-btn.open .hamburger-icon span:nth-child(2) {{
      opacity: 0;
    }}
    .hamburger-btn.open .hamburger-icon span:nth-child(3) {{
      transform: translateY(-5px) rotate(-45deg);
    }}
    .toc-backdrop {{
      position: fixed;
      inset: var(--nav-height) 0 0 0;
      z-index: 1150;
      background: rgba(5, 8, 16, 0.55);
      backdrop-filter: blur(2px);
      opacity: 0;
      pointer-events: none;
      transition: opacity 0.22s ease;
    }}
    .toc-backdrop.open {{
      opacity: 1;
      pointer-events: auto;
    }}
    .toc-drawer {{
      position: fixed;
      top: var(--nav-height);
      left: 0;
      width: min(315px, 86vw);
      height: calc(100vh - var(--nav-height));
      z-index: 1200;
      background: var(--bg-card);
      border-right: 1px solid var(--border-glass);
      padding: 1.15rem 1rem 2rem;
      backdrop-filter: blur(18px);
      -webkit-backdrop-filter: blur(18px);
      box-shadow: 12px 0 36px rgba(0, 0, 0, 0.45);
      overflow-y: auto;
      transform: translateX(-105%);
      transition: transform 0.25s cubic-bezier(0.4, 0, 0.2, 1);
    }}
    .toc-drawer.open {{
      transform: translateX(0);
    }}
    .toc-head {{
      display: flex;
      justify-content: space-between;
      align-items: center;
      margin-bottom: 0.75rem;
      padding-left: 0.5rem;
    }}
    .toc-title {{
      font-family: 'Outfit', sans-serif;
      font-size: 0.78rem;
      text-transform: uppercase;
      letter-spacing: 0.08em;
      color: var(--text-muted);
      margin-bottom: 0;
    }}
    .toc-list {{ list-style: none; display: flex; flex-direction: column; gap: 3px; }}
    .toc-link {{
      display: block;
      padding: 0.38rem 0.65rem;
      border-radius: 9px;
      font-size: 0.83rem;
      color: var(--text-secondary);
      text-decoration: none;
      border-left: 2px solid transparent;
      transition: var(--transition);
    }}
    .toc-link.sub {{ padding-left: 1.25rem; font-size: 0.79rem; }}
    .toc-link:hover, .toc-link.active {{
      color: var(--accent-cyan);
      background: var(--bg-glass-hover);
      border-left-color: var(--accent-cyan);
      font-weight: 600;
    }}
    .main-col {{ display: flex; flex-direction: column; gap: 1.75rem; min-width: 0; }}
    .glass-card[id], #sim-box, #explorer-box, #lit-social, #lit-spatial {{
      scroll-margin-top: calc(var(--nav-height) + 1rem);
    }}

    /* Cards & Hero */
    .glass-card {{
      background: var(--bg-card);
      border: 1px solid var(--border-glass);
      border-radius: var(--radius-card);
      padding: clamp(1.25rem, 2.5vw, 2rem);
      backdrop-filter: blur(16px);
      box-shadow: var(--shadow-card);
    }}
    .hero-card {{
      background: linear-gradient(140deg, rgba(0, 212, 255, 0.08), rgba(124, 58, 237, 0.09)), var(--bg-card);
      border-color: var(--border-glow);
    }}
    .hero-badge-tag {{
      display: inline-flex; align-items: center; gap: 8px;
      font-size: 0.78rem; font-weight: 600;
      color: var(--accent-cyan);
      background: rgba(0, 212, 255, 0.11);
      border: 1px solid rgba(0, 212, 255, 0.25);
      padding: 0.32rem 0.85rem; border-radius: var(--radius-pill);
      margin-bottom: 1rem;
    }}
    .hero-title {{ font-size: clamp(1.75rem, 3.2vw, 2.5rem); font-weight: 800; margin-bottom: 0.75rem; }}
    .gradient-text {{
      background: var(--accent-grad);
      -webkit-background-clip: text;
      -webkit-text-fill-color: transparent;
      background-clip: text;
    }}
    .hero-tags {{ display: flex; flex-wrap: wrap; gap: 0.45rem; margin-top: 1rem; }}
    .tag {{
      font-size: 0.77rem; padding: 0.25rem 0.7rem; border-radius: var(--radius-pill);
      background: var(--bg-glass); border: 1px solid var(--border-glass); color: var(--text-secondary);
    }}

    /* KPI Grid */
    .kpi-grid {{
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(195px, 1fr));
      gap: 0.95rem;
      margin-top: 1.4rem;
    }}
    .kpi-card {{
      background: var(--bg-glass);
      border: 1px solid var(--border-glass);
      border-radius: 14px;
      padding: 1rem 1.1rem;
      transition: var(--transition);
    }}
    .kpi-card:hover {{ border-color: var(--border-glow); transform: translateY(-2px); }}
    .kpi-label {{ font-size: 0.76rem; text-transform: uppercase; letter-spacing: 0.05em; color: var(--text-muted); }}
    .kpi-val {{ font-family: 'Outfit', sans-serif; font-size: 1.55rem; font-weight: 800; margin: 0.22rem 0; color: var(--text-primary); }}
    .kpi-sub {{ font-size: 0.78rem; color: var(--text-secondary); }}

    /* Section Header */
    .section-header {{ display: flex; align-items: flex-start; gap: 0.95rem; margin-bottom: 1.1rem; border-bottom: 1px solid var(--border-glass); padding-bottom: 0.9rem; }}
    .section-num {{
      font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 1rem;
      padding: 0.35rem 0.75rem; border-radius: 11px;
      background: var(--accent-grad); color: #fff; flex-shrink: 0;
    }}
    .section-sub {{ font-size: 0.85rem; color: var(--text-muted); margin: 0; text-align: left; hyphens: none; -webkit-hyphens: none; }}
    .callout-card {{
      margin-top: 1.35rem;
      padding: 1.15rem 1.25rem;
      border-radius: 14px;
      background: rgba(0, 212, 255, 0.045);
      border: 1px solid rgba(0, 212, 255, 0.22);
    }}
    .callout-card h3 {{ margin-top: 0; }}

    /* Simulator */
    .preset-bar {{ display: flex; flex-wrap: wrap; gap: 0.5rem; margin: 0.75rem 0 1.15rem; }}
    .preset-btn {{
      padding: 0.38rem 0.82rem; border-radius: var(--radius-pill);
      background: var(--bg-glass); border: 1px solid var(--border-glass);
      color: var(--text-secondary); font-size: 0.8rem; cursor: pointer; transition: var(--transition);
    }}
    .preset-btn:hover, .preset-btn.active {{
      background: rgba(0, 212, 255, 0.16);
      border-color: var(--accent-cyan);
      color: var(--text-primary);
      font-weight: 600;
    }}
    .sim-layout {{ display: grid; grid-template-columns: minmax(270px, 1fr) minmax(300px, 1.2fr); gap: 1.4rem; align-items: start; }}
    .slider-item {{ margin-bottom: 0.95rem; }}
    .slider-head {{ display: flex; justify-content: space-between; font-size: 0.84rem; margin-bottom: 0.3rem; }}
    .slider-head strong {{ color: var(--accent-cyan); font-family: 'Fira Code', monospace; }}
    input[type="range"] {{ width: 100%; accent-color: var(--accent-cyan); cursor: pointer; }}
    .sim-cards {{ display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 0.85rem; }}
    .sim-out-card {{
      background: var(--bg-glass); border: 1px solid var(--border-glass);
      border-radius: 14px; padding: 0.95rem 1rem;
    }}
    .sim-out-title {{ font-size: 0.82rem; font-weight: 600; color: var(--text-secondary); margin-bottom: 0.45rem; }}
    .sim-out-row {{ display: flex; justify-content: space-between; align-items: baseline; gap: 0.4rem; }}
    .sim-val {{ font-family: 'Outfit', sans-serif; font-size: 1.45rem; font-weight: 800; color: var(--text-primary); }}
    .sim-delta {{ font-family: 'Fira Code', monospace; font-size: 0.78rem; padding: 0.15rem 0.48rem; border-radius: 999px; }}
    .sim-delta.pos {{ background: rgba(16, 185, 129, 0.16); color: var(--accent-emerald); }}
    .sim-delta.neg {{ background: rgba(239, 68, 68, 0.16); color: var(--accent-danger); }}
    .progress-track {{ height: 7px; border-radius: 999px; background: var(--bg-glass-hover); margin: 0.55rem 0 0.3rem; overflow: hidden; }}
    .progress-fill {{ height: 100%; border-radius: 999px; background: var(--accent-grad); transition: width 0.25s ease; }}
    .sim-sub {{ font-size: 0.76rem; color: var(--text-muted); }}

    /* Explorer controls */
    .filter-bar {{ display: flex; flex-wrap: wrap; gap: 0.7rem; align-items: center; margin: 0.85rem 0 1rem; }}
    .filter-input, .filter-select {{
      background: var(--bg-surface);
      border: 1px solid var(--border-glass);
      color: var(--text-primary);
      padding: 0.48rem 0.82rem;
      border-radius: 10px;
      font-size: 0.85rem;
    }}
    .filter-input {{ flex: 1 1 220px; }}
    .filter-btn {{
      padding: 0.45rem 0.85rem; border-radius: 10px;
      border: 1px solid var(--border-glass); background: var(--bg-glass);
      color: var(--text-secondary); font-size: 0.82rem; cursor: pointer; transition: var(--transition);
    }}
    .filter-btn.active, .filter-btn:hover {{
      background: rgba(0, 212, 255, 0.15); border-color: var(--accent-cyan); color: var(--text-primary); font-weight: 600;
    }}

    /* Tables */
    .table-wrap {{ overflow-x: auto; border-radius: 12px; border: 1px solid var(--border-glass); margin-bottom: 1rem; }}
    .data-table {{ width: 100%; border-collapse: collapse; font-size: 0.84rem; }}
    .data-table th, .data-table td {{ padding: 0.56rem 0.72rem; border-bottom: 1px solid var(--border-glass); text-align: left; white-space: nowrap; }}
    .data-table thead th {{
      background: rgba(255, 255, 255, 0.04);
      font-family: 'Outfit', sans-serif; font-weight: 600; font-size: 0.8rem;
      color: var(--text-primary); text-align: center;
    }}
    .data-table thead th:first-child {{ text-align: left; }}
    .data-table tbody tr:hover {{ background: var(--bg-glass-hover); }}
    .data-table td.num {{
      text-align: right;
      font-family: 'Fira Code', monospace;
      font-size: 0.81rem;
      font-variant-ligatures: none;
      font-feature-settings: "liga" 0, "calt" 0;
    }}
    .data-table td.center {{ text-align: center; }}
    .data-table tr.winner-row {{ background: rgba(0, 212, 255, 0.11); }}
    .data-table tr.summary-row {{ background: rgba(124, 58, 237, 0.09); border-top: 1px solid var(--border-glow); }}
    .spatial-th, .spatial-col {{ background: rgba(0, 212, 255, 0.06); }}
    .sig-star {{
      color: var(--accent-amber);
      font-family: 'Inter', -apple-system, BlinkMacSystemFont, sans-serif;
      font-weight: 700;
      margin-left: 3px;
      letter-spacing: 0.02em;
      font-variant-ligatures: none;
      font-feature-settings: "liga" 0, "calt" 0;
      vertical-align: baseline;
    }}
    .table-note {{ font-size: 0.77rem; color: var(--text-muted); padding: 0.55rem 0.75rem; margin: 0; text-align: left; hyphens: none; -webkit-hyphens: none; }}
    th.sortable {{ cursor: pointer; user-select: none; }}
    th.sortable:hover {{ color: var(--accent-cyan); }}

    /* Badges & LISA Pills */
    .badge {{ display: inline-block; padding: 0.15rem 0.52rem; border-radius: 999px; font-size: 0.74rem; font-weight: 600; }}
    .badge-cyan {{ background: rgba(0, 212, 255, 0.16); color: var(--accent-cyan); }}
    .badge-green {{ background: rgba(16, 185, 129, 0.18); color: var(--accent-emerald); }}
    .badge-amber {{ background: rgba(245, 158, 11, 0.18); color: var(--accent-amber); }}
    .badge-warn {{ background: rgba(239, 68, 68, 0.18); color: var(--accent-danger); }}

    .lisa-col {{ display: flex; flex-direction: column; gap: 0.55rem; }}
    .lisa-strip {{ display: flex; flex-direction: column; gap: 0.42rem; background: var(--bg-glass); border: 1px solid var(--border-glass); border-radius: 12px; padding: 0.65rem 0.8rem; }}
    .lisa-stat {{ font-size: 0.83rem; color: var(--text-secondary); }}
    .lisa-pills {{ display: flex; flex-wrap: wrap; gap: 0.35rem; }}
    .lisa-pill {{ font-size: 0.75rem; font-weight: 600; padding: 0.2rem 0.58rem; border-radius: 999px; }}
    .lisa-pill.hh {{ background: rgba(239, 68, 68, 0.22); color: #fca5a5; border: 1px solid rgba(239, 68, 68, 0.45); }}
    .lisa-pill.ll {{ background: rgba(59, 130, 246, 0.22); color: #93c5fd; border: 1px solid rgba(59, 130, 246, 0.45); }}
    .lisa-pill.lh {{ background: rgba(14, 165, 233, 0.18); color: #7dd3fc; border: 1px solid rgba(14, 165, 233, 0.35); }}
    .lisa-pill.hl {{ background: rgba(244, 114, 182, 0.20); color: #f9a8d4; border: 1px solid rgba(244, 114, 182, 0.35); }}
    .lisa-pill.ns {{ background: var(--bg-glass); color: var(--text-muted); border: 1px solid var(--border-glass); }}
    [data-theme="light"] .lisa-pill.hh {{ color: #b91c1c; }}
    [data-theme="light"] .lisa-pill.ll {{ color: #1d4ed8; }}
    [data-theme="light"] .lisa-pill.lh {{ color: #0369a1; }}
    [data-theme="light"] .lisa-pill.hl {{ color: #be185d; }}

    .meta-pills-row {{ display: flex; flex-wrap: wrap; gap: 0.65rem; margin-bottom: 0.85rem; }}
    .meta-pill {{
      font-size: 0.8rem; padding: 0.32rem 0.78rem; border-radius: 10px;
      background: var(--bg-glass); border: 1px solid var(--border-glass); color: var(--text-secondary);
    }}

    /* Tabs */
    .tab-group {{ margin-top: 0.6rem; }}
    .tab-bar {{ display: flex; flex-wrap: wrap; gap: 0.45rem; margin-bottom: 0.85rem; }}
    .tab-btn {{
      padding: 0.42rem 0.88rem; border-radius: 10px;
      background: var(--bg-glass); border: 1px solid var(--border-glass);
      color: var(--text-secondary); font-size: 0.82rem; font-weight: 500;
      cursor: pointer; transition: var(--transition);
    }}
    .tab-btn:hover, .tab-btn.active {{
      background: rgba(0, 212, 255, 0.16);
      border-color: var(--accent-cyan);
      color: var(--text-primary);
      font-weight: 600;
    }}
    .tab-panel {{ display: none; }}
    .tab-panel.active {{ display: block; }}

    /* Figures & Lightbox */
    .fig-grid-2 {{ display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 1rem; }}
    .fig-card {{
      background: var(--bg-surface);
      border: 1px solid var(--border-glass);
      border-radius: 14px;
      padding: 0.65rem;
      overflow: hidden;
    }}
    .fig-card img {{
      width: 100%; height: auto; display: block;
      border-radius: 9px; cursor: zoom-in;
      transition: transform 0.2s ease;
    }}
    .fig-card img:hover {{ transform: scale(1.01); }}
    .fig-card figcaption {{
      display: flex; justify-content: space-between; align-items: center; gap: 0.5rem;
      font-size: 0.8rem; color: var(--text-secondary); padding: 0.5rem 0.2rem 0.15rem;
    }}
    .zoom-hint {{ font-size: 0.74rem; color: var(--accent-cyan); flex-shrink: 0; }}

    /* Interactive SVG Choropleth Maps & Tooltip */
    .imap-card {{ display: flex; flex-direction: column; gap: 0.42rem; }}
    .imap-sub {{
      font-size: 0.77rem; color: var(--text-secondary); text-align: center;
      padding: 0.1rem 0.25rem 0;
    }}
    .imap-stage {{
      position: relative; width: 100%; aspect-ratio: 800 / 503.2;
      background: var(--map-stage-bg);
      border: 1px solid var(--border-glass);
      border-radius: 9px; overflow: hidden;
    }}
    .imap-stage svg, .iqq-stage svg {{ width: 100%; height: 100%; display: block; }}
    .iqq-stage {{
      position: relative; width: 100%; aspect-ratio: 680 / 440;
      background: var(--qq-bg);
      border: 1px solid var(--border-glass);
      border-radius: 9px; overflow: hidden;
    }}
    #lightbox-map-stage.qq-mode {{ aspect-ratio: 680 / 440; background: var(--qq-bg); }}
    .iqq-dot {{
      fill: var(--qq-point);
      stroke: var(--qq-point-stroke);
      stroke-width: 1;
      cursor: pointer;
      transition: r 0.12s ease, opacity 0.12s ease;
    }}
    .iqq-dot:hover {{ opacity: 1; }}
    .iqq-tick-lbl {{
      fill: var(--qq-label);
      font-family: 'Fira Code', monospace;
      font-size: 11px;
    }}
    .iqq-axis-lbl {{
      fill: var(--qq-label);
      font-family: 'Inter', sans-serif;
      font-size: 12px;
      font-weight: 600;
    }}
    .imap-poly {{
      stroke: var(--map-stroke);
      stroke-width: 0.65;
      vector-effect: non-scaling-stroke;
      cursor: pointer;
      transition: opacity 0.12s ease;
    }}
    .imap-poly:hover {{ opacity: 0.92; }}
    .imap-hover-ring {{
      fill: none;
      stroke: var(--map-hover-stroke);
      stroke-width: 2.3;
      vector-effect: non-scaling-stroke;
      pointer-events: none;
    }}
    .imap-hover-ring.pair {{
      stroke-dasharray: 4 3;
      opacity: 0.85;
    }}
    .imap-legend {{
      display: flex; flex-wrap: wrap; align-items: center; justify-content: center;
      gap: 0.35rem 0.7rem; font-size: 0.73rem; color: var(--text-secondary);
      padding: 0.15rem 0.25rem 0;
    }}
    .leg-item {{ display: inline-flex; align-items: center; gap: 0.3rem; white-space: nowrap; }}
    .leg-dot {{
      width: 10px; height: 10px; border-radius: 3px;
      border: 1px solid var(--map-stroke); flex-shrink: 0;
    }}
    .leg-grad-wrap {{
      display: flex; align-items: center; gap: 0.5rem; width: 100%;
      max-width: 340px; justify-content: center;
    }}
    .leg-grad-bar {{
      flex: 1; height: 9px; border-radius: 999px;
      border: 1px solid var(--border-glass);
    }}
    .leg-grad-lbl {{ font-family: 'Fira Code', monospace; font-size: 0.71rem; color: var(--text-muted); white-space: nowrap; }}
    .map-act-bar {{ display: inline-flex; align-items: center; gap: 0.35rem; flex-shrink: 0; }}
    .map-act-btn {{
      padding: 0.2rem 0.52rem; border-radius: 7px;
      background: var(--bg-glass); border: 1px solid var(--border-glass);
      color: var(--accent-cyan); font-size: 0.72rem; font-weight: 500;
      cursor: pointer; transition: var(--transition);
    }}
    .map-act-btn:hover, .map-act-btn.active {{
      background: rgba(0, 212, 255, 0.16); border-color: var(--accent-cyan); color: var(--text-primary);
    }}

    #map-tooltip {{
      position: fixed; left: 0; top: 0; z-index: 3000;
      pointer-events: none; opacity: 0;
      min-width: 240px; max-width: 320px;
      padding: 0.72rem 0.88rem; border-radius: 13px;
      background: var(--tooltip-bg);
      backdrop-filter: blur(14px); -webkit-backdrop-filter: blur(14px);
      border: 1px solid var(--border-glow);
      box-shadow: 0 14px 36px rgba(0, 0, 0, 0.52);
      color: var(--text-primary); font-size: 0.79rem; line-height: 1.4;
      transition: opacity 0.1s ease;
    }}
    #map-tooltip.visible {{ opacity: 1; }}
    .tt-head {{ border-bottom: 1px solid var(--border-glass); padding-bottom: 0.38rem; margin-bottom: 0.42rem; }}
    .tt-title {{ font-family: 'Outfit', sans-serif; font-weight: 700; font-size: 0.92rem; color: var(--text-primary); }}
    .tt-meta {{ font-size: 0.73rem; color: var(--text-muted); }}
    .tt-main {{ display: flex; flex-direction: column; gap: 0.24rem; margin-bottom: 0.45rem; }}
    .tt-row {{ display: flex; justify-content: space-between; align-items: center; gap: 0.6rem; }}
    .tt-row strong {{ font-family: 'Fira Code', monospace; font-size: 0.78rem; color: var(--text-primary); }}
    .tt-grid {{
      display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 0.25rem 0.65rem;
      border-top: 1px solid var(--border-glass); padding-top: 0.42rem;
      font-size: 0.73rem; color: var(--text-secondary);
    }}
    .tt-kv span {{ color: var(--text-muted); display: block; font-size: 0.68rem; }}
    .tt-kv strong {{ font-family: 'Fira Code', monospace; color: var(--text-primary); font-size: 0.75rem; }}

    #lightbox {{
      position: fixed; inset: 0; z-index: 2000;
      background: rgba(5, 8, 16, 0.92);
      display: none; align-items: center; justify-content: center; flex-direction: column;
      padding: 2rem; backdrop-filter: blur(8px);
    }}
    #lightbox.open {{ display: flex; }}
    #lightbox-img {{ max-width: 94vw; max-height: 84vh; border-radius: 12px; box-shadow: 0 20px 60px rgba(0, 0, 0, 0.75); }}
    #lightbox-map-wrap {{
      display: none; width: min(92vw, 1080px);
      background: var(--bg-card); border: 1px solid var(--border-glow);
      border-radius: 16px; padding: 0.9rem 1.1rem;
      box-shadow: 0 24px 70px rgba(0, 0, 0, 0.78);
    }}
    #lightbox-map-bar {{
      display: flex; justify-content: space-between; align-items: center; gap: 0.75rem;
      margin-bottom: 0.55rem; font-size: 0.82rem; color: var(--text-secondary);
    }}
    #lightbox-map-stage {{ max-height: 70vh; }}
    #lightbox-cap {{ color: #e2e8f0; margin-top: 0.85rem; font-size: 0.92rem; text-align: center; }}
    .lightbox-close {{
      position: absolute; top: 1.25rem; right: 1.5rem;
      background: rgba(255, 255, 255, 0.12); border: 1px solid rgba(255, 255, 255, 0.25);
      color: #fff; width: 40px; height: 40px; border-radius: 50%;
      font-size: 1.25rem; cursor: pointer;
    }}

    /* Cards Grid (Hypotheses / Formulas) */
    .cards-grid-2 {{ display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 1rem; margin: 0.8rem 0; }}
    .mini-card {{
      background: var(--bg-glass); border: 1px solid var(--border-glass);
      border-radius: 14px; padding: 1rem 1.1rem;
    }}
    .mini-card h4 {{ font-size: 0.96rem; margin-bottom: 0.45rem; color: var(--text-primary); }}
    .formula-box {{
      background: var(--bg-surface); border: 1px solid var(--border-glass);
      border-radius: 12px; padding: 0.8rem 1rem; margin: 0.5rem 0; overflow-x: auto;
      font-size: 0.92rem;
    }}

    /* Collapsible tables & Analytical interpretations */
    details.table-fold {{
      background: var(--bg-glass);
      border: 1px solid var(--border-glass);
      border-radius: 12px;
      margin-bottom: 1rem;
      overflow: hidden;
    }}
    details.table-fold summary {{
      padding: 0.72rem 1rem;
      cursor: pointer;
      font-weight: 600;
      font-size: 0.88rem;
      color: var(--accent-cyan);
      list-style: none;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 0.75rem;
    }}
    details.table-fold summary::-webkit-details-marker {{ display: none; }}
    details.table-fold summary::after {{
      content: "▸ Megnyitás";
      font-size: 0.76rem;
      color: var(--text-muted);
      font-weight: 500;
    }}
    details.table-fold[open] summary::after {{ content: "▾ Bezárás"; }}
    details.table-fold .table-fold-body {{ padding: 0.25rem 0.75rem 0.5rem; }}
    details.table-fold .table-wrap {{ margin-bottom: 0.25rem; }}

    .fig-grid-2 + .narrative-box {{ margin-top: 1rem; }}

    /* Overview National Election Bar Charts */
    .ov-toolbar {{
      display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
      gap: 0.65rem; margin-bottom: 0.9rem;
    }}
    .ov-toggle-group {{ display: inline-flex; align-items: center; gap: 0.45rem; }}
    .ov-chart-head {{
      display: flex; justify-content: space-between; align-items: baseline; gap: 0.5rem;
      font-size: 0.82rem; color: var(--text-secondary); padding: 0.15rem 0.25rem 0.45rem;
    }}
    .ov-chart-head strong {{ color: var(--text-primary); font-family: 'Outfit', sans-serif; }}
    .ov-bar-stage svg {{ width: 100%; height: auto; display: block; }}
    .ov-bar-rect {{ cursor: pointer; transition: filter 0.14s ease; }}
    .ov-bar-rect:hover {{ filter: brightness(1.12); }}
    .ov-legend-note {{
      display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between;
      gap: 0.5rem 1rem; font-size: 0.78rem; color: var(--text-muted);
      margin: 0.75rem 0 1rem;
    }}
    .ov-hatch-dot {{
      display: inline-block; width: 12px; height: 12px; border-radius: 3px;
      border: 1.5px dashed #2563eb;
      background: repeating-linear-gradient(45deg, rgba(37, 99, 235, 0.24), rgba(37, 99, 235, 0.24) 3px, rgba(37, 99, 235, 0.62) 3px, rgba(37, 99, 235, 0.62) 5px);
      vertical-align: -2px; margin-right: 4px;
    }}
    .ov-summary-list {{
      margin: 0.25rem 0 0.75rem 1.25rem;
      color: var(--text-secondary);
      display: flex; flex-direction: column; gap: 0.48rem;
    }}
    .ov-summary-list li {{
      text-align: justify; text-justify: inter-word;
      hyphens: auto; -webkit-hyphens: auto;
    }}
    .ov-note {{
      font-size: 0.82rem; color: var(--text-muted);
      border-left: 3px solid var(--border-glow);
      padding: 0.35rem 0.75rem; margin: 0.65rem 0 0;
      text-align: justify; hyphens: auto; -webkit-hyphens: auto;
    }}

    /* Code blocks */
    details.code-fold {{
      background: var(--bg-surface); border: 1px solid var(--border-glass);
      border-radius: 12px; margin-bottom: 0.8rem; overflow: hidden;
    }}
    details.code-fold summary {{
      padding: 0.75rem 1rem; cursor: pointer; font-weight: 600; font-size: 0.88rem;
      color: var(--accent-cyan); background: var(--bg-glass);
    }}
    .code-wrap {{ position: relative; }}
    .copy-btn {{
      position: absolute; top: 0.6rem; right: 0.6rem;
      padding: 0.25rem 0.6rem; border-radius: 7px;
      background: var(--bg-card); border: 1px solid var(--border-glass);
      color: var(--text-secondary); font-size: 0.75rem; cursor: pointer;
    }}
    pre.code-block {{
      padding: 1rem; overflow-x: auto; font-family: 'Fira Code', monospace;
      font-size: 0.78rem; line-height: 1.5; color: var(--text-primary);
    }}

    /* Footer */
    .page-footer {{
      text-align: center;
      padding: 1.8rem 1rem;
      border-top: 1px solid var(--border-glass);
      color: var(--text-secondary);
      font-size: 0.86rem;
    }}
    .page-footer p {{ text-align: center; hyphens: none; -webkit-hyphens: none; }}
    .page-footer a {{ color: var(--accent-cyan); text-decoration: none; }}
    .page-footer a:hover {{ text-decoration: underline; }}

    @media (max-width: 1080px) {{
      .sim-layout {{ grid-template-columns: 1fr; }}
    }}
    @media (max-width: 720px) {{
      .fig-grid-2, .sim-cards, .cards-grid-2 {{ grid-template-columns: 1fr; }}
    }}
  </style>
</head>
<body>

  <!-- LIGHTBOX -->
  <div id="lightbox" onclick="closeLightbox(event)">
    <button class="lightbox-close" onclick="closeLightbox(event)" aria-label="Bezárás">&times;</button>
    <img id="lightbox-img" src="" alt="Nagyított ábra" />
    <div id="lightbox-map-wrap">
      <div id="lightbox-map-bar">
        <span id="lightbox-map-sub"></span>
        <button type="button" class="map-act-btn" id="lightbox-bp-btn" onclick="toggleMapBudapest('lightbox-map-stage', this)">📍 Budapest</button>
      </div>
      <div class="imap-stage" id="lightbox-map-stage"></div>
      <div class="imap-legend" id="lightbox-map-stage-legend"></div>
    </div>
    <div id="lightbox-cap"></div>
  </div>
  <div id="map-tooltip" role="tooltip"></div>

  <!-- NAVBAR -->
  <nav id="navbar">
    <a href="https://kovacsimi.github.io/" class="nav-brand" title="Visszatérés a KovacsImi portfólió főoldalra">
      <div class="nav-logo-badge">IK</div>
      <div class="nav-title-group">
        <span class="nav-title">Imre Kovács</span>
        <span class="nav-subtitle">Data Science Portfolio</span>
      </div>
    </a>
    <div class="nav-actions">
      <button class="nav-btn hamburger-btn" onclick="toggleToc()" id="tocToggleBtn" aria-expanded="false" aria-controls="tocDrawer" title="Tartalomjegyzék megnyitása vagy bezárása">
        <span class="hamburger-icon" aria-hidden="true"><span></span><span></span><span></span></span>
        <span>Tartalomjegyzék</span>
      </button>
      <a href="https://kovacsimi.github.io/" class="nav-btn">🏠 Főoldal</a>
      <a href="https://github.com/KovacsImi/Hungarian-election-2022" target="_blank" rel="noopener noreferrer" class="nav-btn">GitHub Repo</a>
      <button class="theme-toggle-btn" onclick="toggleTheme()" id="themeBtn"><span id="themeIcon">☀️</span> <span id="themeLabel">Világos</span></button>
      <button class="nav-btn" onclick="toggleAllCode()" id="codeToggleBtn">💻 Kódok nyitása</button>
    </div>
  </nav>

  <!-- HAMBURGER DRAWER TOC -->
  <div id="tocBackdrop" class="toc-backdrop" onclick="closeToc()"></div>
  <aside id="tocDrawer" class="toc-drawer" aria-label="Tartalomjegyzék" aria-hidden="true">
    <div class="toc-head">
      <div class="toc-title">Tartalomjegyzék</div>
      <button class="nav-btn" style="padding: 0.2rem 0.55rem; font-size: 0.76rem;" onclick="closeToc()" title="Tartalomjegyzék bezárása">✕</button>
    </div>
    <ul class="toc-list">
      <li><a class="toc-link active" href="#sec-hero" onclick="closeToc()">Áttekintés &amp; KPI-k</a></li>
      <li><a class="toc-link" href="#sec-overview-charts" onclick="closeToc()">2. Országos eredmények (2018 vs. 2022)</a></li>
      <li><a class="toc-link" href="#sec-interactive" onclick="closeToc()">3. Interaktív eszközök</a></li>
      <li><a class="toc-link sub" href="#sim-box" onclick="closeToc()">3.1 Választási szimulátor</a></li>
      <li><a class="toc-link sub" href="#explorer-box" onclick="closeToc()">3.2 197 járás adatfelfedező</a></li>
      <li><a class="toc-link" href="#sec-hypotheses" onclick="closeToc()">4. Kutatási kérdések &amp; hipotézisek</a></li>
      <li><a class="toc-link" href="#sec-literature" onclick="closeToc()">5. Szakirodalmi áttekintés</a></li>
      <li><a class="toc-link sub" href="#lit-social" onclick="closeToc()">5.1 Társadalmi és demográfiai háttér</a></li>
      <li><a class="toc-link sub" href="#lit-spatial" onclick="closeToc()">5.2 Térbeli ökonometriai háttér</a></li>
      <li><a class="toc-link" href="#sec-methodology" onclick="closeToc()">6. Adatok &amp; specifikáció</a></li>
      <li><a class="toc-link" href="#sec-reszvetel" onclick="closeToc()">7.1 Választási részvétel (SEM)</a></li>
      <li><a class="toc-link" href="#sec-fidesz" onclick="closeToc()">7.2 Fidesz–KDNP (SEM)</a></li>
      <li><a class="toc-link" href="#sec-ellenzek" onclick="closeToc()">7.3 Ellenzéki összefogás (SEM)</a></li>
      <li><a class="toc-link" href="#sec-mihazank" onclick="closeToc()">7.4 Mi Hazánk – Jobbik (SAR)</a></li>
      <li><a class="toc-link" href="#sec-synthesis" onclick="closeToc()">8. Szintézis &amp; korlátok</a></li>
      <li><a class="toc-link" href="#sec-appendix" onclick="closeToc()">9. Reprodukálható R-kód</a></li>
    </ul>
  </aside>

  <div class="page-shell" id="pageShell">
    <!-- MAIN COLUMN -->
    <main class="main-col">

      <!-- 1. HERO & KPI -->
      <header id="sec-hero" class="glass-card hero-card">
        <div class="hero-badge-tag">🗺️ Spatial Econometrics Showcase &bull; Járási elemzés (2018 vs. 2022)</div>
        <h1 class="hero-title">
          A választói magatartás <span class="gradient-text">térbeli mintázatai</span> a 2018-as és 2022-es országgyűlési választáson
        </h1>
        <p>
          Magyarország <strong>{queen['n']} járásának</strong> ökonometriai és választásföldrajzi összehasonlító elemzése a Nemzeti Választási Iroda (valasztas.hu) és a KSH/TeIR adatai alapján. A dolgozat az eredeti, egységes 5 exogén változós modellspecifikációt alkalmazza mind a négy politikai dimenzióra (Részvétel, Fidesz–KDNP, Ellenzék, Jobbik vs. Mi Hazánk), az egyszerű lineáris regressziótól a térbeli ökonometriai modelleken át a lokális autokorreláció vizsgálatáig.
        </p>
        <div class="hero-tags">
          <span class="tag">Térbeli ökonometria</span>
          <span class="tag">N = {queen['n']} járás (0 sziget)</span>
          <span class="tag">Queen W ({queen['links']} kapcsolat, átl. {fmt_num_hu(queen['avg'], 2)})</span>
          <span class="tag">Rao's Score tesztek + AIC/BIC</span>
          <span class="tag">Local Moran's I (LISA, α = 0,05)</span>
        </div>

        <div class="kpi-grid">
          <div class="kpi-card">
            <div class="kpi-label">Területi lefedettség</div>
            <div class="kpi-val">{queen['n']} járás</div>
            <div class="kpi-sub">{queen['links']} Queen-él &bull; átl. {fmt_num_hu(queen['avg'], 2)} szomszéd</div>
          </div>
          <div class="kpi-card">
            <div class="kpi-label">Részvétel 2022 (SEM)</div>
            <div class="kpi-val">NK R² = {sg_val(resz, 'Nagelkerke R2', 2)}</div>
            <div class="kpi-sub">λ = {sg_val(resz, 'Lambda', 2)} &bull; LISA I = {fmt_num_hu(resz['lisa22']['moran_i'], 3)}</div>
          </div>
          <div class="kpi-card">
            <div class="kpi-label">Fidesz–KDNP 2022 (SEM)</div>
            <div class="kpi-val">NK R² = {sg_val(fid, 'Nagelkerke R2', 2)}</div>
            <div class="kpi-sub">λ = {sg_val(fid, 'Lambda', 2)} &bull; LISA I = {fmt_num_hu(fid['lisa22']['moran_i'], 3)}</div>
          </div>
          <div class="kpi-card">
            <div class="kpi-label">Ellenzék 2022 (SEM)</div>
            <div class="kpi-val">NK R² = {sg_val(ell, 'Nagelkerke R2', 2)}</div>
            <div class="kpi-sub">λ = {sg_val(ell, 'Lambda', 2)} &bull; 2018 NJ: {sg_val(ell_nj, 'Nagelkerke R2', 0)}</div>
          </div>
          <div class="kpi-card">
            <div class="kpi-label">Mi Hazánk 2022 (SAR)</div>
            <div class="kpi-val">ρ = {sg_val(mhz, 'Rho', 2)}</div>
            <div class="kpi-sub">NK R² = {sg_val(mhz, 'Nagelkerke R2', 2)} &bull; Spillover dominancia</div>
          </div>
        </div>
      </header>

      <!-- 2. ORSZÁGOS EREDMÉNYEK (2018 vs. 2022) -->
      <section id="sec-overview-charts" class="glass-card">
        <div class="section-header">
          <span class="section-num">2</span>
          <div>
            <h2>A 2018-as és 2022-es országgyűlési választások eredményei</h2>
            <p class="section-sub">Országos listás végeredmények a Nemzeti Választási Iroda (valasztas.hu) adatai alapján (levélszavazatokkal együtt)</p>
          </div>
        </div>

        <div class="ov-toolbar">
          <span style="font-size: 0.84rem; color: var(--text-secondary);">Hivatalos listás szavazatarányok és szavazatszámok közös Y-skálán:</span>
          <div class="ov-toggle-group" role="group" aria-label="Mértékegység váltása">
            <button type="button" class="filter-btn active" id="ov-btn-pct" onclick="setOvUnit('pct')">Százalék (%)</button>
            <button type="button" class="filter-btn" id="ov-btn-votes" onclick="setOvUnit('votes')">Szavazatok (ezer fő)</button>
          </div>
        </div>

        <div class="fig-grid-2">
          <div class="fig-card">
            <div class="ov-chart-head">
              <strong>2018. április 8.</strong>
              <span>Részvétel: 69,73%</span>
            </div>
            <div class="ov-bar-stage" id="ov-chart-2018"></div>
          </div>
          <div class="fig-card">
            <div class="ov-chart-head">
              <strong>2022. április 3.</strong>
              <span>Részvétel: 69,59%</span>
            </div>
            <div class="ov-bar-stage" id="ov-chart-2022"></div>
          </div>
        </div>

        <div class="ov-legend-note">
          <span><span class="ov-hatch-dot"></span><strong>Σ Össz. (2018):</strong> Jobbik + MSZP–P + LMP + DK + Momentum összege (46,47%)</span>
          <span id="ov-note-right">Szaggatott vonal: 5%-os küszöb &bull; Közös Y-skála</span>
        </div>

        <div class="narrative-box">
          <p>A Nemzeti Választási Iroda (<code>valasztas.hu</code>) hivatalos, levélszavazatokkal együtt számított országos listás végeredményei és az OTDK-dolgozat összegzése alapján a két országgyűlési választás főbb folyamatai az alábbiak:</p>
          <ul class="ov-summary-list">
            <li><strong>Részvétel és kormánypárti eredmény:</strong> Mindkét évben magas és szinte azonos volt a részvételi arány (<strong>69,73% &rarr; 69,59%</strong>). A <strong>Fidesz–KDNP</strong> támogatottsága 49,27%-ról (2 824 551 szavazat, 133 mandátum) <strong>54,13%-ra</strong> (3 060 706 szavazat, 135 mandátum) emelkedett, így mindkétszer kétharmados parlamenti többséget szerzett.</li>
            <li><strong>Külön induló ellenzék (2018) vs. közös lista (2022):</strong> 2018-ban a 2022-ben közösen induló hat párt (Jobbik, MSZP–Párbeszéd, LMP, DK, Momentum) külön listákon összeadva <strong>46,47%-ot</strong> (2 663 326 szavazat, 63 mandátum) ért el. 2022-ben az <em>Egységben Magyarországért</em> közös lista <strong>34,44%-ot</strong> (1 947 331 szavazat, 57 mandátum) szerzett &mdash; azaz mintegy <strong>716 ezer szavazattal</strong> (&minus;12,03 százalékponttal) és 6 mandátummal maradt el a 2018-as összegtől.</li>
            <li><strong>A Jobbik átalakulása és a Mi Hazánk megjelenése:</strong> 2018-ban a Jobbik 19,06%-kal (1 092 806 szavazat, 26 mandátum) a második legerősebb párt volt. A választást követően pártszakadás történt, megalakult a <strong>Mi Hazánk Mozgalom</strong>, amely 2022-ben önállóan <strong>5,88%-kal</strong> (332 487 szavazat, 6 mandátum) átlépte az 5%-os parlamenti küszöböt.</li>
            <li><strong>Kisebb pártok és nemzetiségi mandátum:</strong> A <strong>Magyar Kétfarkú Kutya Párt (MKKP)</strong> közel megduplázta listás arányát (1,73% / 99 414 szavazat &rarr; 3,27% / 185 052 szavazat), a <strong>MEMO</strong> 1,04%-ot, a <strong>NÉP</strong> 0,70%-ot ért el (mandátum nélkül). A Magyarországi Németek Országos Önkormányzata (<strong>MNOÖ</strong>) mindkét választáson 1 kedvezményes nemzetiségi mandátumot szerzett.</li>
          </ul>
          <p class="ov-note"><strong>Módszertani megjegyzés:</strong> A fenti oszlopdiagramokon az NVI hivatalos, levélszavazatokkal együtt számított országos listás végeredményei láthatók; a további fejezetekben szereplő térbeli regressziós modellek és térképek pedig a 197 magyar járás belföldi listás adatait dolgozzák fel.</p>
        </div>
      </section>

      <!-- 3. INTERAKTÍV MODULOK -->
      <section id="sec-interactive" class="glass-card">
        <div class="section-header">
          <span class="section-num">3</span>
          <div>
            <h2>Interaktív eszközök: Választási Szimulátor &amp; Járási Adatfelfedező</h2>
            <p class="section-sub">Valós járási (N = 197) adatokra és a becsült térbeli modellek együtthatóira épülő interaktív felület</p>
          </div>
        </div>

        <div id="sim-box">
          <h3>3.1 Élő 5-változós választási arány szimulátor (2018 vs. 2022)</h3>
          <p>Állítsd be a járás öt társadalmi-gazdasági mutatóját, vagy válassz egy valós mintajárást a becsült szavazati és részvételi arányok összehasonlításához:</p>
          <div class="preset-bar">{preset_btns}</div>
          <div class="sim-layout">
            <div>
              <div class="slider-item">
                <div class="slider-head"><span>65 év felettiek aránya (%)</span><strong id="lbl-n65">{fmt_num_hu(sb['n65']['def'], 2)}%</strong></div>
                <input type="range" id="sl-n65" min="{sb['n65']['min']}" max="{sb['n65']['max']}" step="{sb['n65']['step']}" value="{sb['n65']['def']}" oninput="updateSimulator()">
              </div>
              <div class="slider-item">
                <div class="slider-head"><span>Felsőfokú végzettségűek aránya (%)</span><strong id="lbl-uni">{fmt_num_hu(sb['uni']['def'], 2)}%</strong></div>
                <input type="range" id="sl-uni" min="{sb['uni']['min']}" max="{sb['uni']['max']}" step="{sb['uni']['step']}" value="{sb['uni']['def']}" oninput="updateSimulator()">
              </div>
              <div class="slider-item">
                <div class="slider-head"><span>Lakónépesség (fő)</span><strong id="lbl-pop">{sb['pop']['def']:,} fő</strong></div>
                <input type="range" id="sl-pop" min="{sb['pop']['min']}" max="{sb['pop']['max']}" step="{sb['pop']['step']}" value="{sb['pop']['def']}" oninput="updateSimulator()">
              </div>
              <div class="slider-item">
                <div class="slider-head"><span>1 főre jutó SZJA-adóalap (ezer Ft/fő)</span><strong id="lbl-szja">{sb['szja']['def']:.0f} eFt</strong></div>
                <input type="range" id="sl-szja" min="{sb['szja']['min']}" max="{sb['szja']['max']}" step="{sb['szja']['step']}" value="{sb['szja']['def']}" oninput="updateSimulator()">
              </div>
              <div class="slider-item">
                <div class="slider-head"><span>Gazdasági szervezetek (db / 1000 fő)</span><strong id="lbl-gzd">{sb['gzd']['def']:.0f} db</strong></div>
                <input type="range" id="sl-gzd" min="{sb['gzd']['min']}" max="{sb['gzd']['max']}" step="{sb['gzd']['step']}" value="{sb['gzd']['def']}" oninput="updateSimulator()">
              </div>
            </div>

            <div>
              <div class="sim-cards">
                <div class="sim-out-card">
                  <div class="sim-out-title">Választási részvétel (SEM)</div>
                  <div class="sim-out-row"><span class="sim-val" id="sim-resz-22">—</span><span class="sim-delta" id="sim-resz-d">—</span></div>
                  <div class="progress-track"><div class="progress-fill" id="bar-resz-22" style="width:0%"></div></div>
                  <div class="sim-sub">2018 SEM becslés: <strong id="sim-resz-18">—</strong></div>
                </div>
                <div class="sim-out-card">
                  <div class="sim-out-title">Fidesz–KDNP (SEM)</div>
                  <div class="sim-out-row"><span class="sim-val" id="sim-fid-22">—</span><span class="sim-delta" id="sim-fid-d">—</span></div>
                  <div class="progress-track"><div class="progress-fill" id="bar-fid-22" style="width:0%"></div></div>
                  <div class="sim-sub">2018 SEM becslés: <strong id="sim-fid-18">—</strong></div>
                </div>
                <div class="sim-out-card">
                  <div class="sim-out-title">Ellenzéki összefogás (SEM)</div>
                  <div class="sim-out-row"><span class="sim-val" id="sim-ell-22">—</span><span class="sim-delta" id="sim-ell-d">—</span></div>
                  <div class="progress-track"><div class="progress-fill" id="bar-ell-22" style="width:0%"></div></div>
                  <div class="sim-sub">2018 teljes pszeudo SEM: <strong id="sim-ell-18">—</strong></div>
                </div>
                <div class="sim-out-card">
                  <div class="sim-out-title">Jobbik (18) → Mi Hazánk (22) (SAR)</div>
                  <div class="sim-out-row"><span class="sim-val" id="sim-mhz-22">—</span><span class="sim-delta" id="sim-mhz-d">—</span></div>
                  <div class="progress-track"><div class="progress-fill" id="bar-mhz-22" style="width:0%"></div></div>
                  <div class="sim-sub">2018 Jobbik egyensúlyi SAR: <strong id="sim-mhz-18">—</strong></div>
                </div>
              </div>
              <p class="table-note" style="padding: 0.65rem 0 0;">Módszertani megjegyzés: a kalkulátor a szocioökonómiai determinisztikus trendet mutatja (<code>SEM</code> esetén \\(X\\hat{{\\beta}}\\) térbeli hibatag nélkül; <code>SAR</code> esetén a homogén térbeli egyensúlyi közelítés \\((\\hat{{\\beta}}_0 + X\\hat{{\\beta}})/(1 - \\hat{{\\rho}})\\)).</p>
            </div>
          </div>
        </div>

        <hr style="border: 0; border-top: 1px solid var(--border-glass); margin: 1.65rem 0;">

        <div id="explorer-box">
          <h3>3.2 Kereshető és rendezhető 197 járásos adatfelfedező</h3>
          <div class="filter-bar">
            <input type="text" id="distSearch" class="filter-input" placeholder="Keresés járásnévre vagy székhelyre (pl. Szeged, Ózd, Budakeszi)..." oninput="renderDistrictTable()">
            <select id="distMegye" class="filter-select" onchange="renderDistrictTable()">
              <option value="">Összes megye (197 járás)</option>
              {megye_opts}
            </select>
            <button class="filter-btn active" onclick="setExplorerTopic('fid', this)">Fidesz–KDNP</button>
            <button class="filter-btn" onclick="setExplorerTopic('resz', this)">Részvétel</button>
            <button class="filter-btn" onclick="setExplorerTopic('ell', this)">Ellenzék</button>
            <button class="filter-btn" onclick="setExplorerTopic('mhz', this)">Mi Hazánk–Jobbik</button>
            <button class="filter-btn" id="showAllBtn" onclick="toggleShowAll()">Mind a 197 sor</button>
          </div>
          <div class="table-wrap">
            <table class="data-table">
              <thead>
                <tr>
                  <th class="sortable" onclick="sortExplorer('jaras')">Járás</th>
                  <th class="sortable" onclick="sortExplorer('megye')">Megye</th>
                  <th class="sortable" onclick="sortExplorer('v18')">2018 (%)</th>
                  <th class="sortable" onclick="sortExplorer('v22')">2022 (%)</th>
                  <th class="sortable" onclick="sortExplorer('delta')">Δ (%p)</th>
                  <th class="sortable" onclick="sortExplorer('n65')">65+ (%)</th>
                  <th class="sortable" onclick="sortExplorer('uni')">Diplomás (%)</th>
                  <th class="sortable" onclick="sortExplorer('szja')">SZJA (eFt)</th>
                  <th class="sortable" onclick="sortExplorer('gzd')">Gazd. sz.</th>
                  <th class="sortable" onclick="sortExplorer('cl22')">2022 LISA</th>
                </tr>
              </thead>
              <tbody id="distTableBody"></tbody>
            </table>
          </div>
          <p class="table-note" id="distTableCount" style="padding: 0.2rem 0 0;"></p>
        </div>
      </section>

      <!-- 4. KUTATÁSI KÉRDÉSEK ÉS HIPOTÉZISEK -->
      <section id="sec-hypotheses" class="glass-card">
        <div class="section-header">
          <span class="section-num">4</span>
          <div>
            <h2>Vezetői összefoglaló, kutatási kérdések és hipotézisek</h2>
            <p class="section-sub">Az OTDK dolgozat elméleti feltevései összevetve az újrafuttatott modellekkel</p>
          </div>
        </div>
        <p>A kutatás három fő kérdésre keresi a választ: (1) mely társadalmi-gazdasági törésvonalak mentén tagolódik az egyes pártok és a részvétel területi támogatottsága; (2) milyen objektív kistérségi mutatókkal ragadható meg ez a térbeli mintázat; valamint (3) melyik a legerősebb törésvonal a pártszimpátia hátterében 2018 és 2022 között. Mindkét választáson az <strong>1 főre jutó SZJA-adóalap</strong> és a vele összefüggő gazdasági-képzettségi tengely bizonyult a legmeghatározóbbnak.</p>
        <div class="cards-grid-2">
          <div class="mini-card">
            <h4>H1 – Választási részvétel <span class="badge badge-green">Igazolódott</span></h4>
            <p>A részvétel magasabb a gazdaságilag fejlettebb térségekben: az SZJA/fő (\\(\\beta = +0{{,}}54 \\to +0{{,}}53\\)), a felsőfokú végzettségűek és a gazdasági szervezetek sűrűsége is szignifikánsan növeli, kiegészülve a 65+ korosztály aktivitásával.</p>
          </div>
          <div class="mini-card">
            <h4>H2 – Fidesz–KDNP támogatottság <span class="badge badge-green">Igazolódott</span></h4>
            <p>A Fidesz–KDNP nagyobb arányban nyert a kisebb népességű, alacsonyabb jövedelmű és alacsonyabb diplomás-arányú járásokban; 2022-ben az SZJA/fő negatív hatása tovább nőtt (\\(\\beta = -0{{,}}36 \\to -0{{,}}51\\)).</p>
          </div>
          <div class="mini-card">
            <h4>H3 – Ellenzéki összefogás <span class="badge badge-green">Igazolódott</span></h4>
            <p>Az összefogott ellenzék a népesebb, magasabb jövedelmű járásokban (2022-ben szignifikánsan magasabb diplomás aránnyal is: \\(\\beta = +0{{,}}11^{{*}}\\)) szerepelt erősebben, különösen Budapesten és az egyetemi központokban.</p>
          </div>
          <div class="mini-card">
            <h4>H4 – Jobbik (2018) / Mi Hazánk (2022) <span class="badge badge-amber">Részben igazolódott</span></h4>
            <p>A 2018-as Jobbik erősebb volt a kevésbé aktív és alacsonyabb jövedelmű járásokban. A 2022-es Mi Hazánk <code>SAR</code> modelljében a gazdasági szervezetek sűrűsége szignifikánsan negatív (totál \\(\\beta = -0{{,}}58^{{**}}\\)), ám a felsőfokú végzettség és az SZJA/fő önálló hatása már nem szignifikáns.</p>
          </div>
        </div>
      </section>

      <!-- 5. SZAKIRODALMI ÁTTEKINTÉS -->
      <section id="sec-literature" class="glass-card">
        <div class="section-header">
          <span class="section-num">5</span>
          <div>
            <h2>Szakirodalmi áttekintés</h2>
            <p class="section-sub">A választói magatartás társadalomelméleti alapjai és a térbeli ökonometriai modellezés háttere (az OTDK dolgozat 2.1–2.7. fejezetei alapján)</p>
          </div>
        </div>

        <div id="lit-social">
          <h3>5.1 Társadalmi törésvonalak, társas befolyásolás és demográfiai folyamatok</h3>
          <p>A választói magatartás társadalmi beágyazottságának értelmezése a klasszikus szociológia két alappilléréhez, Karl Marx és Max Weber osztály- és rendelméletéhez nyúlik vissza. Marx 19. századi, az ipari forradalom viszonyaira épülő osztálymodelljében a társadalmi helyzetet kizárólag a termelőeszközökhöz fűződő tulajdoni viszony határozza meg: a földtulajdonosok, a tőkések és a munkásosztály közötti gazdasági érdekellentét – az értéktöbblet lefölözése és az osztályharc – képezi minden egyéb megosztottság alapzatát (Farkas 2013), míg a politikai pártok szerepével Marx csak mellékesen foglalkozott (von Beyme 1985). Ezzel szemben Max Weber (1967) többdimenziós társadalomképéből indult ki. Noha az osztályhelyzetet nála is a piaci pozíció és a gazdasági javakhoz való hozzáférés jelöli ki, mellette megjelenik a rendi helyzet: a közös társadalmi megbecsültség, sajátos életvitel és privilégiumok által formált közösség (Farkas 2013). Míg az osztályoktól szervezett társulások nélkül legfeljebb egynemű tömegcselekvés várható, addig a rendek valódi közösségi cselekvésre képesek. Weber a pártokat már önálló szereplőként, a hatalom szférájában helyezte el, amelyek anyagi vagy eszmei programok mentén – illetve magáért a hatalomért és megbecsülésért – szervezve alakítják a közösségi cselekvést (Weber 1967).</p>
          <p>A modern politológia töréselméletének kiindulópontja Lipset és Rokkan (1967) történeti-szociológiai modellje, amely négy nagy történelmi konfliktust különít el: a nemzeti forradalmakhoz kötődő többségi–kisebbségi (etnikai–kulturális) és állam–egyház szembenállást, valamint az ipari forradalomból fakadó mezőgazdasági–ipari (ma város–vidék) és munkás–tőkés ellentétet. Ezek a törésvonalak önmagukban látens társadalmi különbségek, amelyeket a pártok megfogalmazva, tematizálva és felerősítve fordítanak le választói tömbökre (Róna 2008). A kortárs attitűdkutatások megerősítik, hogy amikor a szavazópolgároknak sokrétű véleményüket egyetlen voksban kell szintetizálniuk, a pártokat élesen elválasztó, polarizáló ügyek – így a vallás, a nacionalizmus vagy a bevándorlás – válnak meghatározóvá (Orriols–Balcells 2012). Több választási cikluson átívelő vizsgálatok ugyanakkor rámutatnak arra is, hogy a választói bázisok területi eloszlása dinamikusan átrendeződhet: egy hanyatló baloldali párt korábbi fellegváraiban is képesek jelentős sikereket elérni új, jobboldali populista szereplők (Lysek–Pánek 2021).</p>
          <p>A térbeli közelség hatásmechanizmusait Cho és Rudolph (2008) négy fő csatornára bontotta: (1) az önkiválasztási folyamat szerint a hasonló társadalmi státuszú és világnézetű egyének spontán vagy szándékos gazdasági szegregáció révén homogén lakókörnyezetekbe tömörülnek; (2) a célzott elitmobilizáció meghatározott rétegeket ösztönöz kampányokkal vagy kedvezményekkel; (3) a társas interakciók elmélete a mikroszintű személyes kapcsolatok véleményformáló erejét és a lakóhely gazdasági-etnikai makrokörnyezetét emeli ki; végül (4) az alkalmi megfigyelés (<em>casual observation</em>) a szomszédságban történő, sokszor nem tudatos, verbális vagy nonverbális érintkezéseken keresztül érvényesül. A pártpreferencia lokális szűrőit tovább árnyalja Burbank (1997) személyes kontextus- és percepció-hipotézise: a választók a közvetlen környezetükből érkező információk fényében és saját lokális gazdasági élményeiket általánosítva ítélik meg az országos helyzetet. E klasszikus elméletek jelentőségét az is növeli, hogy még a 2010 utáni online közösségi platformok térnyerése előtt születtek.</p>
          <p>Az empirikus választási szakirodalom a részvételi hajlandóság és a pártpreferencia legfontosabb meghatározói között a településszerkezetet (Scala–Johnson 2017; Vécsei 2011), a munkanélküliséget és településnagyságot (Bálint–Bozsonyi 2011), a civil társadalmi tőkét (Kmetty–Tóth 2011; Németh 2013), az iskolázottságot és egészségi állapotot (Lijphart 1997; Hansford–Gomez 2010), továbbá a kompetitív politikai versenyt (Cox 1999) emeli ki. A választókerületek súlyát és összetételét eközben tartós népességmozgás alakítja (Kury 2018): Magyarországon az északkeleti régiókból a Budapest–Bécs tengely (Közép-Magyarország, Közép- és Nyugat-Dunántúl) felé irányuló kelet–nyugati elvándorlás, a kisfalvakból a városokba költözés, valamint Budapestből a Pest megyei agglomerációba tartó szuburbanizáció formálja a választói szerkezetet (KSH 2022). Nemzetközi példák is mutatják, hogy a merev város–vidék ellentét helyett inkább egy város–agglomeráció–vidék kontinuum érvényesül (Scala–Johnson 2017), ahol a tercier gazdaságra épülő ún. <em>recreational counties</em> térségekben nem pusztán a földrajzi hely, hanem maga az életstílus formálja a liberálisabb vagy konzervatívabb politikai orientációt (Scala–Johnson–Rogers 2015).</p>
        </div>

        <hr style="border: 0; border-top: 1px solid var(--border-glass); margin: 1.5rem 0;">

        <div id="lit-spatial">
          <h3>5.2 A térbeli ökonometriai becslés és a térbeli modellek elméleti háttere</h3>
          <p>A társadalom- és közgazdaságtudományban a változók puszta együttjárását mérő Pearson-féle korrelációval szemben a lineáris regresszió (\\(Y = \\beta_0 + \\beta_1 X + \\varepsilon\\)) már aszimmetrikus oksági irányt tételez fel egy magyarázott és egy vagy több magyarázó változó között. A modellparamétereket leggyakrabban a legkisebb négyzetes hiba (OLS) módszerével becsüljük, amely az \\(\\varepsilon\\) hibatagok négyzetösszegét minimalizálja; az illeszkedés jóságát az \\(R^2\\), illetve a felesleges magyarázó változók bevonását büntető korrigált \\(R^2\\) mutatja (Bálint 2010). A klasszikus OLS-becslés érvényességéhez azonban szigorú feltételeknek kell teljesülniük: a hibatagok feltételes várható értéke nulla, varianciájuk állandó (homoszkedaszticitás), a hibatagok egymással korrelálatlanok, és többváltozós esetben kizárt a magyarázó változók közötti teljes vagy közel teljes multikollinearitás (Bálint 2010). Térbeli adatoknál azonban a megfigyelések függetlensége rendszerint sérül, mivel a magas és alacsony értékek homogén térbeli rezsimekbe csoportosulnak. Emiatt a térbeli ökonometriában a független és függő változók helyett <strong>exogén</strong> és <strong>endogén</strong> változókról beszélünk, jelezve, hogy egy adott területi egység kimenetelére a szomszédos térelemek exogén jellemzői és endogén értékei egyaránt visszahatnak (Golgher–Voss 2016).</p>
          <p>A térbeli modellezés első lépése a kapcsolati struktúra rögzítése egy területi súlymátrix (\\(W\\)) segítségével, amely távolsági rádiuszon (Bozsonyi–Tóth 2014) vagy poligonok érintkezésén alapulhat. A szimmetrikus bináris megközelítésben az egymással közös határszakasszal rendelkező térelemeket a <em>rook</em> (bástya), az egyetlen ponton érintkezőket a <em>bishop</em> (futó), míg a kettőt egyesítő, leggyakrabban alkalmazott szabályt a <em>queen</em> (királynő) szomszédsági mátrix képezi le (Anselin 1992). A teljes hálózat globális térbeli autokorrelációját a Moran's I statisztika méri, amely elvben \\(-1\\) (sakktáblaszerű tökéletes keveredés) és \\(+1\\) (zárt klasztereződés) között mozog, míg a \\(0\\) közeli érték térbeli mintázat hiányára és az OLS elegendőségére utal (Anselin 1992; Bálint 2010). Mivel a globális mutató nem tárja fel az egyes térségek egyedi helyzetét, a lokális szerkezet azonosítására a lokális Moran's I (LISA) mutatót alkalmazzuk (Anselin 1995; Waller–Gotway 2004). A LISA szignifikanciatesztje öt elkülönülő kategóriát azonosít: nem szignifikáns térelemek (fehér), magas értékű szomszédos tömbök (High-High, sötétpiros), alacsony értékű tömbök (Low-Low, sötétkék), valamint a környezetüktől elütő alacsony–magas (Low-High, világoskék) és magas–alacsony (High-Low, rózsaszín) kiugrók (Bálint 2010).</p>
          <p>Amennyiben a diagnosztikai próbák térbeli dependenciát jeleznek, a térbeli hatás csatornájától függően öt fő regressziós modell közül választhatunk. A <strong>Spatially Lagged X (SLX)</strong> modell (\\(y = X\\beta + WX\\theta + \\varepsilon\\)) a szomszédos egységek exogén változóit építi be a \\(\\theta\\) paraméterrel; ez <strong>lokális spillovert</strong> ragad meg, hiszen a hatás a távolabbi, nem szomszédos egységek felé gyorsan lecseng (Golgher–Voss 2016). A <strong>Spatial Autoregressive (SAR)</strong> modell (\\(y = \\rho Wy + X\\beta + \\varepsilon\\)) ezzel szemben a szomszédok endogén értékeit késlelteti a \\(\\rho\\) autoregresszív együtthatóval, ami <strong>globális spillovert</strong> eredményez: egyetlen járás változása a szomszédsági láncon át, csökkenő erővel az egész térbeli struktúrán végighullámzik (Bálint 2010). A <strong>Spatial Error Model (SEM)</strong> (\\(y = X\\beta + u\\), ahol \\(u = \\lambda Wu + \\varepsilon\\)) a hibatagokban megbúvó térbeli autokorrelációt kezeli a \\(\\lambda\\) paraméter révén, megtisztítva az exogén \\(\\beta\\) együtthatókat a nem mért térbeli hatásoktól (Bálint 2010). Végül a két kombinált Durbin-specifikáció egyszerre több csatornán ragadja meg a térbeli kölcsönhatást: a <strong>Spatial Durbin Error Model (SDEM)</strong> az SLX és a SEM kombinációjaként párhuzamosan kezeli a lokális spillovert és a reziduumok korreláltságát, míg a <strong>Spatial Durbin Model (SDM)</strong> (\\(y = \\rho Wy + X\\beta + WX\\theta + \\varepsilon\\)) az SLX és a SAR ötvözésével a lokális és a globális átgyűrűzést is egyidejűleg modellezi (Golgher–Voss 2016).</p>
        </div>
      </section>

      <!-- 6. ADATARCHITEKTÚRA, LEÍRÓ STATISZTIKÁK ÉS SPECIFIKÁCIÓ -->
      <section id="sec-methodology" class="glass-card">
        <div class="section-header">
          <span class="section-num">6</span>
          <div>
            <h2>Adatarchitektúra, leíró statisztikák és modellspecifikáció</h2>
            <p class="section-sub">A 197 járás adatforrásai, leíró statisztikái, a Queen W súlymátrix és a modellválasztási keret</p>
          </div>
        </div>
        <p>A tisztán területi aggregált adatok vizsgálatánál az OTDK dolgozatban a települési szint (N = 3 177, sérülő reziduum-normalitás az aprófalvas szórás miatt) elvetésre került a fő elemzésben, és a <strong>197 magyar járásra</strong> épült robusztus, egységes 5-változós specifikáció.</p>

        <h3>Adatok leíró statisztikái (N = 197 járás, 2018 vs. 2022)</h3>
        <div class="table-wrap">
          <table class="data-table">
            <thead>
              <tr>
                <th rowspan="2" style="vertical-align: middle;">Változó</th>
                <th rowspan="2" style="vertical-align: middle;">Szerep</th>
                <th colspan="3">2018 (Járási adatbázis)</th>
                <th colspan="3">2022 (Járási adatbázis)</th>
              </tr>
              <tr>
                <th>Átlag</th><th>Szórás</th><th>Min–Max</th>
                <th>Átlag</th><th>Szórás</th><th>Min–Max</th>
              </tr>
            </thead>
            <tbody>{''.join(desc_rows_html)}</tbody>
          </table>
        </div>

        <h3>Térbeli modellek és ökonometriai specifikáció</h3>
        <p>A szomszédsági struktúrát sorstandardizált <strong>Queen típusú folytonossági súlymátrix</strong> (\\(W\\)) rögzíti (197 régió, 1 080 nem zéró kapcsolat, átlagosan 5,48 szomszéd, 0 sziget). A modellezési folyamat minden témánál az <code>OLS</code> alapbecslésből indul, ellenőrzi a multikollinearitást (<code>VIF</code>, <code>KMO</code>, Condition Index), majd a Rao-féle score (LM) térbeli dependencia tesztek és az egyszerű lineáris regresszió és a térbeli modellcsalád <code>AIC/BIC</code> értékei alapján választja ki az optimális modellt:</p>
        <div class="cards-grid-2">
          <div class="formula-box">
            <strong>SAR (Spatial Autoregressive / Lag):</strong>
            $$y = \\rho W y + X\\beta + \\varepsilon, \\quad \\varepsilon \\sim \\mathcal{{N}}(0, \\sigma^2 I)$$
          </div>
          <div class="formula-box">
            <strong>SEM (Spatial Error Model):</strong>
            $$y = X\\beta + u, \\quad u = \\lambda W u + \\varepsilon$$
          </div>
          <div class="formula-box">
            <strong>SLX &amp; SDM (Durbin modellek):</strong>
            $$y = \\rho W y + X\\beta + W X\\theta + \\varepsilon \\quad (\\text{{SLX: }}\\rho = 0)$$
          </div>
          <div class="formula-box">
            <strong>Globális és Lokális Moran's I (LISA):</strong>
            $$I_i = \\frac{{z_i \\sum_j w_{{ij}} z_j}}{{\\frac{{1}}{{N}} \\sum_k z_k^2}}, \\quad z_i = x_i - \\bar{{x}}$$
          </div>
        </div>
      </section>

      <!-- 6. EMPIRIKUS EREDMÉNYEK (4 TÉMA) -->
      {sec_51}
      {sec_52}
      {sec_53}
      {sec_54}

      <!-- 8. ÖSSZEHASONLÍTÓ SZINTÉZIS ÉS KORLÁTOK -->
      <section id="sec-synthesis" class="glass-card">
        <div class="section-header">
          <span class="section-num">8</span>
          <div>
            <h2>Összehasonlító szintézis, kutatási korlátok és további irányok</h2>
            <p class="section-sub">A négy politikai dimenzió standardizált hatásainak összevetése (2018 vs. 2022)</p>
          </div>
        </div>
        <div class="table-wrap">
          <table class="data-table">
            <thead>
              <tr>
                <th rowspan="2" style="vertical-align: middle;">Exogén változó (Std β)</th>
                <th colspan="2">Részvétel (SEM)</th>
                <th colspan="2">Fidesz–KDNP (SEM)</th>
                <th colspan="2">Ellenzék (SEM)</th>
                <th colspan="2">Jobbik / Mi Hazánk (SAR)</th>
              </tr>
              <tr>
                <th>2018</th><th>2022</th>
                <th>2018</th><th>2022</th>
                <th>2018</th><th>2022</th>
                <th>2018</th><th>2022</th>
              </tr>
            </thead>
            <tbody>{''.join(synth_rows)}</tbody>
          </table>
        </div>
        <p><strong>Fő szintézis:</strong> 2018 és 2022 között az egy főre jutó SZJA-adóalap és a diplomás-arány mentén húzódó törésvonal tovább élesedett a két nagy politikai tömb (Fidesz vs. Ellenzék) között, ami a <code>Nagelkerke R²</code> értékek 0,68–0,70-ről <strong>0,82</strong>-re való emelkedésében is tükröződik. A <code>SEM</code> dominanciája a részvétel, a Fidesz és az ellenzék esetén azt jelzi, hogy a modellben nem mért regionális/kulturális háttértényezők is térben klasztereződnek, míg a <strong>Mi Hazánk – Jobbik</strong> tengelyen a <code>SAR</code> modell közvetlen szomszédsági továbbgyűrűzést (<code>ρ = 0,68 → 0,72</code>) tár fel.</p>
        <p><strong>Korlátok és továbbfejlesztés:</strong> Aggregált területi adatoknál figyelni kell az ökológiai tévedés és a módosítható területi egységek problémájának (<em>MAUP</em>) kockázatára. További kutatási lehetőség a többkategóriás város–agglomeráció–vidék kontinuum bevonása, a választások közötti nettó elmozdulás (Δ) közvetlen modellezése, valamint hosszabb idősoros összevetés (1998–2022).</p>
      </section>

      <!-- 9. REPRODUKÁLHATÓSÁGI FÜGGELÉK -->
      <section id="sec-appendix" class="glass-card">
        <div class="section-header">
          <span class="section-num">9</span>
          <div>
            <h2>Reprodukálhatósági függelék és modernizált R-kód</h2>
            <p class="section-sub">A 2022-es <code>rgdal</code> / <code>lm.LMtests</code> kód modernizált <code>sf</code> + <code>spdep::lm.RStests</code> + <code>spatialreg</code> architektúrája</p>
          </div>
        </div>
        <details class="code-fold">
          <summary>📄 1. Fő pipeline vezérlő (codes/Fidesz/Jaras/run_fidesz_jaras_pipeline.R)</summary>
          <div class="code-wrap">
            <button class="copy-btn" onclick="copyCode(this)">📋 Másolás</button>
            <pre class="code-block"><code>{html.escape(data['r_snippets']['workflow'])}</code></pre>
          </div>
        </details>
        <details class="code-fold">
          <summary>📄 2. Térbeli súlymátrix és regressziós modell-család (codes/utils/00_spatial_helpers.R részlet)</summary>
          <div class="code-wrap">
            <button class="copy-btn" onclick="copyCode(this)">📋 Másolás</button>
            <pre class="code-block"><code>{html.escape(data['r_snippets']['helpers'])}</code></pre>
          </div>
        </details>
        <details class="code-fold">
          <summary>📄 3. Local Moran's I (LISA) számítás 9 999 permutációval (codes/utils/01_lisa_mapping.R részlet)</summary>
          <div class="code-wrap">
            <button class="copy-btn" onclick="copyCode(this)">📋 Másolás</button>
            <pre class="code-block"><code>{html.escape(data['r_snippets']['lisa'])}</code></pre>
          </div>
        </details>
        <details class="code-fold">
          <summary>📄 4. SAR spillover impacts() számítás és export (codes/utils/02_reporting_tables.R részlet)</summary>
          <div class="code-wrap">
            <button class="copy-btn" onclick="copyCode(this)">📋 Másolás</button>
            <pre class="code-block"><code>{html.escape(data['r_snippets']['impacts'])}</code></pre>
          </div>
        </details>
      </section>

      <footer class="page-footer">
        <p style="margin-bottom: 6px;">
          <strong>Választói Magatartás Térbeli Mintázatai (2018–2022)</strong> &bull; Készítette: <strong>Kovács Imre</strong>
        </p>
        <p style="margin-bottom: 8px;">
          🏠 <a href="https://kovacsimi.github.io/" target="_blank" rel="noopener noreferrer">kovacsimi.github.io</a> &bull;
          📂 <a href="https://github.com/KovacsImi/Hungarian-election-2022" target="_blank" rel="noopener noreferrer">github.com/KovacsImi/Hungarian-election-2022</a>
        </p>
        <p style="font-size: 0.78rem; color: var(--text-muted);">
          Önálló HTML report a fix 5 változós járási (N = 197) térbeli regressziós eredményekből.
        </p>
      </footer>

    </main>
  </div>

  <script>
    const REPORT_DATA = {js_data_json};

    // --- Tartalomjegyzék (Hamburger fiók-menü, görgetés eltolódás nélkül) ---
    function openToc() {{
      const drawer = document.getElementById('tocDrawer');
      const bd = document.getElementById('tocBackdrop');
      const btn = document.getElementById('tocToggleBtn');
      if (drawer) {{ drawer.classList.add('open'); drawer.setAttribute('aria-hidden', 'false'); }}
      if (bd) bd.classList.add('open');
      if (btn) {{ btn.classList.add('open'); btn.setAttribute('aria-expanded', 'true'); }}
    }}
    function closeToc() {{
      const drawer = document.getElementById('tocDrawer');
      const bd = document.getElementById('tocBackdrop');
      const btn = document.getElementById('tocToggleBtn');
      if (drawer) {{ drawer.classList.remove('open'); drawer.setAttribute('aria-hidden', 'true'); }}
      if (bd) bd.classList.remove('open');
      if (btn) {{ btn.classList.remove('open'); btn.setAttribute('aria-expanded', 'false'); }}
    }}
    function toggleToc() {{
      const drawer = document.getElementById('tocDrawer');
      if (drawer && drawer.classList.contains('open')) closeToc();
      else openToc();
    }}

    // --- Témaváltás ---
    function toggleTheme() {{
      const root = document.documentElement;
      const cur = root.getAttribute('data-theme') || 'dark';
      const nxt = cur === 'dark' ? 'light' : 'dark';
      root.setAttribute('data-theme', nxt);
      document.getElementById('themeIcon').textContent = nxt === 'dark' ? '☀️' : '🌙';
      document.getElementById('themeLabel').textContent = nxt === 'dark' ? 'Világos' : 'Sötét';
    }}

    // --- Kódblokkok nyitása/zárása és másolás ---
    let allCodeOpen = false;
    function toggleAllCode() {{
      allCodeOpen = !allCodeOpen;
      document.querySelectorAll('details.code-fold').forEach(d => {{ d.open = allCodeOpen; }});
      document.getElementById('codeToggleBtn').textContent = allCodeOpen ? '💻 Kódok zárása' : '💻 Kódok nyitása';
    }}
    function copyCode(btn) {{
      const code = btn.nextElementSibling ? btn.nextElementSibling.innerText : '';
      navigator.clipboard.writeText(code).then(() => {{
        const orig = btn.textContent;
        btn.textContent = '✅ Másolva!';
        setTimeout(() => {{ btn.textContent = orig; }}, 1800);
      }});
    }}

    // --- Lightbox (Kép & Interaktív térkép) ---
    function openLightbox(imgId, caption) {{
      const img = document.getElementById(imgId);
      if (!img) return;
      document.getElementById('lightbox-map-wrap').style.display = 'none';
      document.getElementById('lightbox-map-stage').innerHTML = '';
      const lbImg = document.getElementById('lightbox-img');
      lbImg.style.display = 'block';
      lbImg.src = img.src;
      document.getElementById('lightbox-cap').textContent = caption || img.alt || '';
      document.getElementById('lightbox').classList.add('open');
    }}
    function openMapLightbox(mapId) {{
      const srcEl = document.getElementById(mapId);
      if (!srcEl) return;
      document.getElementById('lightbox-img').style.display = 'none';
      const wrap = document.getElementById('lightbox-map-wrap');
      wrap.style.display = 'block';
      const stage = document.getElementById('lightbox-map-stage');
      stage.classList.remove('qq-mode');
      const bpBtn = document.getElementById('lightbox-bp-btn');
      bpBtn.style.display = 'inline-flex';
      const cfg = {{
        mode: srcEl.dataset.mode,
        topic: srcEl.dataset.topic,
        year: srcEl.dataset.year,
        title: srcEl.dataset.title || '',
        subtitle: srcEl.dataset.subtitle || '',
        pair: ''
      }};
      renderInteractiveMap(stage, cfg);
      const isBp = srcEl.dataset.bpZoom === '1';
      stage.dataset.bpZoom = isBp ? '1' : '0';
      const svg = stage.querySelector('svg');
      if (svg) svg.setAttribute('viewBox', isBp ? REPORT_DATA.mapGeom.bpViewBox : REPORT_DATA.mapGeom.viewBox);
      bpBtn.classList.toggle('active', isBp);
      bpBtn.textContent = isBp ? '🇭🇺 Ország' : '📍 Budapest';
      document.getElementById('lightbox-map-sub').textContent = cfg.subtitle || 'Vigye az egeret bármelyik járás fölé a részletekért!';
      document.getElementById('lightbox-cap').textContent = cfg.title;
      document.getElementById('lightbox').classList.add('open');
    }}
    function openQqLightbox(qqId) {{
      const srcEl = document.getElementById(qqId);
      if (!srcEl) return;
      document.getElementById('lightbox-img').style.display = 'none';
      const wrap = document.getElementById('lightbox-map-wrap');
      wrap.style.display = 'block';
      const stage = document.getElementById('lightbox-map-stage');
      stage.classList.add('qq-mode');
      document.getElementById('lightbox-bp-btn').style.display = 'none';
      const keyYr = srcEl.dataset.qqKey;
      renderInteractiveQq(stage, keyYr);
      const legEl = document.getElementById('lightbox-map-stage-legend');
      if (legEl) {{
        legEl.innerHTML = `
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-point);border-radius:50%;"></span>Adatpontok</span>
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-line);height:3px;"></span>Elméleti egyenes</span>
          <span class="leg-item"><span class="leg-dot" style="background:var(--qq-ci-fill);border-color:var(--qq-ci-stroke);"></span>95% CI sáv</span>`;
      }}
      document.getElementById('lightbox-map-sub').textContent = (srcEl.dataset.subtitle || '') + ' • Vigye az egeret bármelyik pont fölé a járás adataiért!';
      document.getElementById('lightbox-cap').textContent = srcEl.dataset.title || '';
      document.getElementById('lightbox').classList.add('open');
    }}
    function hideLightbox() {{
      document.getElementById('lightbox').classList.remove('open');
      document.getElementById('lightbox-map-stage').innerHTML = '';
      hideMapTooltip();
    }}
    function closeLightbox(e) {{
      if (e.target.id === 'lightbox' || e.target.classList.contains('lightbox-close')) {{
        hideLightbox();
      }}
    }}
    document.addEventListener('keydown', e => {{
      if (e.key === 'Escape') {{
        hideLightbox();
        closeToc();
      }}
    }});

    // --- Tab váltás ---
    function switchTab(btn, panelId) {{
      const group = btn.closest('.tab-group');
      if (!group) return;
      group.querySelectorAll(':scope > .tab-bar .tab-btn').forEach(b => b.classList.remove('active'));
      group.querySelectorAll(':scope > .tab-panel').forEach(p => p.classList.remove('active'));
      btn.classList.add('active');
      const panel = document.getElementById(panelId);
      if (panel) panel.classList.add('active');
    }}

    // --- Szimulátor ---
    function predictLinear(coef, x) {{
      let y = coef['(Intercept)'] +
              coef['N65_XAR21'] * x.n65 +
              coef['UNI_AR'] * x.uni +
              coef['POP21'] * x.pop +
              coef['SZJA_2020'] * x.szja +
              coef['GZDSZRV21'] * x.gzd;
      if (coef.rho !== undefined) {{
        y = y / (1 - coef.rho);
      }}
      return Math.max(0, Math.min(100, y));
    }}

    function fmtPct(v) {{ return v.toFixed(1).replace('.', ',') + '%'; }}

    function updateSimulator() {{
      const x = {{
        n65: parseFloat(document.getElementById('sl-n65').value),
        uni: parseFloat(document.getElementById('sl-uni').value),
        pop: parseFloat(document.getElementById('sl-pop').value),
        szja: parseFloat(document.getElementById('sl-szja').value),
        gzd: parseFloat(document.getElementById('sl-gzd').value)
      }};
      document.getElementById('lbl-n65').textContent = x.n65.toFixed(1).replace('.', ',') + '%';
      document.getElementById('lbl-uni').textContent = x.uni.toFixed(1).replace('.', ',') + '%';
      document.getElementById('lbl-pop').textContent = Math.round(x.pop).toLocaleString('hu-HU') + ' fő';
      document.getElementById('lbl-szja').textContent = Math.round(x.szja).toLocaleString('hu-HU') + ' eFt';
      document.getElementById('lbl-gzd').textContent = Math.round(x.gzd).toLocaleString('hu-HU') + ' db';

      const map = [
        ['reszvetel', 'resz'],
        ['fidesz', 'fid'],
        ['ellenzek', 'ell'],
        ['mihazank', 'mhz']
      ];
      map.forEach(([key, shortKey]) => {{
        const c = REPORT_DATA.simCoeffs[key];
        const y18 = predictLinear(c.m18, x);
        const y22 = predictLinear(c.m22, x);
        const diff = y22 - y18;
        document.getElementById(`sim-${{shortKey}}-22`).textContent = fmtPct(y22);
        document.getElementById(`sim-${{shortKey}}-18`).textContent = fmtPct(y18);
        document.getElementById(`bar-${{shortKey}}-22`).style.width = `${{y22.toFixed(1)}}%`;
        const dEl = document.getElementById(`sim-${{shortKey}}-d`);
        dEl.textContent = (diff >= 0 ? '+' : '') + diff.toFixed(1).replace('.', ',') + ' %p';
        dEl.className = 'sim-delta ' + (diff >= 0 ? 'pos' : 'neg');
      }});
    }}

    function applyPreset(idx, btn) {{
      const p = REPORT_DATA.presets[idx];
      if (!p) return;
      document.querySelectorAll('.preset-btn').forEach(b => b.classList.remove('active'));
      if (btn) btn.classList.add('active');
      document.getElementById('sl-n65').value = p.n65;
      document.getElementById('sl-uni').value = p.uni;
      document.getElementById('sl-pop').value = p.pop;
      document.getElementById('sl-szja').value = p.szja;
      document.getElementById('sl-gzd').value = p.gzd;
      updateSimulator();
    }}

    // --- 197 járásos adatfelfedező ---
    let explorerTopic = 'fid';
    let explorerSort = {{ col: 'v22', asc: false }};
    let showAllRows = false;

    function setExplorerTopic(topic, btn) {{
      explorerTopic = topic;
      document.querySelectorAll('#explorer-box .filter-btn').forEach(b => {{
        if (b.id !== 'showAllBtn') b.classList.remove('active');
      }});
      if (btn) btn.classList.add('active');
      renderDistrictTable();
    }}

    function toggleShowAll() {{
      showAllRows = !showAllRows;
      const b = document.getElementById('showAllBtn');
      b.classList.toggle('active', showAllRows);
      b.textContent = showAllRows ? 'Csak top 10 sor' : 'Mind a 197 sor';
      renderDistrictTable();
    }}

    function sortExplorer(col) {{
      if (explorerSort.col === col) {{
        explorerSort.asc = !explorerSort.asc;
      }} else {{
        explorerSort.col = col;
        explorerSort.asc = (col === 'jaras' || col === 'megye');
      }}
      renderDistrictTable();
    }}

    function lisaBadge(cl) {{
      const clsMap = {{
        'High-High': 'hh',
        'Low-Low': 'll',
        'Low-High': 'lh',
        'High-Low': 'hl',
        'Not Significant': 'ns'
      }};
      const c = clsMap[cl] || 'ns';
      const lbl = cl === 'Not Significant' ? 'Nem szign.' : cl;
      return `<span class="lisa-pill ${{c}}">${{lbl}}</span>`;
    }}

    function renderDistrictTable() {{
      const q = (document.getElementById('distSearch').value || '').trim().toLowerCase();
      const megye = document.getElementById('distMegye').value;
      const k18 = explorerTopic + '18';
      const k22 = explorerTopic + '22';
      const kCl = 'cl_' + explorerTopic + '22';

      let rows = REPORT_DATA.districts.filter(d => {{
        if (megye && d.megye !== megye) return false;
        if (q && !d.jaras.toLowerCase().includes(q) && !d.szekhely.toLowerCase().includes(q)) return false;
        return true;
      }}).map(d => ({{
        ...d,
        v18: d[k18],
        v22: d[k22],
        delta: d[k22] - d[k18],
        cl22: d[kCl]
      }}));

      rows.sort((a, b) => {{
        const c = explorerSort.col;
        const va = a[c], vb = b[c];
        const res = (typeof va === 'string') ? va.localeCompare(vb, 'hu') : (va - vb);
        return explorerSort.asc ? res : -res;
      }});

      const total = rows.length;
      const shown = showAllRows ? rows : rows.slice(0, 10);
      const tbody = document.getElementById('distTableBody');
      tbody.innerHTML = shown.map(d => {{
        const dStr = (d.delta >= 0 ? '+' : '') + d.delta.toFixed(2).replace('.', ',');
        return `<tr>
          <td><strong>${{d.jaras}}</strong></td>
          <td>${{d.megye}}</td>
          <td class="num">${{d.v18.toFixed(2).replace('.', ',')}}%</td>
          <td class="num"><strong>${{d.v22.toFixed(2).replace('.', ',')}}%</strong></td>
          <td class="num">${{dStr}}</td>
          <td class="num">${{d.n65.toFixed(1).replace('.', ',')}}%</td>
          <td class="num">${{d.uni.toFixed(1).replace('.', ',')}}%</td>
          <td class="num">${{Math.round(d.szja).toLocaleString('hu-HU')}}</td>
          <td class="num">${{d.gzd.toFixed(1).replace('.', ',')}}</td>
          <td class="center">${{lisaBadge(d.cl22)}}</td>
        </tr>`;
      }}).join('');
      document.getElementById('distTableCount').textContent =
        `Megjelenítve: ${{shown.length}} / ${{total}} szűrt járás (összesen ${{REPORT_DATA.districts.length}} járás).`;
    }}

    // --- TOC aktív követés ---
    const tocLinks = document.querySelectorAll('.toc-link');
    const secEls = Array.from(tocLinks).map(a => document.querySelector(a.getAttribute('href'))).filter(Boolean);
    if ('IntersectionObserver' in window) {{
      const obs = new IntersectionObserver(entries => {{
        entries.forEach(en => {{
          if (en.isIntersecting) {{
            tocLinks.forEach(l => l.classList.toggle('active', l.getAttribute('href') === '#' + en.target.id));
          }}
        }});
      }}, {{ rootMargin: '-20% 0px -65% 0px' }});
      secEls.forEach(el => obs.observe(el));
    }}

    // --- Interaktív járási térképek & tooltip ---
    const DIST_BY_ID = Object.fromEntries(REPORT_DATA.districts.map(d => [String(d.id), d]));
    const LISA_ORDER = ['High-High', 'Low-Low', 'Low-High', 'High-Low', 'Not Significant'];
    const LISA_COLORS = {{
      'High-High': '#dc2626',
      'Low-Low': '#2563eb',
      'Low-High': '#7dd3fc',
      'High-Low': '#fca5a5',
      'Not Significant': 'var(--map-ns-fill)'
    }};
    const YLORRD_STOPS = [
      [255, 255, 204], [255, 237, 160], [254, 217, 118],
      [254, 178, 76], [253, 141, 60], [252, 78, 42],
      [227, 26, 28], [189, 0, 38], [128, 0, 38]
    ];
    const RDBU_STOPS = [
      [33, 102, 172], [103, 169, 207], [209, 229, 240],
      [247, 247, 247], [253, 219, 199], [239, 138, 98], [178, 24, 43]
    ];
    function interpPalette(stops, t) {{
      const u = Math.max(0, Math.min(1, t)) * (stops.length - 1);
      const i = Math.min(stops.length - 2, Math.floor(u));
      const f = u - i;
      const a = stops[i], b = stops[i + 1];
      const r = Math.round(a[0] + f * (b[0] - a[0]));
      const g = Math.round(a[1] + f * (b[1] - a[1]));
      const bl = Math.round(a[2] + f * (b[2] - a[2]));
      return `rgb(${{r}},${{g}},${{bl}})`;
    }}
    function fmtHu(v, dec) {{
      return Number(v).toFixed(dec).replace('.', ',');
    }}
    function fmtSigned(v, dec) {{
      return (v >= 0 ? '+' : '') + fmtHu(v, dec);
    }}
    function topicValKey(topic, year) {{
      if (topic === 'ell_nj') return 'ell18_nj';
      return topic + year;
    }}
    function topicLisaKey(topic, year) {{
      if (topic === 'ell_nj') return 'ell18_nj';
      return topic + year;
    }}
    function topicDisplayLabel(topic, year) {{
      if (topic === 'resz') return year === '18' ? 'Részvétel (2018)' : 'Részvétel (2022)';
      if (topic === 'fid') return year === '18' ? 'Fidesz–KDNP (2018)' : 'Fidesz–KDNP (2022)';
      if (topic === 'ell') return year === '18' ? 'Összes ellenzék (2018)' : 'Egységben Mo.-ért (2022)';
      if (topic === 'ell_nj') return 'Ellenzék Jobbik nélkül (2018)';
      if (topic === 'mhz') return year === '18' ? 'Jobbik (2018)' : 'Mi Hazánk (2022)';
      return topic;
    }}

    const tooltipEl = document.getElementById('map-tooltip');
    function hideMapTooltip() {{
      if (tooltipEl) tooltipEl.classList.remove('visible');
    }}
    function clearHoverRings() {{
      document.querySelectorAll('.imap-hover-ring').forEach(r => r.setAttribute('d', ''));
    }}
    function highlightPairRing(pairId, dPath) {{
      if (!pairId) return;
      const peer = document.getElementById(pairId);
      if (!peer) return;
      const ring = peer.querySelector('.imap-hover-ring');
      if (ring) {{
        ring.classList.add('pair');
        ring.setAttribute('d', dPath || '');
      }}
    }}
    function buildMapTooltipHtml(d, cfg) {{
      const is18 = cfg.year === '18';
      const yrFull = is18 ? '2018' : '2022';
      const valKey = topicValKey(cfg.topic, cfg.year);
      const val = d[valKey];
      const lbl = topicDisplayLabel(cfg.topic, cfg.year);
      const pop = is18 ? d.pop_18 : d.pop;
      const szja = is18 ? d.szja_18 : d.szja;
      const uni = is18 ? d.uni_18 : d.uni;
      const n65 = is18 ? d.n65_18 : d.n65;
      const gzd = is18 ? d.gzd_18 : d.gzd;

      let mainRows = '';
      if (cfg.mode === 'lisa') {{
        const lk = topicLisaKey(cfg.topic, cfg.year);
        const [cl, lmi, pv] = d.lisa[lk];
        const pTxt = pv < 0.001 ? '&lt; 0,001' : fmtHu(pv, 4);
        mainRows += `<div class="tt-row"><span>${{lbl}}:</span><strong>${{fmtHu(val, 2)}}%</strong></div>`;
        if (cfg.topic === 'ell_nj') {{
          const delta = d.ell22 - d.ell18_nj;
          mainRows += `<div class="tt-row"><span>2022 Összefogás:</span><strong>${{fmtHu(d.ell22, 2)}}% (${{fmtSigned(delta, 2)}} %p)</strong></div>`;
        }} else {{
          const otherYr = is18 ? '22' : '18';
          const delta = d[cfg.topic + '22'] - d[cfg.topic + '18'];
          mainRows += `<div class="tt-row"><span>${{is18 ? '2022' : '2018'}} érték (Δ):</span><strong>${{fmtHu(d[cfg.topic + otherYr], 2)}}% (${{fmtSigned(delta, 2)}} %p)</strong></div>`;
        }}
        mainRows += `<div class="tt-row"><span>LISA klaszter:</span>${{lisaBadge(cl)}}</div>`;
        mainRows += `<div class="tt-row"><span>Local Moran's I:</span><strong>${{fmtSigned(lmi, 3)}} (p = ${{pTxt}})</strong></div>`;
      }} else if (cfg.mode === 'obs') {{
        const lk = topicLisaKey(cfg.topic, cfg.year);
        const cl = d.lisa[lk][0];
        const otherYr = is18 ? '22' : '18';
        const delta = d[cfg.topic + '22'] - d[cfg.topic + '18'];
        mainRows += `<div class="tt-row"><span>${{lbl}}:</span><strong>${{fmtHu(val, 2)}}%</strong></div>`;
        mainRows += `<div class="tt-row"><span>${{topicDisplayLabel(cfg.topic, otherYr)}}:</span><strong>${{fmtHu(d[cfg.topic + otherYr], 2)}}% (${{fmtSigned(delta, 2)}} %p)</strong></div>`;
        mainRows += `<div class="tt-row"><span>${{yrFull}} LISA klaszter:</span>${{lisaBadge(cl)}}</div>`;
      }} else {{
        const rk = cfg.topic + cfg.year;
        const [rVal, fVal] = d.res[rk];
        const modName = cfg.topic === 'mhz' ? 'SAR' : 'SEM';
        mainRows += `<div class="tt-row"><span>${{lbl}} tényleges:</span><strong>${{fmtHu(val, 2)}}%</strong></div>`;
        mainRows += `<div class="tt-row"><span>${{modName}} becsült érték:</span><strong>${{fmtHu(fVal, 2)}}%</strong></div>`;
        mainRows += `<div class="tt-row"><span>Reziduális (tény − becsült):</span><strong>${{fmtSigned(rVal, 2)}} %p</strong></div>`;
      }}

      const showSeat = d.megye !== 'Budapest' && d.szekhely && !d.jaras.startsWith(d.szekhely);
      const seatTxt = showSeat ? ` &bull; Székhely: ${{d.szekhely}}` : '';
      return `
        <div class="tt-head">
          <div class="tt-title">${{d.jaras}}</div>
          <div class="tt-meta">${{d.megye}}${{seatTxt}}</div>
        </div>
        <div class="tt-main">${{mainRows}}</div>
        <div class="tt-grid">
          <div class="tt-kv"><span>Lakónépesség (${{yrFull}})</span><strong>${{pop.toLocaleString('hu-HU')}} fő</strong></div>
          <div class="tt-kv"><span>SZJA-adóalap / fő</span><strong>${{Math.round(szja).toLocaleString('hu-HU')}} eFt</strong></div>
          <div class="tt-kv"><span>Diplomás arány</span><strong>${{fmtHu(uni, 1)}}%</strong></div>
          <div class="tt-kv"><span>65+ év felettiek</span><strong>${{fmtHu(n65, 1)}}%</strong></div>
          <div class="tt-kv"><span>Gazd. szervezetek</span><strong>${{fmtHu(gzd, 1)}} / 1000 fő</strong></div>
        </div>`;
    }}
    function positionTooltip(clientX, clientY) {{
      const pad = 14;
      const w = tooltipEl.offsetWidth || 280;
      const h = tooltipEl.offsetHeight || 220;
      let left = clientX + 16;
      let top = clientY + 16;
      if (left + w + pad > window.innerWidth) left = Math.max(pad, clientX - w - 16);
      if (top + h + pad > window.innerHeight) top = Math.max(pad, window.innerHeight - h - pad);
      tooltipEl.style.transform = `translate3d(${{Math.round(left)}}px, ${{Math.round(top)}}px, 0)`;
    }}

    function renderInteractiveMap(containerEl, cfg) {{
      const geom = REPORT_DATA.mapGeom;
      const ns = 'http://www.w3.org/2000/svg';
      const svg = document.createElementNS(ns, 'svg');
      svg.setAttribute('viewBox', geom.viewBox);
      svg.setAttribute('role', 'img');
      svg.setAttribute('aria-label', cfg.title || 'Interaktív járási térkép');

      const gPolys = document.createElementNS(ns, 'g');
      const counts = {{ 'High-High': 0, 'Low-Low': 0, 'Low-High': 0, 'High-Low': 0, 'Not Significant': 0 }};

      let obsMin = 0, obsMax = 100, resMax = 10;
      if (cfg.mode === 'obs') {{
        const b = REPORT_DATA.mapMeta.obsBounds[cfg.topic + cfg.year];
        obsMin = b[0]; obsMax = b[1];
      }} else if (cfg.mode === 'res') {{
        resMax = REPORT_DATA.mapMeta.resBounds[cfg.topic + cfg.year] || 10;
      }}

      REPORT_DATA.districts.forEach(d => {{
        const pid = String(d.id);
        const pathStr = geom.paths[pid];
        if (!pathStr) return;
        let fill = 'var(--map-ns-fill)';
        if (cfg.mode === 'lisa') {{
          const cl = d.lisa[topicLisaKey(cfg.topic, cfg.year)][0];
          fill = LISA_COLORS[cl] || 'var(--map-ns-fill)';
          if (counts[cl] !== undefined) counts[cl] += 1;
        }} else if (cfg.mode === 'obs') {{
          const val = d[topicValKey(cfg.topic, cfg.year)];
          const t = obsMax > obsMin ? (val - obsMin) / (obsMax - obsMin) : 0.5;
          fill = interpPalette(YLORRD_STOPS, t);
        }} else {{
          const rVal = d.res[cfg.topic + cfg.year][0];
          const t = (rVal + resMax) / (2 * resMax);
          fill = interpPalette(RDBU_STOPS, t);
        }}
        const pEl = document.createElementNS(ns, 'path');
        pEl.setAttribute('d', pathStr);
        pEl.setAttribute('fill', fill);
        pEl.setAttribute('fill-rule', 'evenodd');
        pEl.setAttribute('data-pid', pid);
        pEl.classList.add('imap-poly');
        gPolys.appendChild(pEl);
      }});

      const hoverRing = document.createElementNS(ns, 'path');
      hoverRing.classList.add('imap-hover-ring');
      svg.appendChild(gPolys);
      svg.appendChild(hoverRing);

      const handlePointer = (ev) => {{
        const poly = ev.target.closest('.imap-poly');
        if (!poly) {{
          hoverRing.setAttribute('d', '');
          highlightPairRing(cfg.pair, '');
          hideMapTooltip();
          return;
        }}
        const pid = poly.getAttribute('data-pid');
        const d = DIST_BY_ID[pid];
        if (!d) return;
        const pStr = geom.paths[pid] || '';
        hoverRing.classList.remove('pair');
        hoverRing.setAttribute('d', pStr);
        highlightPairRing(cfg.pair, pStr);
        tooltipEl.innerHTML = buildMapTooltipHtml(d, cfg);
        tooltipEl.classList.add('visible');
        positionTooltip(ev.clientX, ev.clientY);
      }};
      svg.addEventListener('mousemove', handlePointer);
      svg.addEventListener('click', handlePointer);
      svg.addEventListener('mouseleave', () => {{
        hoverRing.setAttribute('d', '');
        highlightPairRing(cfg.pair, '');
        hideMapTooltip();
      }});

      containerEl.innerHTML = '';
      containerEl.appendChild(svg);

      const legEl = document.getElementById(containerEl.id + '-legend');
      if (legEl) {{
        if (cfg.mode === 'lisa') {{
          legEl.innerHTML = LISA_ORDER.map(cl => {{
            const shortLbl = cl === 'Not Significant' ? 'Nem szign.' : cl;
            return `<span class="leg-item"><span class="leg-dot" style="background:${{LISA_COLORS[cl]}}"></span>${{shortLbl}} (${{counts[cl]}})</span>`;
          }}).join('');
        }} else if (cfg.mode === 'obs') {{
          legEl.innerHTML = `
            <div class="leg-grad-wrap">
              <span class="leg-grad-lbl">${{fmtHu(obsMin, 1)}}%</span>
              <div class="leg-grad-bar" style="background:linear-gradient(90deg,#ffffcc,#fed976,#fd8d3c,#e31a1c,#800026);"></div>
              <span class="leg-grad-lbl">${{fmtHu(obsMax, 1)}}%</span>
            </div>`;
        }} else {{
          legEl.innerHTML = `
            <div class="leg-grad-wrap">
              <span class="leg-grad-lbl">-${{fmtHu(resMax, 1)}} %p</span>
              <div class="leg-grad-bar" style="background:linear-gradient(90deg,#2166ac,#67a9cf,#f7f7f7,#ef8a62,#b2182b);"></div>
              <span class="leg-grad-lbl">+${{fmtHu(resMax, 1)}} %p</span>
            </div>`;
        }}
      }}
    }}

    function toggleMapBudapest(mapId, btn) {{
      const stage = document.getElementById(mapId);
      if (!stage) return;
      const svg = stage.querySelector('svg');
      if (!svg) return;
      const nextBp = stage.dataset.bpZoom !== '1';
      stage.dataset.bpZoom = nextBp ? '1' : '0';
      svg.setAttribute('viewBox', nextBp ? REPORT_DATA.mapGeom.bpViewBox : REPORT_DATA.mapGeom.viewBox);
      if (btn) {{
        btn.classList.toggle('active', nextBp);
        btn.textContent = nextBp ? '🇭🇺 Ország' : '📍 Budapest';
      }}
    }}

    function initAllInteractiveMaps() {{
      document.querySelectorAll('.imap-stage[data-mode]').forEach(el => {{
        renderInteractiveMap(el, {{
          mode: el.dataset.mode,
          topic: el.dataset.topic,
          year: el.dataset.year,
          title: el.dataset.title || '',
          subtitle: el.dataset.subtitle || '',
          pair: el.dataset.pair || ''
        }});
      }});
    }}

    function renderInteractiveQq(containerEl, keyYr) {{
      const qd = REPORT_DATA.qqData && REPORT_DATA.qqData[keyYr];
      if (!qd) return;
      const W = 680, H = 440;
      const pad = {{ l: 58, r: 22, t: 22, b: 48 }};
      const pw = W - pad.l - pad.r;
      const ph = H - pad.t - pad.b;
      const sx = x => pad.l + ((x - qd.xMin) / (qd.xMax - qd.xMin)) * pw;
      const sy = y => pad.t + ph - ((y - qd.yMin) / (qd.yMax - qd.yMin)) * ph;

      const ns = 'http://www.w3.org/2000/svg';
      const svg = document.createElementNS(ns, 'svg');
      svg.setAttribute('viewBox', `0 0 ${{W}} ${{H}}`);
      svg.setAttribute('role', 'img');
      svg.setAttribute('aria-label', 'Normál Q-Q diagram 95% konfidencia-intervallummal');

      const addEl = (tag, attrs, parent = svg) => {{
        const el = document.createElementNS(ns, tag);
        for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, v);
        parent.appendChild(el);
        return el;
      }};

      // X és Y rácsvonalak és tengelyfeliratok
      const xTicks = [-2, -1, 0, 1, 2].filter(v => v >= qd.xMin && v <= qd.xMax);
      xTicks.forEach(xt => {{
        const px = sx(xt).toFixed(1);
        addEl('line', {{ x1: px, y1: pad.t, x2: px, y2: pad.t + ph, stroke: 'var(--qq-grid)', 'stroke-width': 1 }});
        const t = addEl('text', {{ x: px, y: pad.t + ph + 16, 'text-anchor': 'middle', class: 'iqq-tick-lbl' }});
        t.textContent = xt;
      }});
      const yStep = (qd.yMax - qd.yMin) > 7.5 ? 2 : 1;
      for (let yt = Math.ceil(qd.yMin / yStep) * yStep; yt <= Math.floor(qd.yMax); yt += yStep) {{
        const py = sy(yt).toFixed(1);
        addEl('line', {{ x1: pad.l, y1: py, x2: pad.l + pw, y2: py, stroke: yt === 0 ? 'var(--qq-axis)' : 'var(--qq-grid)', 'stroke-width': 1, 'stroke-dasharray': yt === 0 ? '3 3' : '' }});
        const t = addEl('text', {{ x: pad.l - 8, y: (parseFloat(py) + 4).toFixed(1), 'text-anchor': 'end', class: 'iqq-tick-lbl' }});
        t.textContent = yt;
      }}
      // Tengelykeret és feliratok
      addEl('rect', {{ x: pad.l, y: pad.t, width: pw, height: ph, fill: 'none', stroke: 'var(--qq-axis)', 'stroke-width': 1.1 }});
      const xLbl = addEl('text', {{ x: pad.l + pw / 2, y: H - 10, 'text-anchor': 'middle', class: 'iqq-axis-lbl' }});
      xLbl.textContent = 'Elméleti normális kvantilisek';
      const yLbl = addEl('text', {{
        x: 17, y: pad.t + ph / 2,
        'text-anchor': 'middle',
        transform: `rotate(-90 17 ${{pad.t + ph / 2}})`,
        class: 'iqq-axis-lbl'
      }});
      yLbl.textContent = 'Standardizált reziduálisok';

      // 95%-os CI sáv (clippelve a kereten belül)
      const clipId = 'qq-clip-' + (containerEl.id || keyYr) + '-' + Math.random().toString(36).slice(2, 6);
      const defs = addEl('defs', {{}});
      const cp = addEl('clipPath', {{ id: clipId }}, defs);
      addEl('rect', {{ x: pad.l, y: pad.t, width: pw, height: ph }}, cp);
      const gPlot = addEl('g', {{ 'clip-path': `url(#${{clipId}})` }});

      const ribPts = [
        ...qd.upper.map(([x, y]) => `${{sx(x).toFixed(1)}},${{sy(y).toFixed(1)}}`),
        ...qd.lower.slice().reverse().map(([x, y]) => `${{sx(x).toFixed(1)}},${{sy(y).toFixed(1)}}`)
      ].join(' ');
      addEl('polygon', {{ points: ribPts, fill: 'var(--qq-ci-fill)' }}, gPlot);

      const upPts = qd.upper.map(([x, y]) => `${{sx(x).toFixed(1)}},${{sy(y).toFixed(1)}}`).join(' ');
      const loPts = qd.lower.map(([x, y]) => `${{sx(x).toFixed(1)}},${{sy(y).toFixed(1)}}`).join(' ');
      addEl('polyline', {{ points: upPts, fill: 'none', stroke: 'var(--qq-ci-stroke)', 'stroke-width': 1.4, 'stroke-dasharray': '5 4' }}, gPlot);
      addEl('polyline', {{ points: loPts, fill: 'none', stroke: 'var(--qq-ci-stroke)', 'stroke-width': 1.4, 'stroke-dasharray': '5 4' }}, gPlot);

      // Elméleti egyenes
      addEl('line', {{
        x1: sx(qd.line[0][0]).toFixed(1), y1: sy(qd.line[0][1]).toFixed(1),
        x2: sx(qd.line[1][0]).toFixed(1), y2: sy(qd.line[1][1]).toFixed(1),
        stroke: 'var(--qq-line)', 'stroke-width': 2.2
      }}, gPlot);

      // Adatpontok
      qd.pts.forEach(([z, sr, pid]) => {{
        addEl('circle', {{
          cx: sx(z).toFixed(1), cy: sy(sr).toFixed(1), r: 4.1,
          'data-pid': pid, 'data-z': z, 'data-sr': sr,
          class: 'iqq-dot'
        }}, gPlot);
      }});

      const sk = keyYr.slice(0, -2);
      const yr = keyYr.slice(-2);
      const yrFull = yr === '18' ? '2018' : '2022';
      const modName = sk === 'mhz' ? 'SAR' : 'SEM';
      let activeDot = null;
      const handleDotHover = (ev) => {{
        const dot = ev.target.closest('.iqq-dot');
        if (activeDot && activeDot !== dot) activeDot.setAttribute('r', '4.1');
        if (!dot) {{
          activeDot = null;
          hideMapTooltip();
          return;
        }}
        activeDot = dot;
        dot.setAttribute('r', '6.5');
        const pid = dot.getAttribute('data-pid');
        const d = DIST_BY_ID[pid];
        if (!d) return;
        const z = parseFloat(dot.getAttribute('data-z'));
        const sr = parseFloat(dot.getAttribute('data-sr'));
        const [rVal, fVal] = d.res[keyYr];
        const actVal = d[sk + yr];
        tooltipEl.innerHTML = `
          <div class="tt-head">
            <div class="tt-title">${{d.jaras}}</div>
            <div class="tt-meta">${{d.megye}} &bull; ${{yrFull}} (${{modName}})</div>
          </div>
          <div class="tt-main">
            <div class="tt-row"><span>Standardizált reziduális:</span><strong>${{fmtSigned(sr, 2)}} &sigma;</strong></div>
            <div class="tt-row"><span>Elméleti kvantilis:</span><strong>${{fmtSigned(z, 2)}} &sigma;</strong></div>
            <div class="tt-row"><span>Nyers reziduális:</span><strong>${{fmtSigned(rVal, 2)}} %p</strong></div>
            <div class="tt-row"><span>Tényleges / becsült:</span><strong>${{fmtHu(actVal, 2)}}% / ${{fmtHu(fVal, 2)}}%</strong></div>
          </div>`;
        tooltipEl.classList.add('visible');
        positionTooltip(ev.clientX, ev.clientY);
      }};
      svg.addEventListener('mousemove', handleDotHover);
      svg.addEventListener('click', handleDotHover);
      svg.addEventListener('mouseleave', () => {{
        if (activeDot) activeDot.setAttribute('r', '4.1');
        activeDot = null;
        hideMapTooltip();
      }});

      containerEl.innerHTML = '';
      containerEl.appendChild(svg);
    }}

    function initAllQqPlots() {{
      document.querySelectorAll('.iqq-stage[data-qq-key]').forEach(el => {{
        renderInteractiveQq(el, el.dataset.qqKey);
      }});
    }}

    // --- Országos listás oszlopdiagramok (2018 vs. 2022, NVI) ---
    const OV_DATA_2018 = [
      {{ label: 'Fidesz',  full: 'Fidesz–KDNP',                        pct: 49.27, votes: 2824551, seats: '133 fő (42 listás)', color: '#f97316' }},
      {{ label: 'Σ Össz.', full: '2022-es összefogás összege (Σ 6 párt)', pct: 46.47, votes: 2663326, seats: '63 fő együtt', color: '#2563eb', sumBar: true, note: 'Jobbik + MSZP–P + LMP + DK + Momentum' }},
      {{ label: 'Jobbik',  full: 'Jobbik',                             pct: 19.06, votes: 1092806, seats: '26 fő (25 listás)', color: '#0d9488' }},
      {{ label: 'MSZP–P',  full: 'MSZP–Párbeszéd',                     pct: 11.91, votes:  682701, seats: '20 fő (12 listás)', color: '#dc2626' }},
      {{ label: 'LMP',     full: 'LMP',                                pct:  7.06, votes:  404429, seats: '8 fő (7 listás)',   color: '#16a34a' }},
      {{ label: 'DK',      full: 'Demokratikus Koalíció (DK)',         pct:  5.38, votes:  308161, seats: '9 fő (6 listás)',   color: '#3b82f6' }},
      {{ label: 'Mom.',    full: 'Momentum Mozgalom',                  pct:  3.06, votes:  175229, seats: '0 fő',              color: '#8b5cf6' }},
      {{ label: 'MKKP',    full: 'Magyar Kétfarkú Kutya Párt',         pct:  1.73, votes:   99414, seats: '0 fő',              color: '#64748b' }},
      {{ label: 'Egyéb',   full: 'Egyéb pártok és nemzetiségi listák', pct:  2.53, votes:  144992, seats: '1 fő (MNOÖ)',       color: '#94a3b8' }}
    ];
    const OV_DATA_2022 = [
      {{ label: 'Fidesz',  full: 'Fidesz–KDNP',                        pct: 54.13, votes: 3060706, seats: '135 fő (48 listás)', color: '#f97316' }},
      {{ label: 'Egység.', full: 'Egységben Magyarországért (közös lista)', pct: 34.44, votes: 1947331, seats: '57 fő (38 listás)', color: '#2563eb' }},
      {{ label: 'Mi Haz.', full: 'Mi Hazánk Mozgalom',                 pct:  5.88, votes:  332487, seats: '6 fő (6 listás)',   color: '#16a34a' }},
      {{ label: 'MKKP',    full: 'Magyar Kétfarkú Kutya Párt',         pct:  3.27, votes:  185052, seats: '0 fő',              color: '#64748b' }},
      {{ label: 'MEMO',    full: 'Megoldás Mozgalom (MEMO)',           pct:  1.04, votes:   58929, seats: '0 fő',              color: '#a855f7' }},
      {{ label: 'Egyéb',   full: 'NÉP (39 720), nemzetiségi listák (30 635, ebből MNOÖ: 24 630)', pct:  1.24, votes:   70355, seats: '1 fő (MNOÖ)',       color: '#94a3b8' }}
    ];
    let ovUnit = 'pct';

    function showOvTooltip(ev, item, year) {{
      const noteHtml = item.note ? `<div class="tt-meta" style="margin-top:0.3rem;padding-top:0.3rem;border-top:1px solid var(--border-glass);">${{item.note}}</div>` : '';
      tooltipEl.innerHTML = `
        <div class="tt-head">
          <div class="tt-title">${{item.full}}</div>
          <div class="tt-meta">${{year}}. évi országos lista (NVI)</div>
        </div>
        <div class="tt-main">
          <div class="tt-row"><span>Szavazatarány:</span><strong>${{fmtHu(item.pct, 2)}}%</strong></div>
          <div class="tt-row"><span>Szavazatszám:</span><strong>${{item.votes !== null ? item.votes.toLocaleString('hu-HU') : '—'}}</strong></div>
          <div class="tt-row"><span>Mandátum:</span><strong>${{item.seats}}</strong></div>
        </div>${{noteHtml}}`;
      tooltipEl.classList.add('visible');
      positionTooltip(ev.clientX, ev.clientY);
    }}

    function renderOverviewBarChart(containerId, rawData, year) {{
      const container = document.getElementById(containerId);
      if (!container) return;
      const data = rawData;
      const W = 480, H = 290;
      const pad = {{ l: 48, r: 12, t: 24, b: 48 }};
      const pw = W - pad.l - pad.r;
      const ph = H - pad.t - pad.b;
      const maxVal = ovUnit === 'pct' ? 60 : 3500;
      const ticks = ovUnit === 'pct' ? [0, 15, 30, 45, 60] : [0, 1000, 2000, 3000];
      const valOf = d => ovUnit === 'pct' ? d.pct : (d.votes / 1000);
      const yOf = v => pad.t + ph - (v / maxVal) * ph;

      const ns = 'http://www.w3.org/2000/svg';
      const svg = document.createElementNS(ns, 'svg');
      svg.setAttribute('viewBox', `0 0 ${{W}} ${{H}}`);
      svg.setAttribute('role', 'img');
      svg.setAttribute('aria-label', `${{year}}. évi országgyűlési választás listás eredményei`);

      const add = (tag, attrs, parent = svg) => {{
        const el = document.createElementNS(ns, tag);
        for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, v);
        parent.appendChild(el);
        return el;
      }};

      const defs = add('defs', {{}});
      const pat = add('pattern', {{
        id: 'ov-sum-hatch-' + year, width: 8, height: 8,
        patternUnits: 'userSpaceOnUse', patternTransform: 'rotate(45)'
      }}, defs);
      add('rect', {{ width: 8, height: 8, fill: '#2563eb', 'fill-opacity': '0.26' }}, pat);
      add('line', {{ x1: 0, y1: 0, x2: 0, y2: 8, stroke: '#2563eb', 'stroke-width': 3, 'stroke-opacity': '0.68' }}, pat);

      ticks.forEach(tk => {{
        const y = yOf(tk).toFixed(1);
        add('line', {{
          x1: pad.l, y1: y, x2: pad.l + pw, y2: y,
          stroke: 'var(--border-glass)', 'stroke-width': tk === 0 ? 1.2 : 1
        }});
        const t = add('text', {{
          x: pad.l - 7, y: (parseFloat(y) + 4).toFixed(1),
          'text-anchor': 'end', 'font-size': 11.5,
          fill: 'var(--text-muted)', 'font-family': 'Fira Code, monospace'
        }});
        t.textContent = ovUnit === 'pct' ? tk + '%' : (tk === 0 ? '0' : (tk / 1000) + 'M');
      }});

      const totalVotes = year === 2018 ? 5732283 : 5654860;
      const threshVal = ovUnit === 'pct' ? 5 : (totalVotes * 0.05) / 1000;
      const y5 = yOf(threshVal).toFixed(1);
      add('line', {{
        x1: pad.l, y1: y5, x2: pad.l + pw, y2: y5,
        stroke: 'var(--accent-amber)', 'stroke-width': 1.25, 'stroke-dasharray': '4 3', opacity: '0.85'
      }});

      const maxCols = Math.max(OV_DATA_2018.length, OV_DATA_2022.length);
      const slot = pw / data.length;
      const barW = (pw / maxCols) * 0.68;
      data.forEach((d, idx) => {{
        const v = valOf(d);
        const bh = Math.max(2, (v / maxVal) * ph);
        const x = pad.l + idx * slot + (slot - barW) / 2;
        const y = pad.t + ph - bh;
        const rect = add('rect', {{
          x: x.toFixed(1), y: y.toFixed(1),
          width: barW.toFixed(1), height: bh.toFixed(1),
          rx: '4',
          fill: d.sumBar ? `url(#ov-sum-hatch-${{year}})` : d.color,
          stroke: d.sumBar ? '#2563eb' : 'none',
          'stroke-width': d.sumBar ? '1.8' : '0',
          'stroke-dasharray': d.sumBar ? '4 2' : '',
          class: 'ov-bar-rect'
        }});
        rect.addEventListener('mousemove', ev => showOvTooltip(ev, d, year));
        rect.addEventListener('mouseenter', ev => showOvTooltip(ev, d, year));
        rect.addEventListener('mouseleave', hideMapTooltip);
        rect.addEventListener('click', ev => showOvTooltip(ev, d, year));

        const vLbl = add('text', {{
          x: (x + barW / 2).toFixed(1),
          y: Math.max(13, y - 6).toFixed(1),
          'text-anchor': 'middle', 'font-size': 11,
          'font-weight': d.sumBar ? '700' : '600',
          fill: 'var(--text-primary)', 'font-family': 'Fira Code, monospace'
        }});
        vLbl.textContent = ovUnit === 'pct'
          ? d.pct.toFixed(1).replace('.', ',')
          : Math.round(d.votes / 1000).toLocaleString('hu-HU');

        const xLbl = add('text', {{
          x: (x + barW / 2).toFixed(1),
          y: pad.t + ph + 18,
          'text-anchor': 'middle', 'font-size': 11,
          'font-weight': d.sumBar ? '700' : '500',
          fill: d.sumBar ? 'var(--accent-cyan)' : 'var(--text-secondary)',
          'font-family': 'Inter, sans-serif'
        }});
        xLbl.textContent = d.label;

        if (d.sumBar) {{
          const sub = add('text', {{
            x: (x + barW / 2).toFixed(1),
            y: pad.t + ph + 33,
            'text-anchor': 'middle', 'font-size': 10.5,
            fill: 'var(--text-muted)', 'font-family': 'Inter, sans-serif'
          }});
          sub.textContent = '6 párt';
        }}
      }});

      add('line', {{
        x1: pad.l, y1: (pad.t + ph).toFixed(1),
        x2: pad.l + pw, y2: (pad.t + ph).toFixed(1),
        stroke: 'var(--border-glass)', 'stroke-width': 1.2
      }});
      container.innerHTML = '';
      container.appendChild(svg);
    }}

    function setOvUnit(u) {{
      ovUnit = u;
      document.getElementById('ov-btn-pct').classList.toggle('active', u === 'pct');
      document.getElementById('ov-btn-votes').classList.toggle('active', u === 'votes');
      document.getElementById('ov-note-right').textContent = u === 'pct'
        ? 'Szaggatott vonal: 5%-os küszöb • Közös Y-skála'
        : 'Szaggatott vonal: 5%-os küszöb (~287 / 283 ezer) • Közös Y-skála';
      renderOverviewBarChart('ov-chart-2018', OV_DATA_2018, 2018);
      renderOverviewBarChart('ov-chart-2022', OV_DATA_2022, 2022);
    }}

    function initOverviewCharts() {{
      renderOverviewBarChart('ov-chart-2018', OV_DATA_2018, 2018);
      renderOverviewBarChart('ov-chart-2022', OV_DATA_2022, 2022);
    }}

    updateSimulator();
    renderDistrictTable();
    initAllInteractiveMaps();
    initAllQqPlots();
    initOverviewCharts();
  </script>
</body>
</html>"""


def main() -> None:
    data = build_all_data()
    html_str = build_html(data)

    size_mb = len(html_str.encode("utf-8")) / (1024 * 1024)

    OUT_REPORT_LOCAL.parent.mkdir(parents=True, exist_ok=True)
    OUT_REPORT_GHPAGES.parent.mkdir(parents=True, exist_ok=True)

    OUT_REPORT_LOCAL.write_text(html_str, encoding="utf-8")
    shutil.copyfile(OUT_REPORT_LOCAL, OUT_REPORT_GHPAGES)

    img_cnt = html_str.count("data:image/")
    print(f"Sikeresen legenerálva ({size_mb:.2f} MB, {img_cnt} beágyazott ábra):")
    print(f"  1. {OUT_REPORT_LOCAL}")
    print(f"  2. {OUT_REPORT_GHPAGES}")


if __name__ == "__main__":
    main()
