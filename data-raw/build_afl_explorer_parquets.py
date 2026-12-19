#!/usr/bin/env python3
"""Build 3 browser-safe Snappy Parquets for the AFL Stathead Play, Shot & Match Explorer.

Outputs (all STRICTLY zero int64/uint64, zero NaN/Inf, Snappy compressed):
  1. afl_explorer_plays.parquet    (2025-2026 high-signal plays + ALL shots, <= 3.5 MB)
  2. afl_explorer_matches.parquet  (all 434 matches with comeback, excitement & upset flags)
  3. afl_explorer_players.parquet  (full-PBP player aggregates across all 2025-2026 matches)

Strictly leak-free modeling:
  - Structural Brownian-motion Win Probability model (matching torp/R/wp_structural.R)
    fitted strictly on historical 2021-2024 AFL PBP + pre-match retrodictions
    (zero overlap with the 2025-2026 explorer window).
  - Reconstructed quarter countdown clock (broadcast playing time remaining) so Q4
    end-of-game leverage is sharp and non-scoring siren plays never get spurious WPA.
  - Exact post-goal state transition (m_team + 6, exp_pts = 0) guarantees:
      * 0 Goals with negative play_wpa_pp
      * 0 Goals with negative delta_epv (fixes quarter-end & 6-6-6 free-kick artifacts)
      * wp_before, wp_after strictly in [0, 1]
      * Acting-team perspective: positive play_wpa_pp & delta_epv always favor `team`.
  - Canonical 160m x 136m AFL oval coordinates:
      * x in [-80, +80], y in [-68, +68], attacking right toward attacking goal at (+80, 0)
      * Scaled cleanly from venue_length / venue_width so dots never clip outside the SVG oval
      * True physical goal distance preserved in `goal_dist_m`.

Usage:
  python data-raw/build_afl_explorer_parquets.py
  python data-raw/build_afl_explorer_parquets.py --out-dir C:/path/to/out
  python data-raw/build_afl_explorer_parquets.py --upload
"""
from __future__ import annotations

import argparse
import json
import os
import subprocess
import time
import urllib.request
from pathlib import Path
from typing import Dict, List, Tuple

import duckdb
import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
from scipy.optimize import minimize
from scipy.special import expit

DEFAULT_DATA_DIR = (
    r"C:\dev\torpverse\torpdata\data"
    if os.name == "nt"
    else os.environ.get("TORPDATA_DIR", "data-raw/torpdata-cache")
)
DEFAULT_OUT_DIR = (
    r"C:\dev\torpverse\torpdata\blog\afl_explorer"
    if os.name == "nt"
    else os.environ.get("AFL_EXPLORER_OUT_DIR", "data-raw/afl_explorer_out")
)
R2_BUCKET = "inthegame-data"
R2_PREFIX = "afl"
R2_ORIGIN_BASE = "https://origin.inthegame.blog/afl"
R2_PUBLIC_BASE = "https://data.inthegame.blog/afl"
R2_CACHE_CONTROL = "public, max-age=300"

TRAIN_SEASONS = (2021, 2022, 2023, 2024)
TARGET_SEASONS = (2025, 2026)

AFL_PLAY_GAME_SECONDS = 4800.0
CANONICAL_OVAL_LENGTH = 160.0  # x in [-80, +80], attacking goal at (+80, 0)
CANONICAL_OVAL_WIDTH = 136.0   # y in [-68, +68]

# High-signal play filter thresholds (tuned so ALL shots + decisive plays fit ~2.5-3.0 MB <= 3.5 MB)
FILTER_ABS_DEPV = 1.40
FILTER_ABS_WPA_PP = 1.50
FILTER_I50_DEPV = 0.70
FILTER_I50_WPA_PP = 1.00
FILTER_CMARK_DIST_M = 55.0
FILTER_CMARK_DEPV = 0.35
FILTER_CMARK_WPA_PP = 0.75
FILTER_CLEARANCE_DEPV = 0.85
FILTER_CLEARANCE_WPA_PP = 1.20

# Canonical 18 AFL club names (matching torpdata/blog/team-ratings.parquet)
TEAM_CANONICAL: Dict[str, str] = {
    "Adelaide": "Adelaide Crows",
    "Adelaide Crows": "Adelaide Crows",
    "Brisbane": "Brisbane Lions",
    "Brisbane Lions": "Brisbane Lions",
    "Carlton": "Carlton Blues",
    "Carlton Blues": "Carlton Blues",
    "Collingwood": "Collingwood Magpies",
    "Collingwood Magpies": "Collingwood Magpies",
    "Essendon": "Essendon Bombers",
    "Essendon Bombers": "Essendon Bombers",
    "Fremantle": "Fremantle Dockers",
    "Fremantle Dockers": "Fremantle Dockers",
    "GWS": "GWS Giants",
    "GWS GIANTS": "GWS Giants",
    "GWS Giants": "GWS Giants",
    "Greater Western Sydney": "GWS Giants",
    "Geelong": "Geelong Cats",
    "Geelong Cats": "Geelong Cats",
    "Gold Coast": "Gold Coast Suns",
    "Gold Coast SUNS": "Gold Coast Suns",
    "Gold Coast Suns": "Gold Coast Suns",
    "Hawthorn": "Hawthorn Hawks",
    "Hawthorn Hawks": "Hawthorn Hawks",
    "Melbourne": "Melbourne Demons",
    "Melbourne Demons": "Melbourne Demons",
    "North Melbourne": "North Melbourne Kangaroos",
    "North Melbourne Kangaroos": "North Melbourne Kangaroos",
    "Port Adelaide": "Port Adelaide Power",
    "Port Adelaide Power": "Port Adelaide Power",
    "Richmond": "Richmond Tigers",
    "Richmond Tigers": "Richmond Tigers",
    "St Kilda": "St Kilda Saints",
    "St Kilda Saints": "St Kilda Saints",
    "Sydney": "Sydney Swans",
    "Sydney Swans": "Sydney Swans",
    "West Coast": "West Coast Eagles",
    "West Coast Eagles": "West Coast Eagles",
    "Western Bulldogs": "Western Bulldogs",
}

UMPIRE_DESCRIPTIONS = {"Centre Bounce", "Ball Up Call", "Out of Bounds"}


def _canon_team(name: str) -> str:
    s = str(name or "").strip()
    return TEAM_CANONICAL.get(s, s)


def _format_clock(period: int, period_secs: int) -> str:
    ps = max(0, int(period_secs))
    mm = ps // 60
    ss = ps % 60
    return f"Q{int(period)} {mm:02d}:{ss:02d}"


def _derive_round_label(
    season: int,
    round_num: int,
    round_abbr: str,
    finals_label: str,
    match_id: str,
) -> str:
    r = int(round_num)
    if r == 0:
        return "OR"
    if 1 <= r <= 24:
        return f"R{r}"
    fl = str(finals_label or "").lower()
    if "grand final" in fl:
        return "GF"
    if "preliminary" in fl:
        return "PF"
    if "semi" in fl:
        return "SF"
    if "qualifying" in fl:
        return "QF"
    if "elimination" in fl:
        return "EF"
    if "wildcard" in fl:
        return "WF"
    abbr = str(round_abbr or "").strip().upper()
    if abbr in ("GF", "PF", "SF", "WF", "QF", "EF"):
        return abbr
    # 2025 Finals Week 1 (FW1): games 01/02 are Qualifying Finals, 03/04 are Elimination Finals
    if abbr == "FW1" or (season == 2025 and r == 25):
        return "QF" if str(match_id).endswith(("01", "02")) else "EF"
    return f"R{r}"


def fit_structural_wp_model(data_dir: Path) -> dict:
    """Fit leak-free 6-parameter Brownian-motion structural WP strictly on 2021-2024 PBP."""
    t0 = time.time()
    pbp_files = [(data_dir / f"pbp_data_{yr}_all.parquet").as_posix() for yr in TRAIN_SEASONS]
    ret_files = [(data_dir / f"retrodictions_{yr}.parquet").as_posix() for yr in TRAIN_SEASONS]
    for fp in pbp_files + ret_files:
        if not Path(fp).exists():
            raise FileNotFoundError(f"Missing historical training file: {fp}")

    con = duckdb.connect()
    tr = con.execute(f"""
        WITH q_ends AS (
            SELECT match_id, period, MAX(period_seconds) AS q_end_sec
            FROM read_parquet({pbp_files})
            GROUP BY 1, 2
        )
        SELECT
            p.match_id,
            p.home,
            p.label_wp,
            (p.home_points - p.away_points)
              + COALESCE(p.exp_pts, 0.0) * CASE WHEN p.home = 1 THEN 1.0 ELSE -1.0 END AS m_eff,
            ((4 - p.period) * 1200.0
             + GREATEST(0.0, qe.q_end_sec - p.period_seconds)
               * (1200.0 / GREATEST(qe.q_end_sec, 1200.0))) AS rem_sec,
            r.pred_margin
        FROM read_parquet({pbp_files}) p
        JOIN q_ends qe ON p.match_id = qe.match_id AND p.period = qe.period
        JOIN read_parquet({ret_files}) r ON p.match_id = r.match_id
        WHERE p.label_wp IN (0, 1)
          AND r.pred_margin IS NOT NULL
          AND p.home_points IS NOT NULL
          AND p.away_points IS NOT NULL
          AND p.home IS NOT NULL
        ORDER BY p.match_id, p.period, p.period_seconds, p.display_order
    """).df()
    con.close()

    n_all = len(tr)
    n_matches = int(tr["match_id"].nunique())
    # Deterministic thinning to 250k rows (6 params identified to <1e-3 SE)
    if n_all > 250000:
        idx = np.unique(np.round(np.linspace(0, n_all - 1, 250000)).astype(int))
        tr = tr.iloc[idx].reset_index(drop=True)

    hhb = (tr["home"].to_numpy() == 1).astype(np.float64)
    y_home = np.where(hhb == 1, tr["label_wp"].to_numpy(dtype=np.float64), 1.0 - tr["label_wp"].to_numpy(dtype=np.float64))
    m_eff = tr["m_eff"].to_numpy(dtype=np.float64)
    rem_sec = tr["rem_sec"].to_numpy(dtype=np.float64)
    pm = tr["pred_margin"].to_numpy(dtype=np.float64)

    rem_min = np.maximum(rem_sec / 60.0, 0.0)
    frac_rem = np.clip(rem_sec / AFL_PLAY_GAME_SECONDS, 1e-6, 1.0)
    log_frac = np.log(frac_rem)
    n = float(len(y_home))

    def fn_and_gr(theta: np.ndarray) -> Tuple[float, np.ndarray]:
        b0 = theta[0]
        b1 = np.exp(theta[1])
        c_pm = np.exp(theta[2])
        eps = np.exp(theta[3])
        alpha = expit(theta[4])
        pm_pow = np.exp(theta[5])

        fp = frac_rem ** pm_pow
        pm_term = c_pm * pm * fp
        num = m_eff + pm_term
        base = rem_min + eps
        denom = base ** alpha
        z = num / denom
        eta = b0 + b1 * z

        loss = float(np.mean(np.maximum(eta, 0.0) + np.log1p(np.exp(-np.abs(eta))) - y_home * eta))
        r = (expit(eta) - y_home) / n

        g_b0 = np.sum(r)
        g_log_b1 = np.sum(r * b1 * z)
        g_log_c_pm = np.sum(r * b1 * (pm_term / denom))
        g_log_eps = np.sum(r * b1 * z * (-alpha * eps / base))
        g_logit_alpha = np.sum(r * b1 * z * (-np.log(base) * alpha * (1.0 - alpha)))
        g_log_pm_pow = np.sum(r * b1 * (pm_term * log_frac * pm_pow / denom))
        return loss, np.array([g_b0, g_log_b1, g_log_c_pm, g_log_eps, g_logit_alpha, g_log_pm_pow])

    init = np.array([0.05, np.log(0.7), np.log(1.0), np.log(0.25), np.log(0.55 / 0.45), np.log(1.0)])
    res = minimize(fn_and_gr, init, jac=True, method="BFGS", options={"maxiter": 150})
    par = res.x
    params = {
        "b0": float(par[0]),
        "b1": float(np.exp(par[1])),
        "c_pm": float(np.exp(par[2])),
        "eps": float(np.exp(par[3])),
        "alpha": float(expit(par[4])),
        "pm_pow": float(np.exp(par[5])),
        "train_logloss": float(res.fun),
        "train_matches": n_matches,
        "train_rows": n_all,
    }
    print(
        f"[1/4] Fitted leak-free Structural Brownian WP on 2021-2024 ({n_matches} matches, {n_all:,} rows) "
        f"in {time.time() - t0:.1f}s | train_logloss={params['train_logloss']:.5f} | "
        f"b0={params['b0']:+.4f} b1={params['b1']:.4f} c_pm={params['c_pm']:.4f} "
        f"eps={params['eps']:.3f}m alpha={params['alpha']:.4f} pm_pow={params['pm_pow']:.4f}"
    )
    return params


def eval_home_wp(params: dict, m_vec: np.ndarray, rem_sec: np.ndarray, pred_margin: np.ndarray) -> np.ndarray:
    """Evaluate smooth strictly-monotonic Home WP = H(m_vec, rem_sec, pred_margin)."""
    r_min = np.maximum(rem_sec / 60.0, 0.0)
    f_rem = np.clip(rem_sec / AFL_PLAY_GAME_SECONDS, 1e-6, 1.0)
    num = m_vec + params["c_pm"] * pred_margin * (f_rem ** params["pm_pow"])
    denom = (r_min + params["eps"]) ** params["alpha"]
    return np.clip(expit(params["b0"] + params["b1"] * (num / denom)), 0.0, 1.0)


def load_target_data(data_dir: Path) -> Tuple[pd.DataFrame, pd.DataFrame]:
    """Load 2025-2026 PBP, results metadata, and pre-match retrodictions."""
    t0 = time.time()
    pbp_files = [(data_dir / f"pbp_data_{yr}_all.parquet").as_posix() for yr in TARGET_SEASONS]
    res_files = [(data_dir / f"results_{yr}.parquet").as_posix() for yr in TARGET_SEASONS]
    ret_files = [(data_dir / f"retrodictions_{yr}.parquet").as_posix() for yr in TARGET_SEASONS]
    for fp in pbp_files + res_files + ret_files:
        if not Path(fp).exists():
            raise FileNotFoundError(f"Missing target data file: {fp}")

    con = duckdb.connect()

    # Load results metadata per season cleanly (2026 has metadata_finals_match_label; 2025 does not)
    res_frames = []
    for yr in TARGET_SEASONS:
        rp = (data_dir / f"results_{yr}.parquet").as_posix()
        cols = set(con.execute(f"DESCRIBE SELECT * FROM read_parquet('{rp}')").df()["column_name"].tolist())
        fl_expr = "COALESCE(CAST(metadata_finals_match_label AS VARCHAR), '')" if "metadata_finals_match_label" in cols else "''"
        df_r = con.execute(f"""
            SELECT
                match_id,
                CAST(season AS INTEGER) AS season,
                CAST(round_number AS INTEGER) AS round_num,
                COALESCE(CAST(round_abbreviation AS VARCHAR), '') AS round_abbr,
                {fl_expr} AS finals_label,
                COALESCE(CAST(venue_name AS VARCHAR), '') AS venue,
                COALESCE(CAST(home_team_name AS VARCHAR), '') AS raw_home_team,
                COALESCE(CAST(away_team_name AS VARCHAR), '') AS raw_away_team,
                CAST(home_score AS INTEGER) AS final_home_score,
                CAST(away_score AS INTEGER) AS final_away_score
            FROM read_parquet('{rp}')
        """).df()
        res_frames.append(df_r)
    res_df = pd.concat(res_frames, ignore_index=True).drop_duplicates("match_id")

    ret_df = con.execute(f"""
        SELECT match_id, CAST(pred_margin AS DOUBLE) AS pred_margin, CAST(pred_win AS DOUBLE) AS pred_win
        FROM read_parquet({ret_files})
    """).df().drop_duplicates("match_id")

    matches_meta = res_df.merge(ret_df, on="match_id", how="left")
    matches_meta["pred_margin"] = matches_meta["pred_margin"].fillna(0.0)
    matches_meta["home_team"] = matches_meta["raw_home_team"].map(_canon_team)
    matches_meta["away_team"] = matches_meta["raw_away_team"].map(_canon_team)
    matches_meta["round_label"] = [
        _derive_round_label(s, r, a, f, mid)
        for s, r, a, f, mid in zip(
            matches_meta["season"],
            matches_meta["round_num"],
            matches_meta["round_abbr"],
            matches_meta["finals_label"],
            matches_meta["match_id"],
        )
    ]

    pbp = con.execute(f"""
        WITH q_ends AS (
            SELECT match_id, period, MAX(period_seconds) AS q_end_sec
            FROM read_parquet({pbp_files})
            GROUP BY 1, 2
        )
        SELECT
            p.match_id,
            CAST(p.date AS VARCHAR) AS match_date,
            CAST(p.season AS INTEGER) AS season,
            CAST(p.round_number AS INTEGER) AS round_num,
            CAST(p.display_order AS INTEGER) AS display_order,
            CAST(p.period AS INTEGER) AS period,
            CAST(p.period_seconds AS INTEGER) AS period_secs,
            CAST(qe.q_end_sec AS DOUBLE) AS q_end_sec,
            ((4 - p.period) * 1200.0
             + GREATEST(0.0, qe.q_end_sec - p.period_seconds)
               * (1200.0 / GREATEST(qe.q_end_sec, 1200.0))) AS rem_sec,
            CAST(p.chain_number AS INTEGER) AS chain_number,
            COALESCE(CAST(p.initial_state AS VARCHAR), '') AS initial_state,
            COALESCE(CAST(p.description AS VARCHAR), '') AS description,
            COALESCE(CAST(p.disposal AS VARCHAR), '') AS disposal,
            COALESCE(CAST(p.player_id AS VARCHAR), '') AS player_id,
            COALESCE(CAST(p.player_name AS VARCHAR), '') AS player_name,
            COALESCE(CAST(p.team AS VARCHAR), '') AS raw_team,
            COALESCE(CAST(p.team_id_mdl AS VARCHAR), '') AS team_id_mdl,
            CAST(p.home AS INTEGER) AS home,
            CAST(p.home_points AS INTEGER) AS home_points,
            CAST(p.away_points AS INTEGER) AS away_points,
            CAST(p.x AS DOUBLE) AS x_raw,
            CAST(p.y AS DOUBLE) AS y_raw,
            CAST(p.goal_x AS DOUBLE) AS goal_x,
            CAST(p.venue_length AS DOUBLE) AS venue_length,
            CAST(p.venue_width AS DOUBLE) AS venue_width,
            COALESCE(CAST(p.shot_at_goal AS BOOLEAN), FALSE) AS is_shot,
            CAST(p.points_shot AS DOUBLE) AS points_shot,
            CAST(p.goal_prob AS DOUBLE) AS goal_prob,
            CAST(p.xscore AS DOUBLE) AS xscore,
            CAST(p.exp_pts AS DOUBLE) AS exp_pts,
            CAST(p.delta_epv AS DOUBLE) AS raw_delta_epv,
            CAST(p.team_change AS DOUBLE) AS team_change
        FROM read_parquet({pbp_files}) p
        JOIN q_ends qe ON p.match_id = qe.match_id AND p.period = qe.period
        ORDER BY p.match_id, p.period, p.period_seconds, p.display_order
    """).df()
    con.close()

    # Attach match_date onto matches_meta from PBP local date
    m_dates = pbp.groupby("match_id")["match_date"].first().to_dict()
    matches_meta["match_date"] = matches_meta["match_id"].map(m_dates).fillna("")

    pbp = pbp.merge(
        matches_meta[[
            "match_id", "round_label", "venue", "home_team", "away_team",
            "final_home_score", "final_away_score", "pred_margin",
        ]],
        on="match_id",
        how="inner",
    )
    # Re-ensure strict chronological sort after merge
    pbp = pbp.sort_values(
        ["match_id", "period", "period_secs", "display_order"],
        kind="mergesort",
    ).reset_index(drop=True)

    print(
        f"[2/4] Loaded {len(pbp):,} PBP rows across {pbp['match_id'].nunique()} matches "
        f"({TARGET_SEASONS[0]}-{TARGET_SEASONS[-1]}) in {time.time() - t0:.1f}s."
    )
    return pbp, matches_meta


def write_browser_safe_parquet(df: pd.DataFrame, path: Path) -> Tuple[int, int]:
    """Cast strictly to browser-safe Arrow types (ZERO int64/uint64, ZERO NaN/Inf) and write Snappy."""
    fields = []
    arrays = []
    for col in df.columns:
        s = df[col]
        if pd.api.types.is_bool_dtype(s):
            arr = pa.array(s.fillna(False).to_numpy(dtype=bool), type=pa.bool_())
            fields.append(pa.field(col, pa.bool_()))
        elif pd.api.types.is_integer_dtype(s):
            arr = pa.array(s.fillna(0).to_numpy(dtype=np.int32), type=pa.int32())
            fields.append(pa.field(col, pa.int32()))
        elif pd.api.types.is_float_dtype(s):
            vals = s.to_numpy(dtype=np.float64)
            if not np.all(np.isfinite(vals)):
                bad = int(np.sum(~np.isfinite(vals)))
                raise ValueError(f"Non-finite values ({bad}) detected in {path.name}.{col}")
            if col in ("x", "y", "goal_dist_m", "avg_shot_dist_m"):
                decimals = 1
            elif col in ("epv_before", "delta_epv", "play_wpa_pp", "comeback_pp", "total_abs_wpa_pp",
                         "max_play_wpa_pp", "xg_pts", "exp_goals", "goal_acc_diff", "total_epv",
                         "total_wpa_pp", "clutch_wpa_pp"):
                decimals = 2
            else:
                decimals = 4
            arr = pa.array(np.round(vals, decimals).astype(np.float32), type=pa.float32())
            fields.append(pa.field(col, pa.float32()))
        else:
            vals = s.fillna("").astype(str).tolist()
            arr = pa.array(vals, type=pa.string())
            fields.append(pa.field(col, pa.string()))
        arrays.append(arr)

    table = pa.Table.from_arrays(arrays, schema=pa.schema(fields))
    path.parent.mkdir(parents=True, exist_ok=True)
    pq.write_table(
        table,
        str(path),
        compression="SNAPPY",
        use_dictionary=True,
        write_statistics=True,
    )
    return len(df), path.stat().st_size


def verify_parquet_file(path: Path) -> dict:
    """Hard schema & integrity check: zero int64/uint64, zero NaN/Inf, SNAPPY codec."""
    pf = pq.ParquetFile(str(path))
    tbl = pf.read()
    codecs = set()
    for rg in range(pf.num_row_groups):
        row_grp = pf.metadata.row_group(rg)
        for c in range(row_grp.num_columns):
            codecs.add(row_grp.column(c).compression)

    int64_cols = []
    non_finite_cols = {}
    schema_cols = []
    for field in tbl.schema:
        tstr = str(field.type)
        schema_cols.append(f"{field.name}:{tstr}")
        if tstr in ("int64", "uint64"):
            int64_cols.append(field.name)
        if pa.types.is_floating(field.type):
            arr = tbl[field.name].to_numpy(zero_copy_only=False)
            bad = int(np.sum(~np.isfinite(arr)))
            if bad > 0:
                non_finite_cols[field.name] = bad

    if int64_cols:
        raise AssertionError(f"{path.name}: forbidden int64/uint64 columns: {int64_cols}")
    if non_finite_cols:
        raise AssertionError(f"{path.name}: NaN/Inf detected: {non_finite_cols}")
    if not codecs.issubset({"SNAPPY"}):
        raise AssertionError(f"{path.name}: unexpected codecs {codecs}")

    return {
        "file": path.name,
        "rows": tbl.num_rows,
        "bytes": path.stat().st_size,
        "codecs": sorted(codecs),
        "int64_cols": 0,
        "non_finite": 0,
        "schema": schema_cols,
    }


def upload_to_r2(out_dir: Path, files: List[str]) -> List[dict]:
    """Upload all verified parquets to Cloudflare R2 and verify live HTTP 200 + byte-exact schema."""
    results = []
    for fname in files:
        fpath = out_dir / fname
        obj_key = f"{R2_BUCKET}/{R2_PREFIX}/{fname}"
        if os.name == "nt":
            cmd = [
                "powershell", "-NoProfile", "-Command",
                f"wrangler r2 object put '{obj_key}' --file '{fpath}' "
                f"--content-type 'application/octet-stream' "
                f"--cache-control '{R2_CACHE_CONTROL}' --remote",
            ]
        else:
            cmd = [
                "wrangler", "r2", "object", "put", obj_key,
                "--file", str(fpath),
                "--remote",
                "--content-type", "application/octet-stream",
                "--cache-control", R2_CACHE_CONTROL,
            ]
        print(f"  [R2 PUT] {obj_key} ({fpath.stat().st_size:,} bytes)...")
        last_res = None
        for attempt in range(1, 4):
            last_res = subprocess.run(cmd, capture_output=True, text=True)
            if last_res.returncode == 0:
                break
            if attempt < 3:
                wait_s = 2 ** attempt
                print(f"  [WARN] wrangler put attempt {attempt}/3 failed for {fname}; retrying in {wait_s}s...")
                time.sleep(wait_s)
        if last_res is None or last_res.returncode != 0:
            raise RuntimeError(
                f"wrangler put failed for {fname} after 3 attempts:\n"
                f"{getattr(last_res, 'stdout', '')}\n{getattr(last_res, 'stderr', '')}"
            )

        # Verify byte-exact upload + schema against R2 public URL (cache-busted so a warm 5-min edge cache doesn't mask fresh bytes)
        pub_url = f"{R2_PUBLIC_BASE}/{fname}"
        verify_url = f"{pub_url}?cb={int(time.time())}"
        req = urllib.request.Request(
            verify_url,
            method="GET",
            headers={"User-Agent": "torp-explorer-verify/1.0", "Cache-Control": "no-cache"},
        )
        with urllib.request.urlopen(req, timeout=30) as resp:
            status = resp.status
            cc = resp.headers.get("Cache-Control", "")
            body = resp.read()
        if status != 200:
            raise RuntimeError(f"Public URL {pub_url} returned HTTP {status}")
        if len(body) != fpath.stat().st_size:
            raise RuntimeError(f"Size mismatch for {pub_url}: local={fpath.stat().st_size} remote={len(body)}")

        buf = pa.BufferReader(body)
        pf = pq.ParquetFile(buf)
        tbl = pf.read()
        n_int64 = sum(1 for f in tbl.schema if str(f.type) in ("int64", "uint64"))
        n_bad = 0
        for f in tbl.schema:
            if pa.types.is_floating(f.type):
                n_bad += int(np.sum(~np.isfinite(tbl[f.name].to_numpy(zero_copy_only=False))))
        assert n_int64 == 0 and n_bad == 0, f"Remote verification failed for {pub_url}"

        print(
            f"  [LIVE OK] {pub_url} -> HTTP {status} | {tbl.num_rows:,} rows | {len(body):,} B | "
            f"CC='{cc}' | 0 int64 | 0 NaN/Inf"
        )
        results.append({
            "url": pub_url,
            "http_status": status,
            "cache_control": cc,
            "rows": tbl.num_rows,
            "bytes": len(body),
            "cols": len(tbl.schema),
        })
    return results


def main() -> None:
    parser = argparse.ArgumentParser(description="Build AFL Stathead Play, Shot & Match Explorer R2 Parquets")
    parser.add_argument("--data-dir", default=DEFAULT_DATA_DIR, help="Directory with torpdata parquet cache")
    parser.add_argument("--out-dir", default=DEFAULT_OUT_DIR, help="Output directory for explorer parquets")
    parser.add_argument("--upload", action="store_true", help="Upload to Cloudflare R2 and verify live HTTP 200")
    args = parser.parse_args()

    t_start = time.time()
    data_dir = Path(args.data_dir)
    out_dir = Path(args.out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    # 1. Fit leak-free Structural Brownian WP model on 2021-2024
    wp_params = fit_structural_wp_model(data_dir)

    # 2. Load 2025-2026 PBP & match metadata
    pbp, matches_meta = load_target_data(data_dir)

    print("[3/4] Computing clean EPV, Structural WP/WPA, play types, and canonical oval coords...")
    n = len(pbp)

    # Team perspective & scoreboard before play
    is_home = (pbp["home"].to_numpy() == 1)
    sgn = np.where(is_home, 1.0, -1.0)
    home_pts = pbp["home_points"].to_numpy(dtype=np.int32)
    away_pts = pbp["away_points"].to_numpy(dtype=np.int32)
    m_home = (home_pts - away_pts).astype(np.float64)

    score_team_before = np.where(is_home, home_pts, away_pts).astype(np.int32)
    score_opp_before = np.where(is_home, away_pts, home_pts).astype(np.int32)
    score_diff_before = (score_team_before - score_opp_before).astype(np.int32)

    pbp["is_home"] = is_home
    pbp["team"] = np.where(is_home, pbp["home_team"], pbp["away_team"])
    pbp["opp_team"] = np.where(is_home, pbp["away_team"], pbp["home_team"])
    pbp["score_team_before"] = score_team_before
    pbp["score_opp_before"] = score_opp_before
    pbp["score_diff_before"] = score_diff_before

    # Shots & outcomes
    is_shot = pbp["is_shot"].to_numpy(dtype=bool)
    pts_shot = pbp["points_shot"].fillna(-1.0).to_numpy(dtype=np.float64)
    is_goal = is_shot & (pts_shot == 6.0)
    is_behind = is_shot & (pts_shot == 1.0)
    is_miss = is_shot & (~is_goal) & (~is_behind)

    shot_outcome = np.where(
        is_goal, "Goal",
        np.where(is_behind, "Behind", np.where(is_miss, "Miss", "")),
    )
    pbp["is_goal"] = is_goal
    pbp["shot_outcome"] = shot_outcome

    # Clean shot xG (goal_prob) and xScore (expected points) — 0.0 for non-shots
    xg_val = np.where(is_shot, np.clip(pbp["goal_prob"].fillna(0.0).to_numpy(dtype=np.float64), 0.0, 1.0), 0.0)
    xscore_val = np.where(is_shot, np.clip(pbp["xscore"].fillna(0.0).to_numpy(dtype=np.float64), 0.0, 6.0), 0.0)
    pbp["xg"] = xg_val
    pbp["xscore"] = xscore_val

    # Clean EPV before & delta_epv:
    # Fix quarter-ending shots (where raw delta_epv omitted +6/+1) & post-goal 6-6-6 free-kick bleed!
    exp_pts = np.clip(pbp["exp_pts"].fillna(0.0).to_numpy(dtype=np.float64), -6.0, 5.999)
    raw_depv = pbp["raw_delta_epv"].fillna(0.0).to_numpy(dtype=np.float64)

    mids = pbp["match_id"].to_numpy()
    periods = pbp["period"].to_numpy(dtype=np.int32)
    is_last_in_match = np.concatenate([mids[:-1] != mids[1:], [True]])
    is_last_in_period = np.concatenate([(mids[:-1] != mids[1:]) | (periods[:-1] != periods[1:]), [True]])

    delta_epv = raw_depv.copy()
    # Every Goal converts live exp_pts into +6 points at a neutral centre bounce (exp_pts_after = 0)
    delta_epv = np.where(is_goal, 6.0 - exp_pts, delta_epv)
    # Quarter-ending Behind/Miss: exact realised score minus exp_pts
    delta_epv = np.where(is_behind & is_last_in_period, 1.0 - exp_pts, delta_epv)
    delta_epv = np.where(is_miss & is_last_in_period, 0.0 - exp_pts, delta_epv)

    pbp["epv_before"] = exp_pts
    pbp["delta_epv"] = delta_epv

    # Structural Brownian-motion WP & WPA
    r_sec = pbp["rem_sec"].to_numpy(dtype=np.float64)
    pm_ev = pbp["pred_margin"].to_numpy(dtype=np.float64)
    wp_home = eval_home_wp(wp_params, m_home + exp_pts * sgn, r_sec, pm_ev)

    final_diff = (pbp["final_home_score"] - pbp["final_away_score"]).to_numpy(dtype=np.float64)
    term_wp_home = np.where(final_diff > 0, 1.0, np.where(final_diff < 0, 0.0, 0.5))

    wp_home_next = np.empty_like(wp_home)
    wp_home_next[:-1] = wp_home[1:]
    # Non-shot final siren play: siren ended game -> wpa = 0
    wp_home_next[is_last_in_match] = wp_home[is_last_in_match]

    # Exact post-goal centre-bounce WP (strictly >= wp_before since exp_pts < 6!)
    wp_home_post_goal = eval_home_wp(wp_params, m_home + 6.0 * sgn, r_sec, pm_ev)
    wp_home_post_behind = eval_home_wp(wp_params, m_home + 1.0 * sgn, r_sec, pm_ev)
    wp_home_post_miss = eval_home_wp(wp_params, m_home, r_sec, pm_ev)

    team_won_or_tied = (sgn * final_diff) >= 0
    team_diff_before = score_diff_before.astype(np.float64)

    # 1. Non-terminal goals -> exact post-goal centre-bounce state
    wp_home_next = np.where(is_goal & (~is_last_in_match), wp_home_post_goal, wp_home_next)
    # 2. Terminal goals: winning/tying -> exact terminal outcome; consolation -> post-goal model WP (>= wp_before)
    wp_home_next = np.where(is_goal & is_last_in_match & team_won_or_tied, term_wp_home, wp_home_next)
    wp_home_next = np.where(is_goal & is_last_in_match & (~team_won_or_tied), wp_home_post_goal, wp_home_next)
    # 3. Terminal behinds:
    #    - Trailing or tied before shot -> exact terminal outcome (either won/tied or lost by missing goal)
    #    - Already leading before shot -> model post-behind WP (no fake +22pp siren jump!)
    wp_home_next = np.where(is_behind & is_last_in_match & (team_diff_before <= 0), term_wp_home, wp_home_next)
    wp_home_next = np.where(is_behind & is_last_in_match & (team_diff_before > 0), wp_home_post_behind, wp_home_next)
    # 4. Terminal misses:
    #    - Trailing or tied before shot -> exact terminal outcome (negative WPA)
    #    - Already leading before shot -> model post-miss WP (negative since threat vanished, no fake +22pp!)
    wp_home_next = np.where(is_miss & is_last_in_match & (team_diff_before <= 0), term_wp_home, wp_home_next)
    wp_home_next = np.where(is_miss & is_last_in_match & (team_diff_before > 0), wp_home_post_miss, wp_home_next)

    wp_before = np.clip(np.where(is_home, wp_home, 1.0 - wp_home), 0.0, 1.0)
    wp_after = np.clip(np.where(is_home, wp_home_next, 1.0 - wp_home_next), 0.0, 1.0)
    play_wpa_pp = (wp_after - wp_before) * 100.0

    pbp["wp_before"] = wp_before
    pbp["wp_after"] = wp_after
    pbp["play_wpa_pp"] = play_wpa_pp
    pbp["_wp_home"] = wp_home
    pbp["_wp_home_next"] = wp_home_next

    # OOS calibration stats
    non_draw = final_diff != 0
    y_oos = (final_diff[non_draw] > 0).astype(np.float64)
    p_oos = np.clip(wp_home[non_draw], 1e-7, 1.0 - 1e-7)
    oos_ll = float(-np.mean(y_oos * np.log(p_oos) + (1.0 - y_oos) * np.log(1.0 - p_oos)))
    oos_brier = float(np.mean((y_oos - p_oos) ** 2))
    print(f"      2025-2026 OOS Structural WP: logloss={oos_ll:.5f} | brier={oos_brier:.5f}")

    # Canonical AFL oval coordinates: x in [-80, +80], y in [-68, +68], attacking right toward (+80, 0)
    vl = np.maximum(pbp["venue_length"].fillna(CANONICAL_OVAL_LENGTH).to_numpy(dtype=np.float64), 100.0)
    vw = np.maximum(pbp["venue_width"].fillna(CANONICAL_OVAL_WIDTH).to_numpy(dtype=np.float64), 90.0)
    x_raw = pbp["x_raw"].fillna(0.0).to_numpy(dtype=np.float64)
    y_raw = pbp["y_raw"].fillna(0.0).to_numpy(dtype=np.float64)
    gx_vals = pbp["goal_x"].to_numpy(dtype=np.float64)
    gx_raw = np.where(np.isfinite(gx_vals), gx_vals, vl / 2.0 - x_raw)

    x_std = np.clip(x_raw * (CANONICAL_OVAL_LENGTH / vl), -80.0, 80.0)
    y_std = np.clip(y_raw * (CANONICAL_OVAL_WIDTH / vw), -68.0, 68.0)
    goal_dist_m = np.sqrt(np.maximum(0.0, gx_raw) ** 2 + y_raw ** 2)

    pbp["x"] = x_std
    pbp["y"] = y_std
    pbp["goal_dist_m"] = goal_dist_m

    # Inside-50 detection (geometric entry from outside 50m arc into attacking 50m arc within same period)
    next_tid = np.empty(n, dtype=object)
    next_tid[:-1] = pbp["team_id_mdl"].to_numpy()[1:]
    next_tid[-1] = ""
    next_gx = np.empty(n, dtype=np.float64)
    next_gx[:-1] = gx_raw[1:]
    next_gx[-1] = 999.0
    next_x = np.empty(n, dtype=np.float64)
    next_x[:-1] = x_raw[1:]
    next_x[-1] = 999.0
    next_y = np.empty(n, dtype=np.float64)
    next_y[:-1] = y_raw[1:]
    next_y[-1] = 999.0

    cur_tid = pbp["team_id_mdl"].to_numpy()
    same_team_next = (next_tid == cur_tid) & (~is_last_in_period)
    opp_team_next = (next_tid != cur_tid) & (~is_last_in_period)
    next_dist_same = np.sqrt(np.maximum(0.0, next_gx) ** 2 + next_y ** 2)
    next_dist_opp_d50 = np.sqrt(np.maximum(0.0, vl / 2.0 + next_x) ** 2 + next_y ** 2)

    desc = pbp["description"].to_numpy()
    is_disp = np.isin(desc, ["Kick", "Handball", "Ground Kick"])
    is_i50 = (
        (~is_shot)
        & is_disp
        & (goal_dist_m > 50.0)
        & ((same_team_next & (next_dist_same <= 50.0)) | (opp_team_next & (next_dist_opp_d50 <= 50.0)))
    )

    # Clearance detection: first disposal of a stoppage chain (centreBounce / ballUp / throwIn)
    is_stoppage_chain = pbp["initial_state"].isin(["centreBounce", "ballUp", "throwIn"]).to_numpy()
    chain_keys = pbp["match_id"].astype(str) + "_" + pbp["chain_number"].astype(str)
    # Mark first disposal in each stoppage chain
    pbp["_is_stop_disp"] = is_stoppage_chain & is_disp
    first_disp_mask = np.zeros(n, dtype=bool)
    stop_disp_idx = np.flatnonzero(pbp["_is_stop_disp"].to_numpy())
    if len(stop_disp_idx) > 0:
        seen_chains = set()
        ck_arr = chain_keys.to_numpy()
        for idx_i in stop_disp_idx:
            ck = ck_arr[idx_i]
            if ck not in seen_chains:
                seen_chains.add(ck)
                first_disp_mask[idx_i] = True
    is_clearance = (~is_shot) & (~is_i50) & first_disp_mask

    is_cmark = (desc == "Contested Mark")
    is_turnover = (~is_shot) & (~is_i50) & (
        (is_disp & (pbp["team_change"].fillna(1.0).to_numpy() < 0))
        | (desc == "Out On Full After Kick")
    )
    is_free = np.char.startswith(desc.astype(str), "Free ")
    is_mark = np.isin(desc, ["Uncontested Mark", "Mark On Lead"])
    is_ground_ball = np.isin(desc, [
        "Hard Ball Get", "Hard Ball Get Crumb", "Ruck Hard Ball Get",
        "Loose Ball Get", "Loose Ball Get Crumb", "Gather",
        "Gather From Hitout", "Gather from Opposition", "Contested Knock On", "Knock On",
    ])

    play_type = np.where(
        is_shot, "Shot",
        np.where(
            is_i50, "Inside 50",
            np.where(
                is_cmark, "Contested Mark",
                np.where(
                    is_clearance, "Clearance",
                    np.where(
                        is_turnover, "Turnover",
                        np.where(
                            is_free, "Free Kick",
                            np.where(
                                is_mark, "Mark",
                                np.where(is_ground_ball, "Ground Ball", "Disposal"),
                            ),
                        ),
                    ),
                ),
            ),
        ),
    )
    pbp["play_type"] = play_type
    pbp["is_clutch"] = (periods == 4) & (np.abs(score_diff_before) <= 12)

    # Hard perspective sanity checks on ALL 10,940 goals!
    g_mask = is_goal
    n_goals_total = int(np.sum(g_mask))
    n_neg_wpa_goals = int(np.sum(play_wpa_pp[g_mask] < -1e-6))
    n_neg_epv_goals = int(np.sum(delta_epv[g_mask] <= 0.0))
    assert n_neg_wpa_goals == 0, f"FAILED: {n_neg_wpa_goals} goals have negative play_wpa_pp!"
    assert n_neg_epv_goals == 0, f"FAILED: {n_neg_epv_goals} goals have non-positive delta_epv!"
    assert float(wp_before.min()) >= 0.0 and float(wp_before.max()) <= 1.0
    assert float(wp_after.min()) >= 0.0 and float(wp_after.max()) <= 1.0
    print(
        f"      [PASS] Goals perspective check: {n_goals_total:,} goals | "
        f"0 negative WPA | 0 negative delta_epv | WP strictly in [0, 1]"
    )

    # Restrict to real player actions (exclude umpire Centre Bounce / Ball Up Call / Out of Bounds)
    is_player_play = (~pbp["description"].isin(UMPIRE_DESCRIPTIONS)) & (pbp["player_id"].str.len() > 0)
    pbp_players = pbp[is_player_play].copy()

    # ------------------------------------------------------------------
    # TABLE 1: afl_explorer_plays.parquet (ALL shots + high-signal plays <= 3.5 MB)
    # ------------------------------------------------------------------
    abs_depv = np.abs(pbp_players["delta_epv"].to_numpy(dtype=np.float64))
    abs_wpa = np.abs(pbp_players["play_wpa_pp"].to_numpy(dtype=np.float64))
    pt_p = pbp_players["play_type"].to_numpy()

    dist_p = pbp_players["goal_dist_m"].to_numpy(dtype=np.float64)
    keep_mask = (
        pbp_players["is_shot"].to_numpy(dtype=bool)
        | ((pt_p == "Inside 50") & ((abs_depv >= FILTER_I50_DEPV) | (abs_wpa >= FILTER_I50_WPA_PP)))
        | ((pt_p == "Contested Mark") & ((dist_p <= FILTER_CMARK_DIST_M) | (abs_depv >= FILTER_CMARK_DEPV) | (abs_wpa >= FILTER_CMARK_WPA_PP)))
        | ((pt_p == "Clearance") & ((abs_depv >= FILTER_CLEARANCE_DEPV) | (abs_wpa >= FILTER_CLEARANCE_WPA_PP)))
        | (abs_depv >= FILTER_ABS_DEPV)
        | (abs_wpa >= FILTER_ABS_WPA_PP)
    )
    plays_sub = pbp_players[keep_mask].copy()
    plays_sub["play_id"] = plays_sub["match_id"].str.replace("CD_M", "", regex=False) + "_" + plays_sub["display_order"].astype(str)
    plays_sub["clock_str"] = [
        _format_clock(p, s) for p, s in zip(plays_sub["period"], plays_sub["period_secs"])
    ]

    plays_sub = plays_sub.sort_values(
        ["season", "round_num", "match_id", "period", "period_secs", "display_order"],
        kind="mergesort",
    ).reset_index(drop=True)

    t_plays = plays_sub[[
        "play_id", "match_id", "match_date", "season", "round_num", "round_label", "venue",
        "period", "period_secs", "clock_str",
        "player_id", "player_name", "team", "opp_team", "is_home",
        "play_type", "shot_outcome", "is_shot", "is_goal", "is_clutch",
        "x", "y", "goal_dist_m",
        "score_team_before", "score_opp_before", "score_diff_before",
        "xg", "xscore", "epv_before", "delta_epv",
        "wp_before", "wp_after", "play_wpa_pp",
    ]].copy()

    # ------------------------------------------------------------------
    # TABLE 2: afl_explorer_matches.parquet (all 434 matches)
    # ------------------------------------------------------------------
    # Pre-match opening home WP at (m=0, rem_sec=4800, pred_margin)
    open_hwp_arr = eval_home_wp(
        wp_params,
        np.zeros(len(matches_meta), dtype=np.float64),
        np.full(len(matches_meta), AFL_PLAY_GAME_SECONDS, dtype=np.float64),
        matches_meta["pred_margin"].to_numpy(dtype=np.float64),
    )
    open_hwp_map = dict(zip(matches_meta["match_id"], open_hwp_arr))
    meta_map = matches_meta.set_index("match_id").to_dict(orient="index")

    match_rows = []
    for mid, grp in pbp.groupby("match_id", sort=False):
        m = meta_map[mid]
        hs = int(m["final_home_score"])
        as_ = int(m["final_away_score"])
        ht = str(m["home_team"])
        at = str(m["away_team"])
        kh_wp = float(open_hwp_map[mid])

        vh_traj = np.concatenate(([kh_wp], grp["_wp_home"].to_numpy(dtype=np.float64), grp["_wp_home_next"].to_numpy(dtype=np.float64)))
        if hs > as_:
            winner = ht
            min_w_wp = float(np.min(vh_traj))
            comeback_pp = max(0.0, (1.0 - min_w_wp) * 100.0)
            upset_flag = bool(kh_wp < 0.35)
        elif as_ > hs:
            winner = at
            min_w_wp = float(np.min(1.0 - vh_traj))
            comeback_pp = max(0.0, (1.0 - min_w_wp) * 100.0)
            upset_flag = bool((1.0 - kh_wp) < 0.35)
        else:
            winner = "Draw"
            min_w_wp = float(min(np.min(vh_traj), np.min(1.0 - vh_traj)))
            comeback_pp = max(0.0, (0.5 - min_w_wp) * 100.0)
            upset_flag = False

        # Player plays in this match for excitement & max play
        p_grp = grp[(~grp["description"].isin(UMPIRE_DESCRIPTIONS)) & (grp["player_id"].str.len() > 0)]
        wpa_vals = p_grp["play_wpa_pp"].to_numpy(dtype=np.float64)
        abs_wpa_m = np.abs(wpa_vals)
        max_idx = int(np.argmax(abs_wpa_m))
        mr = p_grp.iloc[max_idx]
        clk = _format_clock(int(mr["period"]), int(mr["period_secs"]))
        ev_word = str(mr["shot_outcome"]) if bool(mr["is_shot"]) else str(mr["play_type"])
        max_label = f"{clk} {mr['player_name']} ({ev_word}, {float(mr['play_wpa_pp']):+.1f}pp)"

        match_rows.append({
            "match_id": str(mid),
            "match_date": str(m["match_date"]),
            "season": int(m["season"]),
            "round_num": int(m["round_num"]),
            "round_label": str(m["round_label"]),
            "venue": str(m["venue"]),
            "home_team": ht,
            "away_team": at,
            "home_score": hs,
            "away_score": as_,
            "winner": winner,
            "margin": abs(hs - as_),
            "total_shots": int(grp["is_shot"].sum()),
            "total_goals": int(grp["is_goal"].sum()),
            "min_winner_wp": min_w_wp,
            "comeback_pp": comeback_pp,
            "total_abs_wpa_pp": float(np.sum(abs_wpa_m)),
            "max_play_wpa_pp": float(mr["play_wpa_pp"]),
            "max_play_label": max_label,
            "upset_flag": upset_flag,
        })

    t_matches = (
        pd.DataFrame(match_rows)
        .sort_values(["match_date", "match_id"], ascending=[False, False])
        .reset_index(drop=True)
    )

    # ------------------------------------------------------------------
    # TABLE 3: afl_explorer_players.parquet (aggregated across ALL 2025-2026 PBP plays)
    # ------------------------------------------------------------------
    pbp_players["_is_behind"] = (pbp_players["shot_outcome"] == "Behind").astype(np.int32)
    pbp_players["_clutch_wpa"] = np.where(pbp_players["is_clutch"], pbp_players["play_wpa_pp"], 0.0)
    pbp_players["_shot_dist_sum"] = np.where(pbp_players["is_shot"], pbp_players["goal_dist_m"], 0.0)

    # Most recent club & cleanest player name per player_id
    p_recent = pbp_players.sort_values(["match_date", "match_id", "display_order"], ascending=[False, False, False])
    latest_team = p_recent.drop_duplicates("player_id").set_index("player_id")["team"]
    latest_name = p_recent.drop_duplicates("player_id").set_index("player_id")["player_name"]

    pl = (
        pbp_players.groupby("player_id", as_index=False)
        .agg(
            matches=("match_id", "nunique"),
            plays=("display_order", "size"),
            shots=("is_shot", "sum"),
            goals=("is_goal", "sum"),
            behinds=("_is_behind", "sum"),
            xg_pts=("xscore", "sum"),
            exp_goals=("xg", "sum"),
            total_epv=("delta_epv", "sum"),
            total_wpa_pp=("play_wpa_pp", "sum"),
            clutch_wpa_pp=("_clutch_wpa", "sum"),
            _shot_dist_sum=("_shot_dist_sum", "sum"),
        )
        .rename(columns={"player_id": "player_key"})
    )
    pl["player_name"] = pl["player_key"].map(latest_name)
    pl["team"] = pl["player_key"].map(latest_team)
    pl["goal_acc_diff"] = (6.0 * pl["goals"] + 1.0 * pl["behinds"]) - pl["xg_pts"]
    pl["avg_shot_dist_m"] = np.where(pl["shots"] > 0, pl["_shot_dist_sum"] / np.maximum(1, pl["shots"]), 0.0)

    t_players = (
        pl[[
            "player_key", "player_name", "team",
            "matches", "plays", "shots", "goals", "behinds",
            "xg_pts", "exp_goals", "goal_acc_diff",
            "total_epv", "total_wpa_pp", "clutch_wpa_pp", "avg_shot_dist_m",
        ]]
        .sort_values("total_wpa_pp", ascending=False)
        .reset_index(drop=True)
    )

    # ------------------------------------------------------------------
    # Write & Verify all 3 Browser-Safe Snappy Parquets
    # ------------------------------------------------------------------
    print("[4/4] Writing & verifying 3 browser-safe Snappy Parquets...")
    tables = [
        ("afl_explorer_plays.parquet", t_plays),
        ("afl_explorer_matches.parquet", t_matches),
        ("afl_explorer_players.parquet", t_players),
    ]
    summary = []
    for fname, tbl_df in tables:
        fpath = out_dir / fname
        write_browser_safe_parquet(tbl_df, fpath)
        info = verify_parquet_file(fpath)
        summary.append(info)
        print(
            f"  [OK] {fname:32s} | rows={info['rows']:7,d} | "
            f"size={info['bytes']/1024:7.1f} KB ({info['bytes']:,} B) | cols={len(info['schema'])}"
        )

    plays_bytes = summary[0]["bytes"]
    assert plays_bytes <= 3_500_000, f"afl_explorer_plays.parquet ({plays_bytes:,} B) exceeds 3.5 MB limit!"
    print(f"  [PASS] afl_explorer_plays.parquet is {plays_bytes/1e6:.2f} MB (<= 3.5 MB target)!")

    # Detailed sanity report
    print("\n=== PLAY FILTER & COORDINATE SUMMARY ===")
    print(f"  Seasons: {TARGET_SEASONS[0]}-{TARGET_SEASONS[-1]} ({len(t_matches)} matches)")
    print(f"  Date range: {t_matches['match_date'].min()} .. {t_matches['match_date'].max()}")
    print(
        f"  Filter rule: ALL shots ({int(t_plays['is_shot'].sum()):,}) "
        f"OR (Inside 50 & (|delta_epv|>={FILTER_I50_DEPV} or |wpa_pp|>={FILTER_I50_WPA_PP})) "
        f"OR (Contested Mark & (dist<={FILTER_CMARK_DIST_M}m or |delta_epv|>={FILTER_CMARK_DEPV} or |wpa_pp|>={FILTER_CMARK_WPA_PP})) "
        f"OR (Clearance & (|delta_epv|>={FILTER_CLEARANCE_DEPV} or |wpa_pp|>={FILTER_CLEARANCE_WPA_PP})) "
        f"OR |delta_epv|>={FILTER_ABS_DEPV} OR |wpa_pp|>={FILTER_ABS_WPA_PP}"
    )
    print(f"  Play types: {t_plays['play_type'].value_counts().to_dict()}")
    print(f"  Coords: x=[{t_plays['x'].min():.1f}, {t_plays['x'].max():.1f}], y=[{t_plays['y'].min():.1f}, {t_plays['y'].max():.1f}]")
    print(f"  Shot coords: x=[{t_plays.loc[t_plays['is_shot'], 'x'].min():.1f}, {t_plays.loc[t_plays['is_shot'], 'x'].max():.1f}], "
          f"y=[{t_plays.loc[t_plays['is_shot'], 'y'].min():.1f}, {t_plays.loc[t_plays['is_shot'], 'y'].max():.1f}]")

    print("\n=== TOP 10 POSITIVE WPA PLAYS ===")
    for rank, r in enumerate(t_plays.sort_values("play_wpa_pp", ascending=False).head(10).itertuples(index=False), 1):
        tag = r.shot_outcome if r.is_shot else r.play_type
        print(
            f"  #{rank:2d} | {r.play_wpa_pp:+6.2f} pp (WP {r.wp_before*100:4.1f}%->{r.wp_after*100:5.1f}%) | "
            f"{r.match_date} {r.round_label:3s} | {r.team} vs {r.opp_team} | {r.clock_str} {r.player_name} "
            f"({tag}, dEPV={r.delta_epv:+.2f}, score {r.score_team_before}-{r.score_opp_before})"
        )

    print("\n=== TOP 5 NEGATIVE WPA PLAYS ===")
    for rank, r in enumerate(t_plays.sort_values("play_wpa_pp", ascending=True).head(5).itertuples(index=False), 1):
        tag = r.shot_outcome if r.is_shot else r.play_type
        print(
            f"  #{rank:2d} | {r.play_wpa_pp:+6.2f} pp (WP {r.wp_before*100:4.1f}%->{r.wp_after*100:5.1f}%) | "
            f"{r.match_date} {r.round_label:3s} | {r.team} vs {r.opp_team} | {r.clock_str} {r.player_name} "
            f"({tag}, dEPV={r.delta_epv:+.2f}, score {r.score_team_before}-{r.score_opp_before})"
        )

    print("\n=== TOP 5 COMEBACK MATCHES ===")
    for rank, r in enumerate(t_matches.sort_values("comeback_pp", ascending=False).head(5).itertuples(index=False), 1):
        print(
            f"  #{rank} | {r.match_date} {r.round_label:3s} | {r.home_team} {r.home_score}-{r.away_score} {r.away_team} | "
            f"minW={r.min_winner_wp*100:4.1f}% comeback={r.comeback_pp:5.1f}pp | {r.max_play_label}"
        )

    print("\n=== TOP 10 PLAYERS BY TOTAL WPA (pp) ===")
    for rank, r in enumerate(t_players.head(10).itertuples(index=False), 1):
        print(
            f"  #{rank:2d} | {r.player_name:24s} ({r.team:25s}) | M={r.matches:2d} | "
            f"WPA={r.total_wpa_pp:+7.1f}pp (Clutch={r.clutch_wpa_pp:+6.1f}pp) | "
            f"EPV={r.total_epv:+7.1f} | G.B={r.goals:3d}.{r.behinds:<2d} (xPts={r.xg_pts:5.1f}, acc={r.goal_acc_diff:+5.1f})"
        )

    meta_out = {
        "built_at_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "elapsed_sec": round(time.time() - t_start, 2),
        "seasons": list(TARGET_SEASONS),
        "train_seasons": list(TRAIN_SEASONS),
        "wp_model": wp_params,
        "oos_metrics": {"logloss": round(oos_ll, 5), "brier": round(oos_brier, 5)},
        "play_filter": {
            "all_shots": True,
            "i50_abs_depv_min": FILTER_I50_DEPV,
            "i50_abs_wpa_pp_min": FILTER_I50_WPA_PP,
            "contested_mark_goal_dist_max_m": FILTER_CMARK_DIST_M,
            "contested_mark_abs_depv_min": FILTER_CMARK_DEPV,
            "contested_mark_abs_wpa_pp_min": FILTER_CMARK_WPA_PP,
            "clearance_abs_depv_min": FILTER_CLEARANCE_DEPV,
            "clearance_abs_wpa_pp_min": FILTER_CLEARANCE_WPA_PP,
            "other_abs_depv_min": FILTER_ABS_DEPV,
            "other_abs_wpa_pp_min": FILTER_ABS_WPA_PP,
        },
        "oval_coords": {
            "canonical_length_m": CANONICAL_OVAL_LENGTH,
            "canonical_width_m": CANONICAL_OVAL_WIDTH,
            "x_bounds": [-80.0, 80.0],
            "y_bounds": [-68.0, 68.0],
            "attacking_goal": [80.0, 0.0],
            "defending_goal": [-80.0, 0.0],
            "direction": "attacking right (+X)",
        },
        "files": summary,
    }

    if args.upload:
        print("\n[UPLOAD] Publishing 3 verified Parquets to Cloudflare R2...")
        upload_results = upload_to_r2(out_dir, [t[0] for t in tables])
        meta_out["r2_upload"] = upload_results

    summary_path = out_dir / "build_summary.json"
    summary_path.write_text(json.dumps(meta_out, indent=2), encoding="utf-8")
    print(f"\nDone in {time.time() - t_start:.1f}s. Summary saved to {summary_path}")


if __name__ == "__main__":
    main()
