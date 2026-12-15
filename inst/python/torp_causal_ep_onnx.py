"""Standalone ONNXRuntime scorer for TorpCausalEP v2 (AFL possession-chain Transformer).

Requires only: numpy, pandas, onnxruntime (no PyTorch dependency).
Called from R via `score_torp_causal_ep_onnx()` or directly from CLI:
  python torp_causal_ep_onnx.py --input in.csv --output out.csv --model torp_causal_ep_v2.onnx --meta torp_causal_ep_v2_meta.json
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path

import numpy as np
import onnxruntime as ort
import pandas as pd


def _softmax(x: np.ndarray) -> np.ndarray:
    z = x - np.max(x, axis=-1, keepdims=True)
    e = np.exp(z)
    return e / np.sum(e, axis=-1, keepdims=True)


def score_dataframe(df: pd.DataFrame, model_path: Path, meta_path: Path, blend_weight: float = 0.61) -> pd.DataFrame:
    meta = json.loads(meta_path.read_text(encoding="utf-8"))
    max_len = int(meta["max_len"])
    prob_cols = meta["prob_cols"]
    ep_weights = np.array(meta["ep_weights"], dtype=np.float32)
    desc_vocab = meta["desc_vocab"]
    pos_vocab = meta["pos_vocab"]
    disp_vocab = meta["disp_vocab"]

    work = df.copy()
    work["_orig_row_id"] = np.arange(len(work))
    work = work.sort_values(["match_id", "chain_number", "display_order"]).reset_index(drop=True)

    for col in ("description", "player_position", "disposal"):
        if col not in work.columns:
            work[col] = "UNK"
        work[col] = work[col].astype(object).fillna("UNK").astype(str)

    desc_id = work["description"].map(desc_vocab).fillna(0).astype(np.int64).values
    pos_id = work["player_position"].map(pos_vocab).fillna(0).astype(np.int64).values
    disp_id = work["disposal"].map(disp_vocab).fillna(0).astype(np.int64).values

    same_chain = (
        (work["match_id"] == work["match_id"].shift(1))
        & (work["chain_number"] == work["chain_number"].shift(1))
    ).values

    def _num(col: str, default: float = 0.0) -> np.ndarray:
        if col not in work.columns:
            return np.full(len(work), default, dtype=np.float32)
        return pd.to_numeric(work[col], errors="coerce").fillna(default).values.astype(np.float32)

    x = _num("x", 0.0)
    y = _num("y", 0.0)
    gx = _num("goal_x", 80.0)
    psec = _num("period_seconds", 0.0)
    pdiff = _num("points_diff", 0.0)
    per = _num("period", 1.0)
    shot = _num("shot_at_goal", 0.0)
    thr = _num("throw_in", 0.0)
    if "team_id" in work.columns and "chain_team_id" in work.columns:
        same_tm = (work["team_id"].astype(str) == work["chain_team_id"].astype(str)).astype(np.float32).values
    else:
        same_tm = np.ones(len(work), dtype=np.float32)

    dx = np.where(same_chain, x - np.roll(x, 1), 0.0)
    dy = np.where(same_chain, y - np.roll(y, 1), 0.0)
    dt = np.where(same_chain, np.clip(psec - np.roll(psec, 1), 0.0, 60.0), 0.0)
    dist_move = np.hypot(dx, dy)
    speed = dist_move / (dt + 1.0)
    goal_dist = np.hypot(gx, y)
    goal_angle = np.arctan2(np.abs(y), np.maximum(1.0, gx))
    d_goal_dist = np.where(same_chain, np.roll(goal_dist, 1) - goal_dist, 0.0)
    tm_flip = np.where(same_chain, (same_tm != np.roll(same_tm, 1)).astype(np.float32), 0.0)

    chain_key = work["match_id"].astype(str) + "_" + work["chain_number"].astype(str)
    step_idx = work.groupby(chain_key, sort=False).cumcount().values.astype(np.float32)
    total_rem_sec = np.clip((4.0 - per) * 1800.0 + (1800.0 - psec), 0.0, 7200.0)

    num_feats = np.nan_to_num(
        np.stack([
            x / 85.0, y / 70.0, np.abs(y) / 70.0, gx / 160.0, goal_dist / 160.0, goal_angle / 1.6,
            dx / 60.0, dy / 50.0, dist_move / 60.0, d_goal_dist / 60.0, dt / 30.0, speed / 20.0,
            np.clip(step_idx, 0, 25) / 25.0, per / 4.0, psec / 1800.0, total_rem_sec / 7200.0,
            np.clip(pdiff, -60, 60) / 60.0, shot, thr, same_tm, tm_flip,
        ], axis=1).astype(np.float32),
        nan=0.0, posinf=0.0, neginf=0.0,
    )

    chain_ids = pd.factorize(chain_key, sort=False)[0]
    n_chains = int(chain_ids.max()) + 1 if len(chain_ids) > 0 else 0
    counts = np.bincount(chain_ids)
    starts = np.zeros(n_chains + 1, dtype=np.int64)
    np.cumsum(counts, out=starts[1:])

    # Sliding-window scoring so chains > max_len still score every single row!
    sess = ort.InferenceSession(str(model_path), providers=["CPUExecutionProvider"])
    probs_out = np.zeros((len(work), 5), dtype=np.float32)

    batch_num, batch_d, batch_p, batch_s, batch_targets = [], [], [], [], []
    BATCH_SZ = 256

    def _flush():
        if not batch_num:
            return
        B = len(batch_num)
        T = max_len
        xn = np.zeros((B, T, 21), dtype=np.float32)
        xd = np.zeros((B, T), dtype=np.int64)
        xp = np.zeros((B, T), dtype=np.int64)
        xs = np.zeros((B, T), dtype=np.int64)
        for bi in range(B):
            ln = batch_num[bi].shape[0]
            xn[bi, :ln] = batch_num[bi]
            xd[bi, :ln] = batch_d[bi]
            xp[bi, :ln] = batch_p[bi]
            xs[bi, :ln] = batch_s[bi]
        logits = sess.run(["logits"], {"x_num": xn, "x_desc": xd, "x_pos": xp, "x_disp": xs})[0]
        probs = _softmax(logits)
        for bi, (row_indices, tok_indices) in enumerate(batch_targets):
            probs_out[row_indices] = probs[bi, tok_indices]
        batch_num.clear(); batch_d.clear(); batch_p.clear(); batch_s.clear(); batch_targets.clear()

    for cid in range(n_chains):
        s, e = int(starts[cid]), int(starts[cid + 1])
        ln = e - s
        if ln <= max_len:
            batch_num.append(num_feats[s:e])
            batch_d.append(desc_id[s:e])
            batch_p.append(pos_id[s:e])
            batch_s.append(disp_id[s:e])
            batch_targets.append((np.arange(s, e), np.arange(0, ln)))
        else:
            # First max_len actions scored in one pass, then trailing rows via right-aligned windows
            batch_num.append(num_feats[s : s + max_len])
            batch_d.append(desc_id[s : s + max_len])
            batch_p.append(pos_id[s : s + max_len])
            batch_s.append(disp_id[s : s + max_len])
            batch_targets.append((np.arange(s, s + max_len), np.arange(0, max_len)))
            for r in range(s + max_len, e):
                w0 = r - max_len + 1
                batch_num.append(num_feats[w0 : r + 1])
                batch_d.append(desc_id[w0 : r + 1])
                batch_p.append(pos_id[w0 : r + 1])
                batch_s.append(disp_id[w0 : r + 1])
                batch_targets.append((np.array([r]), np.array([max_len - 1])))
        if len(batch_num) >= BATCH_SZ:
            _flush()
    _flush()

    res = pd.DataFrame({"_orig_row_id": work["_orig_row_id"].values})
    for j, c in enumerate(prob_cols):
        res[f"causal_{c}"] = probs_out[:, j]
    res["causal_exp_pts"] = probs_out @ ep_weights

    # Optional 61/39 logit ensemble blend if `torp` XGBoost probabilities are present!
    if all(c in work.columns for c in prob_cols) and 0.0 < blend_weight < 1.0:
        xgb_p = work[prob_cols].apply(pd.to_numeric, errors="coerce").values.astype(np.float32)
        valid = np.isfinite(xgb_p).all(axis=1)
        bl_p = probs_out.copy()
        if valid.any():
            xp_c = np.clip(xgb_p[valid], 1e-6, 1.0)
            xp_c /= xp_c.sum(axis=1, keepdims=True)
            tp_c = np.clip(probs_out[valid], 1e-6, 1.0)
            bl_lg = blend_weight * np.log(tp_c) + (1.0 - blend_weight) * np.log(xp_c)
            bl_p[valid] = _softmax(bl_lg)
        for j, c in enumerate(prob_cols):
            res[f"blend_{c}"] = bl_p[:, j]
        res["blend_exp_pts"] = bl_p @ ep_weights

    res = res.sort_values("_orig_row_id").drop(columns=["_orig_row_id"]).reset_index(drop=True)
    return res


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--input", required=True)
    ap.add_argument("--output", required=True)
    ap.add_argument("--model", required=True)
    ap.add_argument("--meta", required=True)
    ap.add_argument("--blend-weight", type=float, default=0.61)
    args = ap.parse_args()

    df = pd.read_csv(args.input)
    out = score_dataframe(df, Path(args.model), Path(args.meta), blend_weight=args.blend_weight)
    out.to_csv(args.output, index=False)


if __name__ == "__main__":
    main()
