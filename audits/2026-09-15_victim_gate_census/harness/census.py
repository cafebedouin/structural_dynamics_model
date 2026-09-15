#!/usr/bin/env python3
"""Victim-gate census over json_* legs. See ../PREREGISTRATION.md. Zero spend; reads JSON only.

Usage: .venv/bin/python audits/2026-09-15_victim_gate_census/harness/census.py [--json-out out.json]
"""
import argparse
import json
import random
import re
import statistics
import sys
from collections import defaultdict, Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent.parent
RNG = random.Random(20260915)
NPERM = 2000


FACT_RE = {"victims": re.compile(r"constraint_victim\([^,]+,\s*([^)]+)\)"),
           "beneficiaries": re.compile(r"constraint_beneficiary\([^,]+,\s*([^)]+)\)")}


def load_pl_facts(leg_name, cid):
    """A1: engine-side substrate — unique constraint_victim/2 and constraint_beneficiary/2 facts
    in prolog/testsets_<leg>/<cid>.pl (includes stakeholder-role-derived facts). None if no .pl."""
    pl = ROOT / "prolog" / f"testsets_{leg_name[len('json_'):]}" / f"{cid}.pl"
    if not pl.exists():
        return None, None
    t = pl.read_text(encoding="utf-8", errors="replace")
    return sorted(set(FACT_RE["victims"].findall(t))), sorted(set(FACT_RE["beneficiaries"].findall(t)))


def load_legs(substrate="json"):
    legs = sorted(p for p in ROOT.glob("json_*") if p.is_dir())
    data = {}  # leg -> id -> record
    bad = Counter()
    for leg in legs:
        recs = {}
        for f in leg.glob("*.json"):
            try:
                s = json.loads(f.read_text(encoding="utf-8"))
            except Exception:
                bad[f"{leg.name}:unreadable"] += 1
                continue
            bp = s.get("base_properties") or {}
            v, b = bp.get("victims"), bp.get("beneficiaries")
            # v2 (2026-09-15): an ABSENT key is an authored absence (the prompt's declare-or-omit
            # style) and is counted as [] — v1 dropped these and confirmed the wrong thing (Pattern 5).
            for name, val in (("victims", v), ("beneficiaries", b)):
                if name not in bp:
                    bad[f"{leg.name}:{name} key absent -> []"] += 1
                elif not isinstance(val, list):
                    bad[f"{leg.name}:{name} non-list -> excluded"] += 1
            v = [] if "victims" not in bp else (v if isinstance(v, list) else None)
            b = [] if "beneficiaries" not in bp else (b if isinstance(b, list) else None)
            if substrate == "pl":
                v, b = load_pl_facts(leg.name, f.stem)
                if v is None:
                    bad[f"{leg.name}:no .pl -> excluded"] += 1
            eps = bp.get("extractiveness")
            recs[f.stem] = {
                "type": bp.get("claimed_type"), "v": v, "b": b,
                "eps": eps if isinstance(eps, (int, float)) else None,
                "model": (s.get("provenance") or {}).get("model"),
            }
        data[leg.name] = recs
    return data, bad


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--json-out")
    ap.add_argument("--substrate", choices=("json", "pl"), default="json",
                    help="json = authored base_properties lists; pl = engine-side constraint_victim/beneficiary facts (A1)")
    a = ap.parse_args()
    data, bad = load_legs(a.substrate)
    print(f"SUBSTRATE: {a.substrate}")
    legs = sorted(data)
    common = set.intersection(*(set(d) for d in data.values()))
    common = sorted(common)
    out = {"legs": legs, "n_common": len(common), "bad": dict(bad)}
    print(f"legs={len(legs)} common ids={len(common)} field problems={dict(bad) or 'none'}")

    # ---- positive control: field reading reproduces the five-leg stakeholder means ---------
    print("\n== positive control: mean |beneficiaries|+|victims| per leg (five-leg audit: sonnet 5.90, kimi 3.50, haiku 5.00, flash 4.19)")
    ctrl = {}
    for leg in legs:
        xs = [len(r["v"]) + len(r["b"]) for r in data[leg].values() if r["v"] is not None and r["b"] is not None]
        ctrl[leg] = (statistics.mean(xs) if xs else None, len(xs))
        print(f"   {leg:<22} {ctrl[leg][0]:.2f}  (n={ctrl[leg][1]})  model={Counter(r['model'] for r in data[leg].values()).most_common(1)[0][0]}")
    out["control_stakeholder_mean"] = ctrl

    # ---- Search 1: P(victims non-empty | claimed_type) per leg ------------------------------
    print("\n== Search 1: P(victims≠∅ | claimed_type) per leg, over the common ids  [also P(benef≠∅ | mountain)]")
    print(f"   {'leg':<22} {'tangled':>12} {'rope':>12} {'mountain':>12} {'snare':>10} {'scaffold':>10} {'piton':>10} | benef|mtn  verdict")
    s1 = {}
    fails = []
    for leg in legs:
        byt = defaultdict(lambda: [0, 0]); bmt = [0, 0]
        for cid in common:
            r = data[leg][cid]
            if r["v"] is None:
                continue
            t = r["type"]; byt[t][1] += 1; byt[t][0] += int(len(r["v"]) > 0)
            if t == "mountain" and r["b"] is not None:
                bmt[1] += 1; bmt[0] += int(len(r["b"]) > 0)
        def f(t):
            n = byt[t][1]; return (byt[t][0] / n if n else float("nan")), n
        row = {t: f(t) for t in ("tangled_rope", "rope", "mountain", "snare", "scaffold", "piton")}
        pt, pm = row["tangled_rope"][0], row["mountain"][0]
        verdict = "PASS" if (pt >= 0.80 and pm <= 0.20) else ("AGAINST" if (pm > 0.50 or pt < 0.50) else "between")
        if verdict == "AGAINST":
            fails.append(leg)
        s1[leg] = {"p_victims_by_type": {t: {"p": row[t][0], "n": row[t][1]} for t in row},
                   "p_benef_mountain": (bmt[0] / bmt[1] if bmt[1] else None, bmt[1]), "verdict": verdict}
        cell = lambda t: f"{row[t][0]:.2f}({row[t][1]})" if row[t][1] else "—"
        pbm = f"{bmt[0]/bmt[1]:.2f}({bmt[1]})" if bmt[1] else "—"
        print(f"   {leg:<22} {cell('tangled_rope'):>12} {cell('rope'):>12} {cell('mountain'):>12} {cell('snare'):>10} {cell('scaffold'):>10} {cell('piton'):>10} | {pbm:<9} {verdict}")
    out["search1_per_leg"] = s1
    print(f"   legs AGAINST the gate prediction: {fails or 'none'}")

    # ---- Search 1b: lockstep — within-seed leg pairs -----------------------------------------
    same = [0, 0]; diff = [0, 0]
    for cid in common:
        rs = [data[leg][cid] for leg in legs]
        rs = [r for r in rs if r["v"] is not None and r["type"]]
        for i in range(len(rs)):
            for j in range(i + 1, len(rs)):
                vp = (len(rs[i]["v"]) > 0) != (len(rs[j]["v"]) > 0)
                if rs[i]["type"] == rs[j]["type"]:
                    same[1] += 1; same[0] += int(vp)
                else:
                    diff[1] += 1; diff[0] += int(vp)
    rs_, rd_ = same[0] / same[1], diff[0] / diff[1]
    print(f"\n== Search 1b lockstep: victims-presence differs in {diff[0]}/{diff[1]} = {rd_:.3f} of pairs with DIFFERENT claimed_type"
          f" vs {same[0]}/{same[1]} = {rs_:.3f} of pairs with the SAME type; ratio {rd_/rs_:.2f}  (prediction ≥ 2×)")
    out["search1b_lockstep"] = {"diff_type": diff, "same_type": same, "ratio": rd_ / rs_}

    # ---- Search 3: ε coupling to victim presence, type-stratified ----------------------------
    def strata(stratify):
        units = []  # (cid, type, bearing_eps[], free_eps[])
        for cid in common:
            groups = defaultdict(lambda: ([], []))
            for leg in legs:
                r = data[leg][cid]
                if r["v"] is None or r["eps"] is None or not r["type"]:
                    continue
                key = r["type"] if stratify else "all"
                (groups[key][0] if len(r["v"]) > 0 else groups[key][1]).append(r["eps"])
            for key, (bear, free) in groups.items():
                if bear and free:
                    units.append((cid, key, bear, free))
        return units

    def perm_test(units):
        obs = [statistics.mean(b) - statistics.mean(f) for _, _, b, f in units]
        med = statistics.median(obs)
        cnt = 0
        for _ in range(NPERM):
            ds = []
            for _, _, b, f in units:
                pool = b + f; RNG.shuffle(pool)
                nb = len(b)
                ds.append(statistics.mean(pool[:nb]) - statistics.mean(pool[nb:]))
            if statistics.median(ds) >= med:
                cnt += 1
        return med, (cnt + 1) / (NPERM + 1), obs

    print("\n== Search 3: ε(victim-bearing legs) − ε(victim-free legs), within seed")
    s3 = {}
    for label, stratify in (("UNSTRATIFIED (context only)", False), ("TYPE-STRATIFIED (the claim)", True)):
        units = strata(stratify)
        if not units:
            print(f"   {label}: no units"); continue
        med, p, obs = perm_test(units)
        pos = sum(1 for d in obs if d > 0); neg = sum(1 for d in obs if d < 0)
        print(f"   {label}: units={len(units)} median Δε={med:+.3f} (mean {statistics.mean(obs):+.3f}; >0: {pos}, <0: {neg}, =0: {len(obs)-pos-neg}) permutation p={p:.4f}")
        s3[label] = {"units": len(units), "median": med, "mean": statistics.mean(obs), "pos": pos, "neg": neg, "p": p}
        if stratify:
            byt = defaultdict(list)
            for (_, t, b, f), d in zip(units, obs):
                byt[t].append(d)
            for t, ds in sorted(byt.items(), key=lambda kv: -len(kv[1])):
                print(f"      stratum {t:<13} units={len(ds):4d} median Δε={statistics.median(ds):+.3f}  >0: {sum(d>0 for d in ds)}  <0: {sum(d<0 for d in ds)}")
            s3["by_type"] = {t: {"units": len(ds), "median": statistics.median(ds)} for t, ds in byt.items()}
    out["search3"] = s3

    # ---- per-leg view of search 3 (recorded): is a given leg systematically on the bearing side? --
    print("\n== recorded: per-leg share of stories that are victim-bearing, and mean ε by bearing/free (common ids)")
    for leg in legs:
        rs = [r for cid in common for r in [data[leg][cid]] if r["v"] is not None and r["eps"] is not None]
        bear = [r["eps"] for r in rs if len(r["v"]) > 0]; free = [r["eps"] for r in rs if len(r["v"]) == 0]
        print(f"   {leg:<22} bearing {len(bear)/len(rs):.2f}  ε̄ bearing {statistics.mean(bear):.3f}  ε̄ free {statistics.mean(free) if free else float('nan'):.3f}")

    if a.json_out:
        Path(a.json_out).write_text(json.dumps(out, indent=1, default=str), encoding="utf-8")
        print(f"\nwrote {a.json_out}")


if __name__ == "__main__":
    main()
