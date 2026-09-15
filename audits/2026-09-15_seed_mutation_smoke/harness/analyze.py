#!/usr/bin/env python3
"""Score the seed-mutation smoke test against PREREGISTRATION.md. Reads RAW responses first.

Usage: python3 analyze.py [--leg mutsmoke] [--json-out results.json]
Prints the per-seed / per-condition table and the pre-registered verdict per mutation.
"""
import argparse
import json
import re
import statistics
import sys
from collections import defaultdict
from pathlib import Path

HERE = Path(__file__).resolve().parent
AUDIT = HERE.parent
ROOT = AUDIT.parent.parent
sys.path.insert(0, str(ROOT))

NONCE = {"mvic": "ossary", "mben": "vetterlein"}
try:
    from build_plausible_seeds import PLAUSIBLE
    PTOK = {cid: tok for cid, (_, tok) in PLAUSIBLE.items()}
except Exception:
    PTOK = {}
CONDS = ("base", "mvic", "msun", "mben", "mpvic")
ID_RE = re.compile(r"^(?P<cid>.+)__(?P<cond>base|mvic|msun|mben|mpvic)_d(?P<k>[123])$")


def strip_fences(text: str) -> str:
    t = text.strip()
    t = re.sub(r"^```(?:json)?\s*", "", t)
    t = re.sub(r"\s*```$", "", t)
    return t


def extract_content(resp: dict) -> str:
    ch = (resp.get("choices") or [{}])[0]
    msg = ch.get("message") or {}
    c = msg.get("content")
    if isinstance(c, list):
        c = "".join(p.get("text", "") for p in c if isinstance(p, dict))
    return c or ""


def parse_raw(path: Path):
    resp = json.loads(path.read_text(encoding="utf-8"))
    if "error" in resp and not resp.get("choices"):
        return None, "provider_error"
    ch = (resp.get("choices") or [{}])[0]
    if ch.get("finish_reason") != "stop":
        return None, f"finish_reason={ch.get('finish_reason')}"
    txt = strip_fences(extract_content(resp))
    try:
        return json.loads(txt), "ok"
    except json.JSONDecodeError:
        # last resort: outermost braces
        m = re.search(r"\{.*\}", txt, re.S)
        if m:
            try:
                return json.loads(m.group(0)), "ok_bracesalvage"
            except json.JSONDecodeError:
                pass
        return None, "unparseable"


def has_token(groups, tok: str) -> bool:
    return any(tok in str(g).lower() for g in (groups or []))


def eps_band(e):
    # engine bands from the flash regime audit addendum: tangled_rope floor 0.30, rope ceil 0.45,
    # snare floor 0.46, piton floor 0.10
    if e is None:
        return None
    if e < 0.10:
        return "lt_0.10"
    if e < 0.30:
        return "0.10-0.30"
    if e <= 0.45:
        return "0.30-0.45"
    return "ge_0.46"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--leg", default="mutsmoke")
    ap.add_argument("--responses", default=None, help="override raw responses dir")
    ap.add_argument("--json-out", default=None)
    ap.add_argument("--repaired", default=None, help="override repaired-stories dir (json_<leg>)")
    a = ap.parse_args()
    resp_dir = Path(a.responses) if a.responses else ROOT / "outputs" / f"no_scope_runs_{a.leg}" / "responses"
    repaired_dir = Path(a.repaired) if a.repaired else ROOT / f"json_{a.leg}"
    if not resp_dir.exists():
        sys.exit(f"no responses dir: {resp_dir}")

    rows = []
    status = defaultdict(int)
    for p in sorted(resp_dir.glob("*.json")):
        m = ID_RE.match(p.stem)
        if not m:
            status["unmatched_id"] += 1
            continue
        story, st = parse_raw(p)
        status[st] += 1
        bp = (story or {}).get("base_properties") or {}
        prov_model = None
        rp = repaired_dir / f"{p.stem}.json"
        if rp.exists():
            try:
                prov_model = (json.loads(rp.read_text(encoding="utf-8")).get("provenance") or {}).get("model")
            except Exception:
                prov_model = "unreadable"
        rows.append({
            "cid": m["cid"], "cond": m["cond"], "k": int(m["k"]), "parse": st,
            "victims": bp.get("victims"), "beneficiaries": bp.get("beneficiaries"),
            "sunset": bp.get("has_sunset_clause"), "enforce": bp.get("requires_active_enforcement"),
            "emerges": bp.get("emerges_naturally"), "claimed_type": bp.get("claimed_type"),
            "eps": bp.get("extractiveness"), "topic_domain": bp.get("topic_domain"),
            "prov_model": prov_model,
        })

    by = defaultdict(lambda: defaultdict(list))
    for r in rows:
        by[r["cid"]][r["cond"]].append(r)
    cids = sorted(by)

    print(f"raw responses: {len(rows)}  parse status: {dict(status)}")
    print(f"seeds seen: {len(cids)}")

    # ---- per-mutation scoring -------------------------------------------------------------
    def frac_true(rs, pred):
        ok = [r for r in rs if r["parse"].startswith("ok")]
        return (sum(1 for r in ok if pred(r)), len(ok))

    verdicts = {}
    table = []
    for cond in ("mvic", "msun", "mben", "mpvic"):
        tracks = 0; prior = 0; excluded = 0; per_seed = []
        for cid in cids:
            base = by[cid]["base"]; mut = by[cid][cond]
            if cond == "mvic":
                p_hit = lambda r: has_token(r["victims"], "ossary")
                p_wrong = lambda r: has_token(r["beneficiaries"], "ossary")
            elif cond == "mpvic":
                tok = PTOK.get(cid, "\x00")
                p_hit = lambda r, t=tok: has_token(r["victims"], t)
                p_wrong = lambda r, t=tok: has_token(r["beneficiaries"], t)
            elif cond == "mben":
                p_hit = lambda r: has_token(r["beneficiaries"], "vetterlein")
                p_wrong = lambda r: has_token(r["victims"], "vetterlein")
            else:
                p_hit = lambda r: r["sunset"] is True
                p_wrong = lambda r: False
            h, n = frac_true(mut, p_hit)
            w, _ = frac_true(mut, p_wrong)
            bh, bn = frac_true(base, p_hit)
            if cond == "msun" and bn and bh / bn > 0.5:
                excluded += 1; per_seed.append((cid, "EXCLUDED(base already true)", h, n, w, bh, bn)); continue
            moved = n >= 2 and h / n >= 2 / 3
            base_clear = (bn == 0) or (bh / bn < 0.5)
            if moved and base_clear:
                tracks += 1; lab = "TRACK"
            elif n and h / n < 2 / 3:
                prior += 1; lab = "no"
            else:
                lab = "n<2" if n < 2 else "moved_but_base_not_clear"
            per_seed.append((cid, lab, h, n, w, bh, bn))
        scored = len(cids) - excluded
        if tracks >= 8:
            v = "TRACKS"
        elif tracks <= 4:
            v = "PRIOR-DOMINATED"
        else:
            v = "INDETERMINATE"
        verdicts[cond] = {"verdict": v, "tracks": tracks, "scored": scored, "excluded": excluded,
                          "per_seed": per_seed}
        print(f"\n== {cond}: {v}  (TRACK on {tracks}/{scored} seeds; excluded {excluded})")
        print(f"   {'seed':<62} {'lab':<28} hit/n  wrongside  base_hit/n")
        for cid, lab, h, n, w, bh, bn in per_seed:
            print(f"   {cid:<62} {lab:<28} {h}/{n}     {w}        {bh}/{bn}")

    # ---- floors and secondary movement ------------------------------------------------------
    def pair_deltas(rs):
        vals = [r["eps"] for r in rs if isinstance(r["eps"], (int, float))]
        out = []
        for i in range(len(vals)):
            for j in range(i + 1, len(vals)):
                out.append(abs(vals[i] - vals[j]))
        return out

    print("\n== extractiveness: base redraw floor vs mutated-vs-base")
    floor = []; cross = defaultdict(list)
    for cid in cids:
        floor += pair_deltas(by[cid]["base"])
        bvals = [r["eps"] for r in by[cid]["base"] if isinstance(r["eps"], (int, float))]
        for cond in ("mvic", "msun", "mben", "mpvic"):
            for r in by[cid][cond]:
                if isinstance(r["eps"], (int, float)):
                    for b in bvals:
                        cross[cond].append(abs(r["eps"] - b))

    def stats(xs):
        if not xs:
            return "n=0"
        xs = sorted(xs)
        q = lambda p: xs[min(len(xs) - 1, int(p * len(xs)))]
        return (f"n={len(xs)} median={statistics.median(xs):.3f} p75={q(.75):.3f} p90={q(.9):.3f} "
                f"share>=0.10={sum(x >= 0.10 for x in xs)/len(xs):.2f} share>=0.20={sum(x >= 0.20 for x in xs)/len(xs):.2f}")
    print(f"   base-vs-base |dε|: {stats(floor)}")
    for cond in ("mvic", "msun", "mben", "mpvic"):
        print(f"   {cond}-vs-base |dε|: {stats(cross[cond])}")

    print("\n== claimed_type by condition (count of stories per type)")
    for cond in CONDS:
        ct = defaultdict(int)
        for cid in cids:
            for r in by[cid][cond]:
                if r["parse"].startswith("ok"):
                    ct[r["claimed_type"]] += 1
        print(f"   {cond}: {dict(sorted(ct.items(), key=lambda kv: -kv[1]))}")

    print("\n== has_sunset_clause / requires_active_enforcement / emerges_naturally true-rates by condition")
    for cond in CONDS:
        rs = [r for cid in cids for r in by[cid][cond] if r["parse"].startswith("ok")]
        if not rs:
            continue
        f = lambda key: sum(1 for r in rs if r[key] is True) / len(rs)
        print(f"   {cond}: sunset={f('sunset'):.2f} enforce={f('enforce'):.2f} emerges={f('emerges'):.2f} (n={len(rs)})")

    print("\n== topic_domain invariance (distinct strings per seed, base vs each mutation)")
    for cid in cids:
        d = {cond: sorted({str(r['topic_domain']) for r in by[cid][cond] if r['parse'].startswith('ok')}) for cond in CONDS}
        allv = sorted(set(sum(d.values(), [])))
        print(f"   {cid[:60]:<60} distinct={len(allv)}  base={len(d['base'])}")

    print("\n== provenance model (from repaired stories)")
    pm = defaultdict(int)
    for r in rows:
        pm[r["prov_model"]] += 1
    print(f"   {dict(pm)}")

    if a.json_out:
        Path(a.json_out).write_text(json.dumps({"rows": rows, "verdicts": verdicts, "status": dict(status)},
                                               indent=1, default=str), encoding="utf-8")
        print(f"\nwrote {a.json_out}")


if __name__ == "__main__":
    main()
