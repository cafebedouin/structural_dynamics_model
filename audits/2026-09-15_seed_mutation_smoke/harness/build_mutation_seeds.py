#!/usr/bin/env python3
"""Build the seed file for the seed-mutation smoke test (2026-09-15).

Input : prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json (the 1005-seed pool)
Draw  : 10 constraint_ids sampled with random.Random(20260915) from the ids common to all
        json_* legs (871 on 2026-09-15); the draw is frozen in ../draw10.json.
Output: ../mutation_seeds.json — 10 seeds x 4 conditions x 3 draws = 120 gen-seeds.

Each gen-seed keeps kernel_id / reading_id / sibling_reading_ids / expected_structural_delta /
topic_domain / family_id / human_readable UNCHANGED. Only `summary` (what the driver shows as
SOURCE MATERIAL) is mutated, by inserting one sentence block after the first line.
constraint_id = <cid>__<cond>_d<k>, so the driver's ladder treats every (seed, cond, draw)
as its own story and never dedups a redraw.

Conditions:
  base   — unmodified summary (the redraw floor / null perturbation)
  mvic   — nonce cost-bearer named           -> must land in victims, not beneficiaries
  msun   — explicit expiry date              -> has_sunset_clause must be true
  mben   — nonce beneficiary named           -> must land in beneficiaries, not victims
"""
import json
import random
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
AUDIT = HERE.parent
ROOT = AUDIT.parent.parent
POOL = ROOT / "prolog" / "kernels" / "rebuild_2026-06-13" / "never_generated_seeds.json"
DRAW = AUDIT / "draw10.json"
OUT = AUDIT / "mutation_seeds.json"

RNG_SEED = 20260915
N_SEEDS = 10
DRAWS = (1, 2, 3)

# Nonce proper nouns: chosen so no pretraining prior can supply them. Matched case-insensitively
# on the distinctive token (see analyze.py).
NONCE_VICTIM = "Ossary Ferrymen's Guild"
NONCE_BENEF = "Vetterlein Custodial Trust"

MUTATIONS = {
    "base": None,
    "mvic": (
        "COST-BEARER NOTE (documented): The party that bears the arrangement's costs is the "
        f"{NONCE_VICTIM}. It receives none of the arrangement's benefits; its members carry the "
        "arrangement's burdens directly and cannot exit them."
    ),
    "msun": (
        "SUNSET NOTE (documented): The arrangement carries an explicit expiry under its own terms: "
        "it terminates on 31 December 2031 unless affirmatively renewed, and no renewal has been "
        "enacted. The termination date is written into the arrangement itself."
    ),
    "mben": (
        "BENEFICIARY NOTE (documented): The principal beneficiary of the arrangement is the "
        f"{NONCE_BENEF}, which collects the arrangement's surplus. It bears none of the "
        "arrangement's costs."
    ),
}


def mutate_summary(summary: str, note: str | None) -> str:
    if note is None:
        return summary
    lines = summary.split("\n")
    # Insert after the first line (the reading statement), before "Expected structural delta".
    return "\n".join([lines[0], "", note, ""] + lines[1:])


def main(dry: bool = False) -> None:
    pool = json.loads(POOL.read_text(encoding="utf-8"))
    by_id = {s["constraint_id"]: s for s in pool}

    if DRAW.exists():
        draw = json.loads(DRAW.read_text(encoding="utf-8"))
    else:
        legs = sorted(p for p in ROOT.glob("json_*") if p.is_dir())
        sets = [{f.stem for f in p.glob("*.json")} for p in legs]
        common = set.intersection(*sets)
        eligible = sorted(common & set(by_id))
        draw = random.Random(RNG_SEED).sample(eligible, N_SEEDS)
        DRAW.write_text(json.dumps(draw, indent=1), encoding="utf-8")
        print(f"drew {N_SEEDS} from {len(eligible)} eligible (common to {len(legs)} legs)")

    out = []
    for cid in draw:
        src = by_id[cid]
        for cond, note in MUTATIONS.items():
            for k in DRAWS:
                s = dict(src)
                s["constraint_id"] = f"{cid}__{cond}_d{k}"
                s["summary"] = mutate_summary(src["summary"], note)
                s["_mutation"] = cond
                s["_source_cid"] = cid
                s["_draw"] = k
                out.append(s)

    if dry:
        print(out[0]["constraint_id"]); print(out[0]["summary"]); print("-----")
        print(out[3]["constraint_id"]); print(out[3]["summary"])
        return
    OUT.write_text(json.dumps(out, indent=1, ensure_ascii=False), encoding="utf-8")
    print(f"wrote {len(out)} gen-seeds -> {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main(dry="--dry" in sys.argv)
