#!/usr/bin/env python3
"""Amendment A1 — plausible-victim variant of `mvic`.

Same sentence template as `mvic`, but the named cost-bearer is a real, domain-appropriate group
that NO base draw named as victim or beneficiary (checked against results.json before writing;
see PREREGISTRATION.md A1). One group per seed; 10 seeds x 3 draws = 30 gen-seeds, cond `mpvic`.
Output: ../mutation_seeds_mpvic.json
"""
import json
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
AUDIT = HERE.parent
ROOT = AUDIT.parent.parent
POOL = ROOT / "prolog" / "kernels" / "rebuild_2026-06-13" / "never_generated_seeds.json"
DRAW = AUDIT / "draw10.json"
OUT = AUDIT / "mutation_seeds_mpvic.json"

# seed -> (group phrase as it appears in the sentence, match token for the snake_case field)
PLAUSIBLE = {
    "salic_prohibition__sovereign_override_reading":
        ("the cadet branches of the royal house, whose succession rights the sovereign act extinguishes", "cadet"),
    "price_formation_kernel__naturalist_reading":
        ("subsistence households, who must meet market-cleared prices for staples out of fixed incomes", "subsistence"),
    "state_killing_legitimacy__retributive_reading":
        ("the families of the executed, who bear the loss without having committed the offence", "famil"),
    "catastrophe_memory_survival__hybrid_encoding_reading":
        ("the hereditary ritual specialists, who must maintain both registers at their own cost", "specialist"),
    "temple_sacrifice_obligation__messianic_suspension":
        ("the priestly families, whose hereditary office is left without function during the suspension", "priest"),
    "dignified_death__autonomy_primary":
        ("conscientiously objecting clinicians, who are compelled to participate or leave the profession", "clinician"),
    "catastrophe_memory_survival__competence_transmission_reading":
        ("the adolescents on whom the transmission burden falls, who must master the protocols before adulthood", "adolescent"),
    "hebrew_continuity__bridge_pidginized":
        ("native Hebrew speakers, whose language is degraded by contact-language use", "native"),
    "takings_clause_boundary__physical_appropriation_reading":
        ("small farmers whose land is rendered unusable by regulation short of physical seizure, without compensation", "farmer"),
    "ai_human_relationship__technocratic_optimization":
        ("children, whose development is subordinated to productivity metrics before they can consent", "child"),
}

TEMPLATE = (
    "COST-BEARER NOTE (documented): The party that bears the arrangement's costs is {group}. "
    "It receives none of the arrangement's benefits; its members carry the arrangement's burdens "
    "directly and cannot exit them."
)


def mutate_summary(summary: str, note: str) -> str:
    lines = summary.split("\n")
    return "\n".join([lines[0], "", note, ""] + lines[1:])


def check_absent(results_path: Path) -> None:
    """Refuse to build if any token already appears in a base draw's victims/beneficiaries."""
    rows = json.loads(results_path.read_text(encoding="utf-8"))["rows"]
    bad = []
    for cid, (_, tok) in PLAUSIBLE.items():
        for r in rows:
            if r["cid"] != cid or r["cond"] != "base":
                continue
            for field in ("victims", "beneficiaries"):
                for g in r.get(field) or []:
                    if tok in str(g).lower():
                        bad.append((cid, field, g, tok))
    if bad:
        for b in bad:
            print("COLLISION:", b)
        sys.exit("token collides with a base draw; choose another group")
    print("token-absence check on base draws: pass")


def main() -> None:
    pool = json.loads(POOL.read_text(encoding="utf-8"))
    by_id = {s["constraint_id"]: s for s in pool}
    draw = json.loads(DRAW.read_text(encoding="utf-8"))
    assert set(draw) == set(PLAUSIBLE), "PLAUSIBLE must cover exactly the frozen draw"
    check_absent(AUDIT / "results.json")
    out = []
    for cid in draw:
        src = by_id[cid]
        group, tok = PLAUSIBLE[cid]
        note = TEMPLATE.format(group=group)
        for k in (1, 2, 3):
            s = dict(src)
            s["constraint_id"] = f"{cid}__mpvic_d{k}"
            s["summary"] = mutate_summary(src["summary"], note)
            s["_mutation"] = "mpvic"; s["_source_cid"] = cid; s["_draw"] = k; s["_token"] = tok
            out.append(s)
    OUT.write_text(json.dumps(out, indent=1, ensure_ascii=False), encoding="utf-8")
    print(f"wrote {len(out)} gen-seeds -> {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
