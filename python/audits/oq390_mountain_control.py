"""OQ-390 Mountain positive control: tabulate the rows printed by oq390_mountain_control.pl."""
import re, sys
from collections import Counter
PAT = re.compile(r"theorem|halting_problem|second_law|speed_of_light|noether|equivalence_principle")
rows = [l.rstrip("\n").split("\t")[1:] for l in open(sys.argv[1]) if l.startswith("R\t")]
assert len(rows) == 3380, len(rows)
def split(s): return s.split(",") if s else []
G = {"settled maths/physics": [], "everything else": []}
for c, a, e, n, b in rows:
    G["settled maths/physics" if PAT.search(c) else "everything else"].append((c, split(a), split(e), n, b))
for g, R in G.items():
    ok = [r for r in R if len(r[1]) >= 2]
    un = [r for r in ok if set(r[1]) == {"mountain"}]
    print(f"\n== {g}: {len(R)} stories, {len(ok)} with 2+ authored viewpoints")
    print(f"authored Mountain from every viewpoint: {len(un)}/{len(ok)}")
    print(f"authored Mountain from some but not all: {sum('mountain' in r[1] and set(r[1])!={'mountain'} for r in ok)}/{len(ok)}")
    print(f"engine Mountain at all four standard seats: {sum(r[2]==['mountain']*4 for r in R)}/{len(R)}")
    print("engine patterns, unanimous-authored:", Counter(",".join(r[2]) for r in un).most_common(4))
    print(f"names a beneficiary: unanimous {sum(r[4]=='1' for r in un)}/{len(un)}, rest {sum(r[4]=='1' for r in ok if r not in un)}/{len(ok)-len(un)}")
    if g.startswith("settled"):
        print("NOT unanimous:", [(r[0], ",".join(r[1])) for r in ok if r not in un])
    else:
        import random
        print("40 random unanimous:", sorted(r[0] for r in random.Random(390).sample(un, min(40, len(un)))))
