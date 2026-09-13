#!/usr/bin/env python3
"""Who names the discipline's synthesis-side moves: operator or model (unprompted)?
Scope: top-level SDM session transcripts with activity >= 2026-08-12. Subagent files excluded
(an operator never types there, so they cannot contribute operator-flags)."""
import json, glob, os, re, sys, collections
D = os.path.expanduser("~/.claude/projects/-home-scott-bin-structural-dynamics-model")
SINCE = "2026-08-12"
RULES = {
 "false_absence":    r"false[- ]absence|positive control",
 "false_unification":r"false[- ]unification",
 "axis_swap":        r"axis[- ]swap|pre-?registered discriminating",
 "hedging":          r"hedging[- ]as[- ]rigou?r|both readings",
 "stop_verifying":   r"when to stop verifying|conceal[- ]an[- ]open|verification[- ]depth",
 "relocating":       r"relocating confound|fireable",
 "conceded_point":   r"conceded point|concede in the register|shaped like an outside",
 "recap_witness":    r"paste[- ]or[- ]untag|recap[- ]as[- ]witness|\(recalled\)",
}
RX = {k: re.compile(v, re.I) for k, v in RULES.items()}
NOISE = re.compile(r"^\s*(<system-reminder>|<task-notification>|<local-command|<command-name>|Caveat:|\[Request interrupted)")

def human_text(o):
    if o.get("type") != "user" or o.get("isSidechain") or o.get("userType") != "external": return None
    c = o.get("message", {}).get("content")
    if isinstance(c, list):
        if any(isinstance(b, dict) and b.get("type") == "tool_result" for b in c): return None
        c = "\n".join(b.get("text", "") for b in c if isinstance(b, dict) and b.get("type") == "text")
    if not isinstance(c, str) or not c.strip() or NOISE.match(c): return None
    return c

def asst_text(o):
    if o.get("type") != "assistant" or o.get("isSidechain"): return None
    c = o.get("message", {}).get("content")
    if not isinstance(c, list): return None
    t = "\n".join(b.get("text", "") for b in c if isinstance(b, dict) and b.get("type") == "text")
    return t or None

rows = []
for f in sorted(glob.glob(f"{D}/*.jsonl")):
    recent_h = collections.deque(maxlen=3)   # rules named in operator's last 3 messages
    for ln in open(f, errors="replace"):
        try: o = json.loads(ln)
        except Exception: continue
        ts = o.get("timestamp", "")
        if ts[:10] < SINCE: continue
        h, a = human_text(o), asst_text(o)
        if h:
            hit = {k for k, r in RX.items() if r.search(h)}
            recent_h.append(hit)
            for k in hit:
                m = RX[k].search(h); s = max(0, m.start()-160)
                rows.append(dict(ts=ts, sess=os.path.basename(f)[:8], who="operator", rule=k, prompted="", snip=h[s:m.end()+160].replace("\n"," ")))
        elif a:
            prior = set().union(*recent_h) if recent_h else set()
            for k, r in RX.items():
                m = r.search(a)
                if not m: continue
                s = max(0, m.start()-160)
                rows.append(dict(ts=ts, sess=os.path.basename(f)[:8], who="model", rule=k,
                                 prompted="prompted" if k in prior else "UNPROMPTED",
                                 snip=a[s:m.end()+160].replace("\n"," ")))
json.dump(rows, open("rows.json","w"), indent=1)
t = collections.defaultdict(collections.Counter)
for r in rows:
    t[r["rule"]][r["who"] if r["who"]=="operator" else "model_"+r["prompted"]] += 1
print(f"{'rule':<18}{'operator':>9}{'model_prompted':>16}{'model_UNPROMPTED':>18}")
for k in RULES:
    c = t[k]; print(f"{k:<18}{c['operator']:>9}{c['model_prompted']:>16}{c['model_UNPROMPTED']:>18}")
print("sessions with any in-window record:", len({r['sess'] for r in rows}), "| rows:", len(rows))
