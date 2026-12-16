# Known State — Session Changelog

This is the dated session log split out of `CLAUDE.md` (2026-05-31) to cut the
auto-loaded instruction file's per-session token cost (~3,050 tokens / 45% of CLAUDE.md
were this section). **It is NOT auto-loaded** — read it on demand, and prefer the
query below to reading the whole file.

**Entry grammar (machine-readable, added 2026-06-04).** Every entry is:

```
## YYYY-MM-DD — <title>
**Files:** <comma-separated paths the entry concerns>
**Tier:** tripwire | correction-key | landed | history
```

Tiers: `tripwire` = standing do-not / silent-mistake warning; `correction-key` =
corrects prior claims or qualifies how results may be cited; `landed` = change/audit
shipped and witnessed; `history` = narrative/archival (roll-off candidate). Checker:
`python3 python/known_state_status.py --check` (run after editing this file; sibling of
`issues_status.py`).

**Before touching a file, query instead of reading everything:**
`python3 python/known_state_status.py --file <path>` lists the entries whose `Files:`
line names it — read those. (The old hand-maintained "read before touching" list is
superseded by the `Files:` lines; high-traffic files currently include
`signature_detection.pl`, `drl_composition.pl`, `json_report.pl`,
`generate_kernel_corpus.py`, `enhanced_report.py`.)

**Roll-off rule (monthly, with the CLAUDE.md "Memory Consolidation Review"):** entries
older than ~30 days get the CLAUDE.md promotion test once more, then are **compressed in
place** — keep the header + `Files:`/`Tier:` lines + a 2–4 line verdict + pointers
(commit hash, `audits/<date>_<slug>/`, OQ number); drop the body. Full text stays in
this file's git history; never create a separate archive file (Build Discipline
Pattern 2). `tripwire` entries are compressed only if their warning is promoted to an
always-loaded CLAUDE.md section or superseded.

**Standing warnings lifted into auto-loaded `CLAUDE.md` sections** (the tripwire lives there;
full provenance stays here):
- Green cut `product_site_export.pl:75–77` → `CLAUDE.md` Architecture Invariants.
- Run-tagged subdir glob isolation → `CLAUDE.md` Corpus Loading.
- Live corpus carries no count; archives are not the live corpus / cite the manifest → `CLAUDE.md` Critical Distinctions.

Entries are roughly chronological. New session findings go here (see `CLAUDE.md`
End-of-Session Documentation Review), not in CLAUDE.md.

---

## 2026-12-15 — [landed] OQ-317 sunset taken: `natural_law` and `coordination_scaffold` signatures RETIRED; `epistemic_access_check/2` converted
**Files:** prolog/signature_detection.pl, prolog/boltzmann_compliance.pl, prolog/abductive_helpers.pl, prolog/maxent_classifier.pl, prolog/cs_pattern_detection.pl, prolog/routing_sink.pl, prolog/config.pl, python/dispatch_head_check.py
**Tier:** landed

The engine no longer emits either atom, so a new branch on one is dead on arrival. Neither ever fired on 38 corpora; classification
output is unchanged. Removed with them: four config thresholds (`natural_law_suppression_max`, `coordination_collapse_min`,
`coordination_suppression_max`, `coordination_resistance_max`). `natural_law_collapse_min` and `natural_law_resistance_max` STAY:
`nl_certification_chain/1` reads them. `false_natural_law` and the CS layer's `natural_law_constraint` are different things and are live.
Bound calls to `epistemic_access_check/2` are now honest. `audits/2026-12-15_oq317_socket_retirement/`, OQ-317, GAP-08.

## 2026-12-15 — [tripwire] 62 unpushed commits were rewritten before the push; `engine-definitions-2026-09-15` still sits on the old ones
**Files:** KNOWN_STATE.md
**Tier:** tripwire

Two September commit messages carried session links. The 62 unpushed commits (2026-09-13 to 2026-12-15) were rewritten to remove them:
messages and parent IDs only, every commit's files, author and dates unchanged. IDs cited in the notes were updated to match.

**Do not merge `engine-definitions-2026-09-15` as it stands:** it is based on the old `78afcfd99`, so a merge brings the old commits and
the links back. Move it first: `git rebase --onto 241bf0fb4 78afcfd99 engine-definitions-2026-09-15`. The old history is kept locally at
`refs/backup/main-before-link-strip-20261215`; do not push that ref.

## 2026-12-15 — [tripwire] The 1005-seed pool's text states roles and metrics: any cross-model agreement on it owes a clean-stratum read (OQ-390)
**Files:** prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json, python/audits/oq390_swap_algebra.py, python/audits/oq390_commutation.py
**Tier:** tripwire

Many seeds' `summary` / `expected_structural_delta` name types, extraction or suppression, literal ε ranges, and who "enters the
victim set". Every model leg was authored from that text, so agreement between legs can be passthrough. In OQ-390 commitment axes
predicted held-out contests for all three raters on all seeds and for one of three on clean seeds. Use `oq390_swap_algebra.LEAK` for
metric claims and `oq390_commutation.ROLE` for role claims, and report both strata.

**Second trap, sibling readings:** a contrast between two readings of one kernel can also change the WORLD described. In five contests,
stories of a reading history did not honour describe it being breached, its siblings describe theirs in force, and about half describe
no arrangement (OQ-263 evidence). Do not read such a contrast as one commitment swapped with the rest held. Evidence:
`audits/2026-12-15_oq390_commitment_algebra/WRITEUP.md`.

## 2026-12-07 — [landed] SubQ Savant 1.4 leg (`testsets_subq/`) COMPLETE at 1005 and registered 2026-12-15 — direct API, streaming
**Files:** agent/run_no_scope_stealth.py, docs/technical/bulk_corpus_generation.md, python/shared/corpus_legs.py, python/module_boundary_check.py, python/corpus_census_check.py
**Tier:** landed

**What was run.** A new model leg over the standard 1005-seed pool
(`prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json`), model `subq-savant-1.4`
(Subquadratic; NOT on OpenRouter), prompt `e03e2210e` (same as the August redraw legs), into
`prolog/testsets_subq/` + `json_subq/` + `prolog/beta_processed_subq.txt`, raw bodies under
`outputs/no_scope_runs_subq/responses/`, log `outputs/no_scope_runs_subq/full_run_2026-12-07.log`.
Driver change: commit `44d3dba19` (`--provider subq`: `api.subq.ai/v1`, `SUBQ_API_KEY`,
`store: false`, no OpenRouter attribution headers).

**Witnessed 2026-12-07.** (1) A NON-streaming Savant request never returns: the first pilot sat
through two 1200 s read timeouts with nothing persisted — SubQ requests therefore STREAM (SSE) and
are reassembled into the non-streaming shape; do not turn that off. (2) Streaming pilot 1/1 OK in
279 s, `finish_reason` stop, input 30,873 (30,848 cached) / output 16,618 tok of which 12,295
reasoning, cap 65,536. (3) `classify_corpus('testsets_subq', 'pipeline_output.subq.json',
'subq-savant-1.4')` GREEN at n_stories 1 (`3e5f9a0`, dirty). The pilot story (the one request
sent before `store: false` was added) is `constitutional_text_authority__living_constitutionalist_reading`.

**Regime.** Thinking-ON leg at the model default (docs say `high`, cannot be disabled, temperature
fixed at 1 — docs claims, [UNVERIFIED] by request; `--reasoning-effort` is refused under this
provider rather than sent in an unverified shape). Stamped `reasoning=model_default`.

**Landed 2026-12-15.** 1005 `.pl` + 1005 JSON, every story `subq-savant-1.4`. Link sweep (OQ-58): 4 of 2,104 unresolved, left as
they are (two kernels, `abrahamic_covenant` and `treaty_authority_cession`). `classify_corpus` 1005/1005, 0 unclassified, at `d01ce44`
with the registration edits uncommitted. Registered in `CORPUS_DIRS`, `LIVE_LEGS`, `STAMPED_FILE_COUNTS` and the census baseline.
The optional `boltzmann_floor_override` was authored in 0 of 1005 stories, so `schema_shape.txt` declares `testsets_subq:empty`.
There is no same-model redraw: a SubQ-vs-other contrast has no SubQ draw-noise floor to read against.

**`corpus_census_check.py --repin` now takes `--leg <name>`.** Without it every leg is re-pinned, so adding one leg would also approve
an unreviewed move on another. Used here to leave `testsets` at 28 until the operator ruled on its 29th
non-story file (`objectivity_ideal_contradictions.pl`), which was committed and pinned later the same day.

## 2026-10-11 — [landed] Monthly consolidation pass: KNOWN_STATE roll-off, ISSUES compress-on-close, memory front-load, two CLAUDE.md promotions
**Files:** KNOWN_STATE.md, ISSUES.md, CLAUDE.md, AGENTS.md, issues/INDEX.md, python/pattern_citation_check.py, .claude/agents/repo-blind-reviewer.md, .claude/skills/plan-review/SKILL.md
**Tier:** landed

**Preceded by a prompt audit of the session config** (`a588f9952`): stale facts and
self-contradictions fixed in CLAUDE.md/AGENTS.md/plan-review/repo-blind-reviewer (venv rule now binds
the file's own `python3` commands — `python3 -m agent.generate_json_haiku` failed under system python;
reviewer default `opus` → `sonnet` so the different-model rule holds for Opus sessions; post-ruling
incidence literals removed).

**Roll-off (`553f7b807`):** 223 entries over 10 lines reviewed; 100 compressed (verdict + pointers +
marker), 42 tripwires kept because their warning is not in CLAUDE.md, 79 already compact, 2 kept for
unpromoted standing rules. Witness: `known_state_status --check` 351/0 before and after. The compression
removed 3 `bound-probe` cites, so `pattern_citation_check` KNOWN_STATE count 7 → 4 (`0a4683473`).
**Compress-on-close (`0a4683473`):** 161 closed entries over target; 68 compressed, 52 kept because the
operative ruling IS the body, 30 already short, 11 almost all multi-line Status. Witness: parsed field
lines identical as a set; issues_status 389/0; omega check 0; menu header identical; index fresh.
Method: parallel drafting agents wrote replacement blocks to scratch, one deterministic splice applied
them, refusing on header mismatch, a dropped parsed field, or a foreign `##` header inside an entry's
range (OQ-34's range contains the `## Wiring-Gap Census stubs` header — left untouched, declared residue).
**Memory:** 53 → 51 files (OQ-23 recon deleted — it said NOT to fix at `compute_edge_contamination/7`,
which is where the resolved fix landed; memoize merged into the architecture quick map); 5 stale facts
corrected (core.md and drl_audit_core.pl gone; v8 is canonical; OQ-110 ruled; a dead plan pointer); 14
over-cap files front-loaded, so instrument reads 19/19 over-cap files front-loaded; channel 32/33.
Backup: `~/.claude/projects/.../memory_pre_consolidation_backup_20261011.tar.gz`.
**Promoted to CLAUDE.md:** one-leg-per-process (OQ-246, Corpus Loading); `per_constraint.classifications`
is EMPTY corpus-wide — read `perspectives` (OQ-148; witnessed on the live leg, manifest
2026-08-25T17:53:01Z: classifications 0/291 non-empty, perspectives 291/291). Stale "reporting only until
OQ-290 rules" corrected (ruled 2026-08-12). Declined (bias to history): the tail-mint footer tripwire
(delivered by the edit hook), `story_provenance/8` arg-8 bag (zero consumers), OQ-49/308/320 rules.
**Gate after the pass:** the same pre-existing reds as before — `audit writeup` + `apparatus` (four
`audits/2026-09-15_*` WRITEUPs lack `**Fired:**`), `sunset` (1 due), `ledger grammar` (4 RUNS rows with
empty `post-impl gaps:` > 7 days). Apparatus catch rate read: 38 live / 1 latent / 1 no of 40 bits;
OQ-276 WAKE is ripe for the operator. Residue declared in CLAUDE.md Memory Consolidation Review.

## 2026-10-11 — [tripwire] `sampling_overrides` now routes the 5.x families exactly — fixed by API docs, NOT by an API call; a generator swap is still an engine change
**Files:** agent/llm_call.py, agent/uke_narrative_orchestrator.py, agent/c-orchestrator.py, agent/generate_kernel_corpus.py
**Tier:** tripwire

Defect (found 2026-10-11): `startswith("claude-sonnet-5")` also matched `claude-sonnet-5-5` and sent
`thinking: disabled` (Sonnet 5.5 400s); `claude-opus-5`/`-5-5` and `claude-haiku-5-5` fell through to
`temperature` (all 400). FIXED same day in BOTH copies of the rule (`llm_call.sampling_overrides` and the
self-contained `uke_narrative_orchestrator` call site — a deliberate fork; the docstring says change both):
Sonnet 5.5 → `between_tools`; Sonnet 5 and Haiku 5.5 → `disabled`; Opus 4.7+/5.x, Fable, Mythos → no
sampling params, thinking left on (size max_tokens to include it). Witness: the old function (from git)
vs the new over every model-id string in agent/ + python/ (13) plus 6 new families: no in-use id changed
output; the uke copy equals llm_call on all 19. **Not exercised against the API** — the shapes come from the
Anthropic API reference (claude-api skill, 2026-10). Under CLAUDE.md, the first run on a new model is the
witness, and a swap stays OPEN until one full run passes the structural gates.

## 2026-08-26 — [landed] Mine-the-14-legs ruling: OQ-346 → `future`; kimi regime made EXPLICIT in the driver; the retarget class swept (1 file, tested absence elsewhere)
**Files:** ISSUES.md, agent/run_no_scope_kimi.py, audits/2026-08-25_oq342_section9_hard_seed_read/driver_capability_sweep.md
**Tier:** landed

Operator ruling: mine the 14 new legs before generating more — OQ-346 (OpenAI spend) → `future` with
revival conditions; its Sunset line removed (`sunset_check.py` tracks Sunset only on ACTIVE entries).
`run_no_scope_kimi.py` now sends `--thinking` explicitly and stamps what was sent. Standing rule (kept):
**a regime that matters is a property of the RUN, sent and stamped — never inherited from a vendor
default, because an inherited default leaves no trace to contradict.** Retarget-class sweep over 7
drivers: the class is one file (a capability claim that survived a model retarget). OQ-388 kimi
off-arm repriced (~$43), not bought.
Pointers: OQ-346, OQ-388, `audits/2026-08-25_oq342_section9_hard_seed_read/driver_capability_sweep.md`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*


## 2026-08-26 — [tripwire] kimi-k2.6 reasons BY DEFAULT (not "mandatory"): the legs are labelled right, but a stale capability claim suppressed an experiment for months
**Files:** agent/run_no_scope_kimi.py, python/audits/kimi_profile_battery.py, ISSUES.md, audits/2026-08-25_oq342_section9_hard_seed_read/kimi_default_check.py
**Tier:** tripwire

**The question, and why it was worth an API call.** `run_no_scope_kimi.py` `_body/3` has only ever
sent `{model, messages, max_tokens}` — no thinking toggle, ever. So what does k2.6 DO with no
toggle? If its server-side default were thinking-OFF, `testsets_kimi` / `testsets_kimi2` would be
thinking-**unspecified** legs that had been read as off — a corpus-labelling defect baked into the
adopted coherent set, reaching OQ-343's just-closed (a)+(b).

**Measured live, three arms** (`audits/2026-08-25_oq342_section9_hard_seed_read/kimi_default_check.py`):

| arm | sent | `reasoning_content` chars | completion tokens |
|---|---|---|---|
| **no toggle** (what every kimi leg was generated with) | bare body | **887** | 274 |
| `thinking:{type:disabled}` | explicit off | **0** | 7 |
| `thinking:{type:enabled}` (positive control) | explicit on | **842** | 266 |

**k2.6's default is thinking-ON**, matching the ~11.7k reasoning tok/story measured at the
2026-07-19 pilot. The positive control makes arm B's zero a *tested* absence rather than a blind
probe. **Reproducibility, recorded rather than smoothed:** the check ran twice and the char counts
did NOT reproduce (887/842 vs 930/861) — generation is stochastic, so only the three-way SEPARATION
is the result; arm B was exactly 0 on both runs.

**THE FEARED DEFECT IS ABSENT.** The kimi legs are thinking-ON and are read as thinking-ON at every
live surface — `AGENTS.md:1185`, `bulk_corpus_generation.md` §6 + §7b, ISSUES OQ-78's regime note,
OQ-343's "third thinking-on model", the driver's own header. **OQ-343's close stands and the
coherent set is unaffected.**

**WHAT IS REAL, and it is the more interesting half: the word "mandatory" was false, and a false
capability claim is worse than a false measurement because it stops anyone looking.** Arm B proves
reasoning is *disableable* on k2.6. The claim entered as a statement about **K3** (which genuinely
forbids disabling) and was carried across a model change into a driver whose `DEFAULT_MODEL` is
**k2.6** — then propagated into `kimi_profile_battery.py`, OQ-78's regime note, and OQ-343's prose.
Its effect: **no kimi thinking-off arm was ever built, because "mandatory" reads as IMPOSSIBLE
rather than as UNPLUMBED.** A cheap missing arm became an apparent law of nature. Corrected at
every live site; dated audit dirs left as the point-in-time records they are.

**The generalizable tripwire:** *a capability claim about model A, carried into code whose default
is model B, is a claim nobody re-checked.* The tell is a justification whose named subject is not
the code's actual target — here the comment said "K3" three lines above `DEFAULT_MODEL = "kimi-k2.6"`.
Unlike a wrong number, this class produces NO wrong output; it produces an experiment that is never
run, so nothing goes red and no artifact disagrees with anything. Route: the kimi thinking-off arm
is a small driver change (plumb `--thinking` into `_body/3`, gated to non-K3) plus a spend-go —
**OQ-388**.


## 2026-08-25 — [tripwire] OQ-380 does NOT establish that the engine AMPLIFIES: ε is one scalar, the seed fixes far more, and this corpus can never separate them
**Files:** ISSUES.md, audits/2026-08-25_oq342_section9_hard_seed_read/WRITEUP.md, docs/technical/bulk_corpus_generation.md
**Tier:** tripwire

**The inference to refuse.** OQ-380 shows an engine-side agreement excess surviving ε-conditioning
on all 3 cross-model pairs (h1 p=.006/.002/.028, verdict p=.0005/.033/.0005, signature
p=.002/.046/.0035). The reading that wants to follow is *"the engine amplifies a real seed-keyed
input signal."* **It does not follow.** That inference requires ε to be a **sufficient statistic
for the input**, and ε is a single scalar over the authored text. The seed also fixes topic,
entities and scenario shape — none of which ε captures. Two legs authored from the same seed share
all of that, so their outputs can agree beyond ε-conditioning **with the engine contributing
nothing**.

**What OQ-380 actually establishes:** *residual seed-keyed output agreement not explained by ε.*
Amplification is one explanation; shared input structure orthogonal to ε is another; the design
separates neither. **And it cannot be fixed by re-analysis** — every leg is authored from the same
1005-seed pool, so input-side sharing is structural and permanent for this corpus, not a confound
to partial out. The design that could attribute the excess to the engine is **disjoint-seed
authoring** (non-overlapping pools). That is a full regeneration spend and is DECLARED AS A DESIGN
LIMIT rather than minted: naming it is cheaper than chasing it. **Trigger for revisiting:** the
moment the amplification claim starts doing work in a paper section, an essay, or another OQ.

**§11 line this supports:** *this corpus can measure within-seed cross-model agreement, but cannot
cleanly attribute it to the engine.*

**HEADLINE RETIRED — do not quote "h1 37% vs authored ε 9%"** (it was in OQ-348's own title until
today). It compares **exact-match on a near-continuous authored value** against **banded
categorical**, which have different chance rates by construction, so the ratio partly measures its
own asymmetry; and OQ-348's ruling already concedes ε was always above chance (~2–7% cross-leg
marginal). Carry this instead: **after conditioning on exact ε strata a small, consistent,
significant excess remains in h1 / verdict / signature (p ≈ .0005–.046 over 3 pairs), and the raw
gaps shrink from ~+15–20pp to ~+1–3pp.** The shrinkage is the finding.

**Same-day companion correction (§9, OQ-342).** The reported hard-seed figure is now the
**variance-matched** R (**0.599** nemotron / **0.582** stealth), not the pre-registered 0.601 /
0.589. The pre-registered null was noise-asymmetric with its own observed arm — one random side vs
two — which inflates T95 and biases R toward row 4, the verdict it produced. Both are tabled; the
pre-registration is preserved unedited. **The rule this instances:** when an in-session correction
shows a design was tilted toward its own result, the corrected estimator becomes the headline —
leaving the original as the headline forces the next reader to rediscover the concern in order to
learn it was handled.


## 2026-08-25 — [landed] OQ-342 umbrella CLOSED on its own bar: §9's hard-seed question answered (a TESTED absence), OQ-344's counter had no consumer at all, and OQ-343's headline held on the coherent set
**Files:** ISSUES.md, docs/technical/bulk_corpus_generation.md, python/story_repair.py, agent/generate_kernel_corpus.py, audits/2026-08-25_oq342_section9_hard_seed_read/WRITEUP.md, audits/INVESTIGATIONS.md, .claude/skills/plan-review/RUNS.md
**Tier:** correction-key

OQ-342 umbrella closed. §9 hard-seed read: row 4 `just_misauthored`, a TESTED absence — cite the
**variance-matched** R 0.599 (nemotron) / 0.582 (stealth), not the pre-registered 0.601 / 0.589.
Corrections: (a) OQ-344's claim that remaps are "reported for free" was FALSE — `stakeholder_role_remapped`
had zero readers; now persisted to a per-run `repair_stats.json`, forward-only (no existing leg carries it).
(b) The "19-leg coherent set" is 18 model legs at `a3966e7` + a live leg that has since moved — do not cite
the 19th as in it. (c) OQ-343's headline held on the coherent set (largest move 1.0pp, no sign flip).
Pointers: `a3966e7`, `e03e2210e`, OQ-342, OQ-343, OQ-344, OQ-378, OQ-386, OQ-387, OQ-388, `audits/2026-08-25_oq342_section9_hard_seed_read/WRITEUP.md`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*


## 2026-08-25 — [landed] `plan-review` recalibrated on its first NEGATIVE falsifier reading: 2-round cap, fixer proportionality + an explicit decline, a plan size budget, a required falsifiability pass, and post-impl annotation now GATED
**Files:** .claude/skills/plan-review/SKILL.md, .claude/agents/repo-blind-reviewer.md, .claude/skills/plan-review/RUNS.md, python/runs_ledger_check.py
**Tier:** landed

`plan-review` recalibrated, not retired, after run `2026-08-25-3`'s first NEGATIVE falsifier reading:
loop round cap 2 (cost/finding rose ~6× over four rounds; the fresh-eyes pass stayed cheapest); the
fixer states the SMALLEST change and may DECLINE; plan size budget (skill plans measured ~2.5× baseline;
worse execution NOT shown); reviewer owes a `FALSIFIABILITY:` block; `runs_ledger_check.py` second arm
flags a landed row with empty `post-impl gaps` >7 days past planning (kept separate from the grammar arm).
Pointers: `.claude/skills/plan-review/RUNS.md` runs `2026-08-25-3`, `2026-08-21-3`, `2026-08-24-1`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-25 — [tripwire] The never-run `gauge_fixed` prediction: REFUTED — and the restricted-view instrument is far weaker than its own accessibility table implies (`partial` == `full`, three types unreachable, beneficiaries discarded)
**Files:** prolog/constraint_indexing.pl, prolog/dirac_classification.pl, audits/2026-08-25_gauge_fixed_prediction/, ISSUES.md, docs/design/design_gaps.md, blog/2026-08/benter_structural_blindness/
**Tier:** tripwire

Phase A of the Benter / structural-blindness arc (plan `i-was-thinking-about-toasty-kite`, commits
`25f92b3f4` + `81e79a013`; full record `audits/2026-08-25_gauge_fixed_prediction/WRITEUP.md`,
**Fired:** live). The prediction pre-registered in the source comment at
`constraint_indexing.pl:798-799` — *{(C,Ctx) : `classify_from_restricted` ≠ `dr_type/3`} should
equal {(C,Ctx) : `gauge_fixed` = true}* — had never been executed. Run over the live leg (258
stories / 285 members × 4 canonical contexts = 1140 rows, manifest `2026-08-25T02:36:02Z`):
**REFUTED, globally AND inside its own stratum** — 255 of 261 evaluable stratum rows sit in the
dissent cell `agree ∧ fixed=true`; 6/261 (2.3%) on the confirming diagonal. Source comment
annotated after the verdict existed (comment-only; diff over non-comment lines empty, probe re-run
exit 0 + mtime advanced + `rows.tsv` byte-identical). OQ-381/382/383 minted; GAP-30 note added.

**TRIPWIRE A — `restrict_by_access(partial, …)` is BYTE-IDENTICAL to the `full` clause
(`constraint_indexing.pl:899-902`).** Both call `get_true_metric/3`. Every `partial` cell in
`feature_access/3` is therefore a label with **no effect on any value**, so five of the six power
levels are functionally unrestricted on the continuous metrics and **only `powerless` is genuinely
restricted** (via `none` → χ fallback and `felt_only` → χ proxy). Anyone reasoning about the
accessibility table as a graded scale — or adding a row to it — is reasoning about a gradient that
mostly does not exist in the code.

**TRIPWIRE B — `restricted_classify/7`'s type vocabulary is a STRICT SUBSET of `dr_type`'s, so
"restricted disagrees with full" is mostly a missing branch, not an epistemic effect.** It emits
only {mountain, snare, rope, piton, indeterminate}; `scaffold`, `tangled_rope` and `naturalized`
are **unreachable**, forcing 343/1140 rows to disagree or abstain for vocabulary reasons alone
(largest single class: `dr=scaffold → restricted=rope`, 105 rows). Symmetrically, its mountain and
snare thresholds are hardcoded literals **numerically identical** to the config params the real
cascade reads (7/7 checked: mountain 0.05/0.25, snare 0.66/0.46/0.60, rope 0.35/0.45), which forces
agreement at exactly the two types `gauge_fixed` fires on — **all 253 snare rows agree, 253/253.**
Any future comparison of these two classifiers must state both directions or it is scoring an
instrument against a near-copy of itself.

**TRIPWIRE C — `classify_from_restricted/3` DISCARDS the beneficiaries slot
(`constraint_indexing.pl:947-953`).** The restricted view computes `KnownBeneficiaries` via
`restrict_beneficiaries/3` (`:921-931`) and binds it to `_KnownBen`, unused. The `beneficiaries`
column of `feature_access/3` reaches **no classification path at all** (Pattern 1 shape; not fixed
— engine change). `observer_accessible/3` has no consumer outside its own module;
`classify_from_restricted/3` has three (`abductive_triggers.pl:885`, `diagnostic_summary.pl:313`,
`quantum_verification_report.pl:345`), so these confounds ARE consumer-visible.

**TRIPWIRE D — `dr_type = mountain ⟹ gauge_fixed = true` is a THEOREM of the canonical site, not a
corpus fact.** Real `mountain` requires `effective_immutability_for_context(Ctx, mountain)`, and
measured over the canonical four: powerless (biographical,trapped) **yes**, moderate
(biographical,mobile) **no**, institutional (generational,arbitrage) **no**, analytical
(civilizational,analytical) **yes**. So a mountain row always has a differing sibling context. All
8 live mountain rows are `fixed=true` and sit only at powerless/analytical (4+4). Do not read a
`gauge_fixed=true` on a mountain as evidence of anything.

**CORRECTION-KEY — OQ-205's `get_true_metric` 0.0 fix landed on ONE of three ingest sites.** The
comment at `:906-910` says *"absence of an authored ε reads `unknown`, never a fabricated 0.0"* and
sits directly above two sibling clauses that still fabricate `0.0` (`suppression_raw`, `theater`),
where the real path's `drl_core:get_raw_suppression/2` returns `unknown` and
`classify_from_metrics/6` fails closed on a non-number. **Exposure measured at ZERO stories over
two legs (live 27/285 members, all `*_contradictions.pl`; `testsets_kimi` 0/1005) — LATENT, not
live**, reachable only via a hand-authored or repair-stripped story. Not fixed (engine behavior
change, forbidden by the plan's rail); no OQ minted yet. This is the *value-class ruling applied at
one site instead of enumerated across ingest sites* failure named in CLAUDE.md.

**RECURRENCE (not a discovery) — `_step_commit` is cid-scoped, so a topic run that mints a KERNEL
leaves the kernel's `_contradictions.pl` meta-file UNTRACKED while its own manifest counts it.**
Phase C (`benter_hkjc_parimutuel_2026`) committed 11 files for 5 stories at `13cd510d2` and left
`prolog/testsets/beatability_of_the_take_contradictions.pl` untracked; the same run's manifest read
`n_constraints 291 / axiom_contradiction 28`, so on-disk 291 vs in-git 290 — a fresh clone would
have disagreed with the committed manifest. Committed at `40c0e2138`. **This has now happened at
least twice with the same shape**, and the prior instance is recorded in the census baseline's own
provenance entry 1: *"topic run blind_reviewer_jurisdiction_2026 landed
blindness_decomposition_kernel_contradictions.pl (commit `2f73ce34` tracked it; the emitting run
`f32fe86b` did NOT, being cid-scoped)."* The `corpus census` gate row is what catches it — it went
RED on the 27→28 stratum move and was re-pinned with cause (provenance entry 11) only AFTER the
file was committed, so the pin records a move that is in git rather than a commitless one. **No OQ
exists for the underlying `_step_commit` gap.** Counting note: an unfiltered
`git ls-files 'prolog/testsets/*.pl'` reports 297, not 291 — git's pathspec `*` crosses `/`, so it
also counts the 7 files in the `gfbatch1/` run-tag subdir that the loader's non-recursive glob
excludes. Filter to `^prolog/testsets/[^/]*\.pl$` before comparing disk to git.

**Method notes worth reusing.** (1) The plan's four agreement atoms were extended to five: the
restricted cascade's catch-all returns `indeterminate`, a non-answer that both live consumers
already treat as one (`trigger_epistemic_trap/3` excludes it; `probe_context_gap/4` maps it to
`agrees`) — scoring it `disagree` would let a non-answer satisfy the prediction. (2) The planned
fixtures for cells (a) and (d) were NOT built: both occur naturally **with natural declines**, and
a natural instance outranks an authored decoy. (3) Cell (c) was attempted with 4 adversarial
fixtures and declined 16/16 — structurally (tripwire D, plus snare gate identity), not by sparsity.
(4) Disagreement is **not monotone** in the table's listing order (institutional 54.0% > powerless
49.2% > moderate 20.4% > analytical 10.6%) — a vocabulary artifact, logged so a later reader does
not promote it into an epistemic result. (5) `trigger_epistemic_trap/3`'s metric gate is satisfied
on 107/285 constraints and **48 of those have `dr_type = unknown`** — the full-data classification
did not happen at all, and the trigger reads that absence as a difference.

## 2026-08-25 — [tripwire] The coherent 19-leg reclassify: the 15-commit dirty artifacts were BEHAVIORALLY IDENTICAL to clean HEAD; the situation-fixed core is 6/871; OQ-348 landed in its unnamed cell — and two silent stratum-enumeration traps are now measured
**Files:** outputs/pipeline_output.*.json, python/audits/oq347_coherent_reclassify.py, python/audits/oq347_prereg_diff.py, python/audits/situation_fixed_core.py, python/audits/permutation_null.py, python/audits/oq347_stratum_split.py, python/audits/leg_diagnostic_table.py, audits/2026-08-25_oq347_coherent_reclassify/, prolog/testsets_nemotron/, prolog/testsets_nemotron_think/, audits/2026-08-21_flash_regime_vs_redraw/epsilon_distance.py, audits/2026-08-22_oq345_stakeholder_backfill/backfill_diff.py
**Tier:** tripwire

OQ-342 step (3) / OQ-347 steps 2–4 executed (plan `next-ethereal-clarke`, run row `2026-08-25-2`;
full record `audits/2026-08-25_oq347_coherent_reclassify/WRITEUP.md`, **Fired:** live). All 19
legs reclassified at ONE clean HEAD **`a3966e7`** and ADOPTED at
`outputs/pipeline_output.<leg>.json` — **TRIPWIRE 5 of 2026-08-23 is DISCHARGED: every leg
output is now reproducible from a commit.** The pre-registered diff read `per_constraint`
IDENTICAL (0/0/0) on all 17 unchanged legs, so every number measured on the old 15-commit /
16-dirty set stands. The rescued legs (nemotron +4 → 1000, 5 seeds declared short;
nemotron_think +2 → 1005 COMPLETE, tag `+seed_rescue1`) changed only in the 14 corpus-relative
ensemble-refit keys; verdict_join/h1_band/signature/claimed_type/ε: 0 changes on pre-existing
ids. Situation-fixed core: **6 of 871 (0.7%)**, stratum-stable, excluded-id list recorded for
the OQ-378 rerun. OQ-348's permutation landed in the UNNAMED cell — authored ε itself beats the
seed-permutation null on all 3 cross-model pairs — OQ-348 is now `blocked_on_human`. OQ-345 and
OQ-347 resolved; OQ-376/377/378/379 minted.

**TRIPWIRE A — a stratum join keyed on the DIRECTORY name reads dead on the whole Flash family,
silently.** `story_provenance` field 5 carries the DRIVER name: `testsets_flash*` stories carry
`no_scope_rebuild_gemini*` (five legs, ~4,800 stories, no error raised). Measured 2026-08-25:
flash = 754 `no_scope_rebuild_gemini` + 206 `+stakeholder_backfill`.

**TRIPWIRE B — haiku's 505 June-originals carry BARE `no_scope_rebuild`, no leg suffix at all.**
A pattern requiring `no_scope_rebuild_<something>` misses all 505 and reports the leg as 455
stories — 47% coverage presenting as complete (Pattern 6). haiku = 505 + 455 = 960 ✓. Both traps
(A, B): enumerate strata by parsing field 5 of the multi-line `story_provenance/8` term
(`leg_diagnostic_table.PROV_RE`, `re.S`) — never a line-oriented grep on a leg-name-derived
pattern; a single-line grep returns empty, which reads exactly like "no strata found". Promoted
to CLAUDE.md (Critical Distinctions, live-legs paragraph) as one pointer line.

**RULING ROUND (operator, same day) — the unnamed cell was the correct result and the null was
MIS-SPECIFIED, not a third hypothesis.** ε is downstream of the shared 1005-seed pool, so it
cannot be the negative-control arm a marginals-only permutation needs; cell (beats, beats) was
predictable from the design. Re-specified and RE-RUN rather than reasoned over: (1) the
ε-conditioned permutation (within exact (ε_A,ε_B) strata, invariance control asserted) shows the
engine-side excess SURVIVES on all 3 cross-model pairs — small (h1 +1.5 to +2.6pp over the
conditioned null) but consistently significant; most raw same-seed agreement is input
passthrough. → OQ-380 (resolved at mint), OQ-348 open for the operator's reading. (2) The core
independence null: marginals predict a core of **0** (max 0 in 2000 permutations) vs observed 6,
p=0.0005 — the core is real joint structure; report the EXCESS, never the bare count. The
zero-diff result (17 legs identical) is INDEPENDENT of this reframe and unqualified. Prior-art
sweep run: the "9%≈chance" family corrected at KNOWN_STATE 2026-08-22 (stealth line), OQ-343's
"only 12%", and OQ-348 itself.

**TRIPWIRE C — a whole-record diff on a GROWN corpus cannot satisfy "n_changed == 0 outside
<field>": the ensemble-refit keys move BY CONSTRUCTION.** Adding stories refits
MaxEnt/Wasserstein/Arakelov for every pre-existing record (14 corpus-relative keys moved on
996/996 and 1003/1003 pre-existing ids here, with ZERO structural-field changes). An unqualified
n_changed==0 assertion contradicts its own carve-out one sentence later — the same defect class
the plan's round-1 fresh seat caught in prose. Check grown-corpus diffs against the STRUCTURAL
fields (h1_band, signature, claimed_type, base_extractiveness, verdict_join) and report the
refit keys with counts; `python/audits/oq347_prereg_diff.py` is the template.

**Also landed:** ε absence-coercion fixed at `epsilon_distance.py` + `backfill_diff.py`
(exclude-and-count, two-sided selftests; 0 numbers changed — absent ε is 0 on every model leg).
NEW: the CANONICAL `outputs/pipeline_output.json` carries **27 absent-ε records** (raw twin 27;
dead `pipeline_output_testsets_head.json` 11) — live input for any OQ-377 census site reading
the canonical. `backfill_diff.py`'s AFTER arm now defaults to the PRESERVED §9 copy
(`outputs/_arms_oq345_2026-08-25/`, md5s in the audit dir) — §9 is pinned to
`pipeline_output.haiku.json` @ `0f432fb` / `pipeline_output.flash.json` @ `2ce8e18`, NOT to the
adopted coherent files.

## 2026-08-24 — [tripwire] OQ-356 RESOLVED: the OQ-60 sweep's third ingest guarded — and TWO of this fix's own acceptance criteria turned out to be checks that could not fail
**Files:** prolog/giant_component_analysis.pl, prolog/tests/test_purity_absence.pl, audits/2026-08-23_oq352_report_driver/purity_guard_sweep_v3.py, audits/2026-08-24_oq356_purity_guard/, ISSUES.md
**Tier:** tripwire

`giant_component_analysis.pl:1278` compared `effective_purity/4`'s result with `EP >= 0.0` and no
`number/1`. Under OQ-60 path 0a `unknown` is a RETURN VALUE, so the `catch(..., _, fail)` one line
above intercepted nothing and the comparison threw `type_error(evaluable, unknown/0)` — killing the
whole Phase-3 contamination block on **17 of 20 corpora**. Landed as a single-pass partition
(`count_by_action_band/8` → `/10`, `partition_scorable_purity/4`) plus a coverage line and six
plunit controls. `giant_comp` now completes everywhere it was throwing; `archives/datasets/original_v6`
runs rc=0 in **1247 s** where it threw at 221 s. Full evidence: `audits/2026-08-24_oq356_purity_guard/WRITEUP.md`
(**Fired:** live). Sibling artifacts sited in `audits/2026-08-23_oq352_report_driver/` by operator ruling.

**TRIPWIRE 1 — a MONOTONICITY criterion over the Phase-3 collapse table is a CHECK THAT CANNOT
FAIL on most legs, because the table is CONSTANT.** OQ-356 pre-registered "ND non-decreasing, NS
non-increasing across the ten cap rows" as the criterion that would catch plausible-but-wrong
numbers. Measured: on `testsets_haiku`, `testsets_haiku2` and `testsets_haiku3` **all ten cap rows
are IDENTICAL**, so the invariant is satisfied by a constant sequence and no value of the guard
could violate it. It is a live, PASSING discriminator only on `archives/datasets/original_v6`
(NS 225→215→214, ND 431→456→459 over caps 0.10–0.30). Cause measured two-sided, not guessed:
`Contam is min(Cap, RawContam)` binds only above the cap; there is NO memoization in
`drl_purity_network`; max observed RawContam is 0.134/0.136 — ABOVE the sweep's lowest cap, so the
cap does bind — yet sweeping 0.10→1.00 moves 1 of 995 members (haiku2) and 3 of 993 (haiku3), never
across a band edge. **The surviving claim is about the sweep's RANGE: on every leg measured the
table SATURATES at or below the default cap 0.30, so caps 0.40–1.00 reproduce the 0.30 row exactly
— 8 of 10 rows on v6, 10 of 10 on the haiku legs.** Filed as OQ-374. Anyone citing a Phase-3
contamination number needs this first; those numbers are DECLARED UNVALIDATED (OQ-353/OQ-354).

**TRIPWIRE 2 — the instrument's own positive control is a RATCHET unless its fixture is frozen,
and this is now the second instance in one instrument.** `purity_guard_sweep.py`'s control asserted
*"fires on `giant_component_analysis.pl:1278`, declines on both guarded siblings."* This commit
FIXES `:1278`. Scanned against the live tree afterwards, the "fires" half CANNOT fire, the control
passes **vacuously**, and it still prints `=> sweep DISCRIMINATES` — the same defect class the OQ is
about, reproduced inside the instrument built to detect it. Repair: the pre-fix predicate text was
snapshotted BEFORE the edit (`audits/2026-08-24_oq356_purity_guard/fixtures/count_by_action_band_prefix.pl`,
with a line-offset map and md5) and the control's "fires" half points at the FIXTURE; the "declines"
half stays on the live tree. **Generalizes: freeze a fixture for any control whose trigger is a
live-tree defect** — proposed as a `build_discipline.md` addition, in the *A control must witness
that it is CALLED* / *availability is not automatic* family, one level in: not "was the control
invoked" but "can its trigger still EXIST". Two instances surfaced here (`:1278`, fixed; `:596`,
held out by ruling), and both would evaporate from a live-tree scan for different reasons.

**TRIPWIRE 3 — an excluded-count is BROADER than "unknown", and naming it `NUnknown` would break
the conservation identity as a FALSE ALARM ATTRIBUTED TO THE GUARD.** The rejecting conjunction
drops three silently different populations — (a) `effective_purity` succeeds with a NON-NUMBER,
(b) it THROWS, (c) it FAILS — and a fourth the pre-existing filter already dropped, (d) a NUMBER
below 0.0 (the -1.0 gate-fail sentinel). Measured on `testsets_haiku`'s giant component: the 10
excluded split **4 (a) + 6 (d)**, 0 (b), 0 (c). The 4 are exactly the "4 unknown-purity GC members"
OQ-356 names, so that figure and `NExcluded=10` are two different populations rather than a
discrepancy. **The same conflation appeared in the PLAN's own expected value** and would have read
as a stop-and-ask: V6c required `NExcluded == 0` on the two degenerate legs, reasoning from "zero
unknown-purity members"; measured 1 and 2, every one of them cause (d). Cause (a) is 0 on both, as
predicted — so the invariance argument held (all ten count rows byte-identical pre/post, machine-
checked) and no count moved. **When you write an expectation about an excluded set, name which of
the four causes you mean.**

**AND THE TRAP RECURRED ONCE MORE, IN THE PRINTED LABEL — caught before publication, corrected in
a fifth commit rather than after push.** The first implementation named the VARIABLE correctly
(`NExcluded`, not `NUnknown`) and then printed *"members with no numeric effective purity"*,
which means `NUnknown` and is FALSE of 6 of those 10 members. An artifact asserting something
false about its own number, on 17 legs that had never published a Phase-3 figure. Corrected to
*"excluded from the bands (no effective purity, non-numeric, or numeric below the 0.0 floor)"*.
**Naming the count correctly does not name the label correctly — they are two separate acts, and
the second is the one a reader sees.** Re-certified with the control that already existed: V6c
re-run on both degenerate legs, count rows byte-identical to the pre-fix capture AND to the
pre-relabel post-fix run. The parser was re-anchored on the two counts and the word `excluded`
rather than on the prose, so a future label change fails LOUD rather than reading blind.

**TRIPWIRE 3b — DEGENERACY MUST BE DEFINED AGAINST CAUSE (a), NEVER AGAINST `NExcluded`, and the
invariance oracle is ONE TENTH as wide as it reads.** OQ-356's non-witness taxonomy defines
`haiku2`/`haiku3` as degenerate because they have "zero unknown-purity GC members, so the
conservation subtrahend is zero". Measured, that premise is false: `NExcluded` is 1 and 2, all
cause (d), so identity (2) is NOT vacuous there — against the actual exclusion population those
legs are **weakly non-degenerate**. What is true is that they have zero cause-(a) members, so the
guard changes nothing on them: that is what makes them non-witnesses *for the guard* and perfect
*invariance oracles*, and the two readings come apart. Separately, because the ten cap rows are
identical to each other (tripwire 1), **"all ten count rows byte-identical pre/post" is ONE
DISTINCT ROW compared ten times** (3 distinct on v6). The oracle is real and fired twice; its
width is 1, not 10. Anything later computed across those rows inherits the same factor — filed on
OQ-374, because saturation deflates every downstream check built on the table's SHAPE.

**Also landed / recorded.** (i) The `count_by_action_band` widening returns `NKept` and `NExcluded`
**accumulated independently** — deriving `NKept` as `|Members| - NExcluded` would make the partition
identity true by construction, i.e. this OQ's own defect class; do not collapse `/10` to `/9`.
(ii) TWO identities, not one — `NS+NB+NW+ND == NKept` (band coverage) and `NKept+NExcluded ==
|Members|` (partition totality) — so a band-coverage bug cannot masquerade as a guard bug.
(iii) `effective_purity/4` measured SEMIDET on 2,241 members across three legs (with a live
multiplicity control), which is what licenses replacing `findall/3` with a single-pass if-then-else.
(iv) The repaired find-criterion is reachability-keyed and interprocedural and PASSES its
pre-committed held-out acceptance test: it surfaces `giant_component_analysis.pl:596`
(`in_float_range/3`, found by hand and withheld from every expected-findings list) unaided, with the
full chain. v2's criterion was structurally blind to it at ANY window width. **No gate row shipped**
— promotion is earned by a post-repair discrimination record and is filed as OQ-373 with a
machine-readable `blocked_on_condition` watcher, verified BY EXECUTION to route to BLOCKED (not
BLOCKED-ON-YOU, not WORKABLE NOW). (v) OQ-356's headline overclaim corrected in place: the block has
reached completion exactly twice, both on degenerate legs; checked and recorded that OQ-352's
founding argument does NOT inherit the stronger form. (vi) v6's `giant_comp` ceiling is now
derivable at **1247 s**, ~3.5x the `~6 min at n=3380` comment in `run_pipeline.py`, which described
a run that never completed. (vii) New OQs: **OQ-371** (`in_float_range/3`, REAL, held out on
witnessability — a guard there has no witness once `:1278` is guarded), **OQ-372**
(`one_hop_ep_safe/3`, LATENT — unreachable today by CALLER discipline, witnessed by fpn completing
3328/3380 rows on v6), **OQ-373**, **OQ-374**.

**ONE PROMOTION TO CLAUDE.md, and it is the find-criterion this arc yielded rather than any of its
four defects.** *A check that CANNOT fail witnesses nothing* was already always-loaded and carries
the falsifiability question (*what value would make this line fail?*). Appended as a clause: the
**SECOND** question, ***is the NAME true of everything it counts?*** A check can be perfectly
falsifiable and still lie, because the label, the variable or the pre-registered expected value
names a narrower population than the thing measures — and unlike a vacuous check, **this failure
mode PUBLISHES**. Ask both of every criterion, control, printed label and expected value,
INCLUDING of your own repair: the first clause of a corrected line is as suspect as the
parenthetical (the coverage line's *"N of M have a numeric effective purity"* was false too, not
just its parenthetical). Warrant for promotion: four instances inside this one OQ — a control pair
that could not exist, an identity true by construction, a criterion holding only because its input
was constant, and a count named right whose label meant something else — two of them invisible to
review and caught only at execution; plus a second recorded run with the same shape
(`.claude/skills/plan-review/RUNS.md` `2026-08-21-3` gap (1)). It lands as a CLAUSE on an existing
bullet, not a new section — the cheapest form, and the one most likely to actually get asked.

**AND ONE ADOPTION THAT WAS DELIBERATELY *NOT* PROMOTED.** *Freeze a fixture for any control whose
trigger is a live-tree defect* (tripwire 2 above) was ruled ripe by the operator and is now ADOPTED
as case law in `build_discipline.md` — but declined for CLAUDE.md under bias-to-history: the
trigger is narrow, and its adjacent principle (*when a detector will follow, preserve the defective
state deliberately*) is already always-loaded. Both decisions are recorded in that file's
declined-promotions ledger, which now shows the bar being CLEARED as well as applied.

**AND A FRAMING CORRECTION ON OQ-374, which changes who it is blocked on.** The saturation finding
is a claim about the CORPORA's contamination distribution, not about the sweep's code: the loop,
`numlist_float/4` and the retract/assertz are all correct, and an executor who opens them will find
nothing wrong. What is mis-specified is the RANGE — max observed RawContam is 0.134/0.136, barely
above the sweep's LOWEST cap of 0.10 and far below its other nine, so nine of ten cap values sit
above anything these corpora can produce. That makes it a config/design ruling with no default
(re-specify the range / declare it a saturation demonstration / move the contamination model's
scale), not a defect, so OQ-374 now carries `blocked_on_human oq374-cap-range-scope-ruling` and
routes to BLOCKED-ON-YOU — verified by execution, not by reading.

## 2026-08-24 — [tripwire] Orchestrator-log debug: five warning classes, four of them real defects; ~3,400 lines of drift noise were hiding a framework verdict computed from zero data
**Files:** python/shared/schemas.py, python/boundary_normality.py, python/tangled_decomposition.py, python/extract_corpus_data.py, python/reports/queries/sufficiency_test.py, agent/generate_kernel_corpus.py, prolog/json_report.pl, ISSUES.md
**Tier:** tripwire

A ZEUGE run's ~3,400 warning lines hid four real defects. Tripwire, promoted to CLAUDE.md Architecture
Invariants: a new `per_constraint` key in `json_report.pl` must be registered in `schemas.py`
`PIPELINE_FIELDS` in the SAME commit — skipping it is silent (fourth recurrence; warn-vs-fatal = OQ-368).
Also fixed: `index_sufficiency.md` published SUFFICIENT from zero data (now `INCONCLUSIVE (no_data)`;
`with_classifications: 0` is NOT a measurement — OQ-370); MaxEnt replication check discarded its own 9
argmax flips and `Validation: 28/28` was Prolog-vs-Prolog (OQ-367); scipy `anderson` migrated; zero-arm
comparison declared; batch-create retry routed at all four sites (OQ-369).
Pointers: `72ec21feb`, `ace24a24f`, `1d1607db4`, `e6ce56ecb`, `af48741ff`, `b0a7c5e11`, `c1101901f`, `110b1fc4b`, `a975ad142`, OQ-129
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-24 — [landed] OQ-352 pair arm re-witnessed clean: 0 substantive diffs; `code_dirty` rescoped fail-closed
**Files:** python/run_pipeline.py, python/report_legs.py, audits/2026-08-23_oq352_report_driver/compare_dirty_vs_clean.py, audits/2026-08-23_oq352_report_driver/dirty_vs_clean_comparison.txt
**Tier:** landed

Pair arm re-witnessed at clean HEAD `86a70f0042dc`: 0 substantive diffs vs the preserved dirty set
(planted-change control fires). `code_dirty` rescoped to a fail-closed denylist (`e9ca54785`,
output-changing). Citation rule (kept): **a pre-`e9ca54785` `code_dirty: True` may mean nothing more than
an untracked file was present, so do not infer non-reproducibility from it without checking what was
actually dirty.** Any pass that commits AFTER classifying leaves its own artifact one commit stale.
Pointers: `e9ca54785`, `86a70f0042dc`, OQ-29, OQ-353, `audits/2026-08-23_oq352_report_driver/dirty_vs_clean_comparison.txt`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*


## 2026-08-24 — [landed] nemotron_think COMPLETE (1003); stale-manifest hazard closed by re-classify; four Flash legs registered late (stamp-vs-substance); OQ-364 minted (live-leg rename, deferred)
**Files:** prolog/testsets_nemotron_think/, python/shared/corpus_legs.py, python/corpus_census_check.py, prolog/schema_shape.txt, docs/technical/bulk_corpus_generation.md, audits/2026-08-21_flash_regime_vs_redraw/
**Tier:** landed

`testsets_nemotron_think` finished at 1003/1005 across three free-tier windows (auto-resume loop
self-terminated). The committed `pipeline_output.nemotron_think.json` described 732/1003 — the
stale-manifest hazard the OQ-353 instance flagged — re-classified at full n before any ingest; OQ-58
sweep rerun. Registration debt cleared: the four Flash legs are in LIVE_LEGS + stamps (19 legs,
census GREEN) and the boundary check prints `CORPUS_DIRS not in LIVE_LEGS`. Arm G caught two
rarely-authored-head drops on registration (kimi2 `measurement_basis` 3→0, flash_think
`suppression_profile` 2→0) — recorded on OQ-344. OQ-349 arm 1 first cut: vocabulary PRESENCE is
non-discriminating (100% everywhere); the ORDER cut (type-commitment before ε: 88–90% risers vs 69%
flat) is the refined instrument's target. OQ-364 minted for the live-leg rename (runbook §10 holds
the plan + census). giant_comp throws on nemotron_think (OQ-356): NOT authoring coordination_type
into model-authored stories; the code fix is the lane.

## 2026-08-25 — [tripwire] Cross-artifact reconciliation named, built and gate-wired (OQ-375) — and the plan's own red-semantics were a branch that could not fire
**Files:** docs/technical/build_discipline.md, docs/when_apparatus_sharpens_taxonomy.md, python/shared/recon.py, python/audits/oq375_wu_recon.py, scripts/gate.sh, ISSUES.md, audits/2026-08-10_oq277_rq2_crosscoding/WRITEUP.md, audits/INVESTIGATIONS.md, docs/amnesiac_institution/amnesiac_institution_v0_6.md, .claude/skills/plan-review/RUNS.md
**Tier:** tripwire

Four commits (`5cb9c2132`, `621f52f6b`, `36d320098`, `e930eb7aa`), gate GREEN after each. OQ-277
was retired 2026-08-12 because its comparison set self-disagreed under its own author's hand; the
FINDING was retired with it, the METHOD was not. Landed: the principle (`build_discipline.md` →
*Cross-artifact reconciliation*, deliberately UN-NUMBERED — `doc patterns` pins the OQ-278 index
set, and this is a positive discipline rather than a defect pattern), the library
`python/shared/recon.py`, the seed adapter `python/audits/oq375_wu_recon.py`, and gate row
`wu recon`. Tracking, riders and four open rulings: **OQ-375**. *(This line originally said
"five" against its own close line's four — caught by the post-impl evaluation, run 2026-08-25-1,
as its gap 2; a count discrepancy inside the entry about count reconciliation.)*

**FIRST-RUN ADJUDICATION: NO FORK.** An independent machine parse of the two md5-frozen Wu sources
reproduced RECON.md Finding R2 on every pin — 22 shared incidents, 12 agreeing on class (55%
agreement) / 10 disagreeing, the same 10 units, marginals catalog A1/B4/C5/D4/E8 vs dataset
A4/B3/C4/D5/E6 — and **per unit, 22 of 22** against the hand-derived `wu_unit_id_map.json` on both
class fields and the `agreeing` bit. `INVESTIGATIONS.md` line opened before the run, closed
**`Fired: no`**: pure confirmation of the hand derivation. Pins are now a regression baseline —
**if one goes red, fix the instrument; never edit a pin to match a new parse.**

**TRIPWIRE 1 — `oq277 freeze` DOES NOT GO RED WHEN A PINNED SOURCE MOVES, and a plan built on the
assumption that it does specified a branch that can never fire.** The plan for `wu recon` fixed its
red-semantics as a cross-read of that row's COLOUR: *"pins red while `oq277 freeze` is ALSO RED →
the sources moved; pins red while it is GREEN → the instrument changed."* `oq277_build_prereg.py`
is POST-FREEZE: it verifies `PREREGISTRATION.md` against its recorded stamp (fatal on mismatch) and
reports pinned-SOURCE drift as an **INFO block with exit 0**, deliberately — the check was rebuilt
2026-08-11 precisely so drift would stop being red, because a permanently-red row trains its reader
to route around it. Witnessed BY EXECUTION this session, not by code-read: two pinned sources
(`CLAUDE.md`, `docs/technical/build_discipline.md`) are drifted right now and the row prints GREEN
with both named in INFO. So the second branch is unreachable and the FIRST would have absorbed
every source move, diagnosing it as "the instrument changed" — the discrimination inverted in
exactly the case it was built for. **Repair: the adapter checks the two md5s ITSELF** against the
frozen prereg's pin table, so both branches are reachable and neither depends on another row's exit
code. Do not replace it with a cross-row colour read (OQ-375 rider 7). Generalises: *a gate row's
COLOUR is a poor channel for a second row to reason over* — the colour is a policy decision about
what should stop the gate, not a fact about the world, and it is free to change without notice.

**TRIPWIRE 2 — a `_case.md`-keyed parser over Wu's catalog silently reports Class E as 7 and the
total as 21.** The catalog's filename convention is NOT uniform: one of the 22 rows ends
`_closure.md`. This was hit during the build and is preserved as control (d) — a free negative
control, asserting the defective criterion DECLINES where the correct one fires. Related: the two
sources do NOT share a literal id space (the dataset's `id` diverges from the catalog's filename
for 3 of 22 units), but they DO share the case-document FILENAME, which the dataset carries in its
own `file:` field — so the join is mechanical and needs no hand map. R2's "the same 22 incident IDs"
is true; the key is not the one a reader would guess.

**TRIPWIRE 3 — `report legs` legitimately moved 79/79 → 78/78 controls this session, with
report_legs.py UNTOUCHED, and the drop is CORRECT.** Its "stamp: engine-free control" searches back
40 commits for one whose diff to HEAD contains no code path. This session's commits added
`python/shared/recon.py`, `python/audits/oq375_wu_recon.py` and `scripts/gate.sh`, so no such commit
remains in range and the control emits one DECLARED-UNAVAILABLE row instead of its two real rows.
**It declares rather than silently skipping, which is why this is legible at all** — but the visible
consequence is that the row's control TOTAL is history-dependent, so a bare count delta on that row
is not evidence of anything. Diagnosed by two-sided probe (dirty-tree dependence ruled out; count
stable at 78 across repeated runs).

**A defect in this session's own output, caught by the run's find-criterion** (*what value would
make this fail, and is the name true of everything it counts?*): `wu recon`'s GREEN summary printed
"54% agreement" from integer floor division while its own report line and every citing text say
55%. Fixed to round, with a comment saying why. Recorded because it is the third consecutive run
in which the label-vs-measurement question caught something review did not.

**Consistency read at close (CONTEXT-SIGHTED, NOT a blind test — a spawned reader receives
CLAUDE.md and gitStatus by harness injection, OQ-334, and this session's commit subjects name the
reconciler).** A fresh reader was given only the new section text and the OQ-375 entry and asked
three questions. **VERDICT: PASS, 3/3.** The executor wrote the text it is grading, so the answers
are recorded verbatim rather than only the verdict — the operator's own no-context read is the only
real control:

> **Q1** (where is the reusable code / worked example): "The reusable code is `python/shared/recon.py`
> (`reconcile(a_pairs, b_pairs, fields)` + `render_report()`); the worked example using it is the
> seed adapter `python/audits/oq375_wu_recon.py`, run via `.venv/bin/python
> python/audits/oq375_wu_recon.py --check`."
>
> **Q2** (seed instance + regenerating command): "The seed instance is the two md5-frozen Wu sources
> (a failure-modes catalog and a labelled dataset sharing 22 incident IDs, per
> `audits/2026-08-10_oq277_rq2_crosscoding/RECON.md` Finding R2); the regenerating command is
> `.venv/bin/python python/audits/oq375_wu_recon.py --check`."
>
> **Q3** (second candidate + status): "OQ-341 is named as the next adapter candidate, but its status
> is DECLINED for now — its mismatch is count-level (44 sites/27 files vs. 57 matches/28 files) with
> only one side emitting per-unit rows, so there is no two-sided join for `reconcile()` to run; the
> decline reason is recorded at OQ-341's own entry."

**Also landed.** The OQ-277 WRITEUP read "IN PROGRESS, pre-spend / NO RESULTS YET" for 13 days after
the OQ closed; rewritten to the real outcome with `## Close` and `## Residue`, `matrices/` marked
permanently absent by retirement, and the evidence map completed (checked by joining the map against
`ls` with a positive control). `**Fired:** live` left UNCHANGED and explained rather than re-scored —
silently re-scoring a landed bit corrupts the rolling catch rate (RULING R6). The drifted
"RETIRE WHEN OQ-277 CLOSES" marker in `gate.sh` was re-seated beside its row and annotated as a
RESERVED ruling with its provenance hash in the comment text (`c23042181`), because its condition
FIRED on 2026-08-12 and a fired unconditioned retire-instruction is what fix-on-sight permission
executes. Appendix C row 6.2 of `amnesiac_institution_v0_6.md` said the 55% figure was "regenerated
by no repository command"; now false on one side, dated update appended, original kept as history,
`paper carriage` GREEN (EXPECTATIONS re-verified clear of that row before editing).

**PROMOTION TEST: nothing promoted to CLAUDE.md.** Tripwire 1 is the only candidate, and it is
narrow — one gate row, one audit — and is already carried at the three places someone would actually
be standing: the adapter's docstring, the `wu recon` row comment, and OQ-375 rider 7. Bias to
history; over-promotion defeats the purpose. **R1 (should CLAUDE.md carry an entry point to the
principle at all) is UNRULED and shipped as "no line"**, with the `when_apparatus_sharpens_taxonomy.md`
§4 reverse pointer as the non-ruling discovery path. Open rulings at close: R1, R2 (OQ-375's
`Priority: 3` is a proposal), R5 (the `oq277 freeze` row's fate), R6. R3 did not fire; R4 collapsed
by measurement; R7 and R8 shipped as directed. Nothing was pushed. *(Ruled later the same day,
2026-08-25: R1 no CLAUDE.md line; R2 confirmed at 3; R5 deferred to the 2026-09-10 consolidation
pass via a `**Sunset:**` line on OQ-375; R6 `live` stands — landed in OQ-375 riders 3–6 and the
WRITEUP `## Close`, commit `9ba4782ef`.)*

## 2026-08-24 — [HANDOFF] to the corpus-building instance: what the OQ-352 session owes it on `testsets_nemotron_think`
**Files:** python/shared/corpus_legs.py, outputs/pipeline_output.nemotron_think.json, python/audits/leg_diagnostic_table.py, prolog/testsets_nemotron_think/, outputs/pipeline_output.raw.json
**Tier:** landed

Handoff from the OQ-352 driver session to the corpus-building instance: the committed
`pipeline_output.nemotron_think.json` described 732 of 1003 stories (re-classify before ingest — since
done); `LIVE_LEGS` annotation stale; giant_comp threw on the leg (OQ-356). RULED: do NOT author
`coordination_type` into generated stories to route around an engine defect — the code fix is the lane.
Shared `outputs/pipeline_output.raw.json` was overwritten by v6's raw export in overlapping windows.
Count: leg was 732 at `909a4cbe0` → 1003 (+271, 0 removed).
Pointers: `cfa3a76e1`, `2041be82a`, `909a4cbe0`, OQ-236, OQ-353, OQ-356
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*


## 2026-08-23 — [landed] OQ-352: per-leg REPORT driver built; `giant_comp` found dead on 17 of 20 corpora
**Files:** python/run_pipeline.py, python/report_legs.py, python/report_legs.py, python/sweeps/regenerate_orbits.py, scripts/gate.sh, .gitignore, prolog/giant_component_analysis.pl, audits/2026-08-23_oq352_report_driver/
**Tier:** landed

**Built.** `run_pipeline.report_corpus(corpus_path, out_dir, ...)`, the sibling of
`classify_corpus`, running the Phase-2 report stages against an overlay leg into
`outputs/legs/<leg>/`: 11 stages, one fresh swipl per stage (OQ-246), strictly serial (satisfies
OQ-182 for free), 16 refusal codes two-sided by reason code, 4 recorded-outcome tokens, per-stage
retry ledger with byte counts, manifest sidecars carrying a TOP-LEVEL `corpus_hash` that
`assert_corpus_current` accepts, and `_TransitGuard` (flock + on-disk journal + signal handlers +
restore-then-refuse) for the three artifacts Prolog hard-codes to `../outputs/`. Gate row
`report legs`, fixture-only and synthetic, 58 controls, 2.6 s. CLI `python/report_legs.py`.

**TRIPWIRE 1 — `giant_component_analysis` is DEAD on 17 of 20 corpora** (16 of 19 live legs +
`original_v6`), throwing `>=/2: Arithmetic: 'unknown/0' is not a function`. `count_by_action_band/8`
(`giant_component_analysis.pl:1276-1281`) calls `effective_purity` DIRECTLY, not through the
`-1.0`-collapsing `gc_node_purity` cache, and filters `catch(...,_,fail), EP >= 0.0`.
**`unknown` is a return value, not an exception, so the `catch/3` intercepts nothing.** OQ-60
guarded two siblings (`drl_purity_network.pl:353`, `giant_component_analysis.pl:365` — the latter
in the same file, with a comment naming this exact hazard) and missed this one. **OQ-356; NOT
fixed here** (engine change, above the fix-simple-errors threshold, and the frozen prereg
pre-committed to routing it to an OQ).

**TRIPWIRE 2 — the Phase-3 contamination block has never run on ANY corpus.** Do not read
`giant_component_analysis.md`'s contamination sections as `testsets/`-derived numbers; there are
no numbers. `run_phase3` gates the block on `GCFrac > 0.10` (`:855`) and `testsets`' giant
component is 12/258 = **4.7%**, so on the only leg the stage was ever run on it prints "No
significant component found" and returns. Predictor, 20/20 across all corpora:
**THROW ⟺ (GC > 10% of network) AND (a GC member's `effective_purity` succeeds non-numeric)**.
The three that pass do so for TWO different reasons — `haiku2`/`haiku3` have zero unknown-purity
GC members inside the path; `testsets` never enters the path and would throw if it did.
Giant-component TOPOLOGY is unaffected (`compute_components` ran cleanly on all 20).

**TRIPWIRE 3 — a same-commit constraint on any per-leg sweep.** `MISSING_CLASSIFY_OUTPUT`
compares the classify output's `manifest.code_commit` to HEAD, so **every `classify_corpus` and
`report_corpus` in one witness sequence must run at ONE frozen HEAD.** Committing between them
invalidates the outputs already produced. Freeze, run, then commit.

**TRIPWIRE 4 — `_classify_timeout_for` is miscalibrated above n≈1000.** `classify_corpus` on
`original_v6` (n=3380) was killed by its own `soft_timeout` at **3701 s without completing** and
retried (`outputs/prolog_children.log`, `pid=778434 rc=TIMEOUT`). `_CLASSIFY_SECONDS_PER_STORY =
0.73` (fitted at n≈1000) predicts 41 min; the run exceeded 62 without finishing. And
`soft_timeout = ceiling // 2` assumes the failure mode is a HANG — for a legitimately slow corpus
it converts one run into `2 × 61.7 + 123 = 247` minutes. **Escape:** pass `soft_timeout=0`, which
makes `run_prolog`'s `cap = timeout if (final or not soft_timeout)` give every attempt the full
ceiling. Ruling owed (OQ-356 second-order).

**TRIPWIRE 5 — THE WITNESS ARTIFACTS ARE `code_dirty: True`; NO COMMIT RECONSTRUCTS THEM.**
Every manifest from this witness run — both pair legs' classify outputs and report sidecars at
`909a4cbe0`, and v6's classify at `2041be82a` — carries `code_dirty: True`, because the driver
fixes were uncommitted while the run executed. **OQ-353 pre-registers against these artifacts and
must know they describe a tree state no commit reproduces.** RULED (2026-08-24): the **pair arm
WILL be re-witnessed at the post-commit HEAD** — it costs ~11 min (336 s + 331 s) and it is the
load-bearing arm, so clean-checkout reproducibility is worth buying; **v6 stays as-is with the
caveat attached**, because its classify alone is 100 min and its arm is incomplete anyway
(OQ-356/OQ-363). Not left undecided, which is how it would have been decided by default.

**Cross-commit note, and the delta was VERIFIED not assumed.** HEAD moved from `909a4cbe0` to
`2041be82a` mid-run (another instance landing `testsets_nemotron_think` COMPLETE). The two arms
therefore carry different `code_commit` stamps. They remain engine-comparable because
`git diff --name-only 909a4cbe0 HEAD` was checked to lie **entirely within `json_nemotron_think/`
and `prolog/testsets_nemotron_think/`** — 543 files, 0 outside those two trees — i.e. the delta was
verified to be corpus-only by pathspec, not merely observed to contain no engine files. The filled
leg is one neither arm used.

**Also corrected:** `run_pipeline.py`'s `~6 min at n=3380` comment on `_prolog_giant_comp`
describes a run that **never completed** — the throw arrives at 221–230 s. It has never been a
measurement of a successful v6 giant_comp.

**Four driver defects caught by the driver's own controls before any result was published:**
`stages=[]` falling through a falsy test and running all eleven stages (found by the selftest's
isolation post-condition seeing eleven swipl children from a call that asked for none);
`MISSING_CLASSIFY_OUTPUT` resolving `pipeline_output_<leg>.json` while all 22 on disk are
`pipeline_output.<short>.json`; `outputs/prolog_children.log` written by a reused helper, now
ENUMERATED in the write invariant rather than excluded (suppressing it would delete the OQ-301
forensic channel exactly where this driver needs it); and a refusal table documenting three codes
it could not fire (`expected_model` accepted and never read) — caught by the plan's own
per-reason-code two-sided requirement, not by anything failing.

**A prediction made and confirmed on a fresh draw, with its mechanism corrected.**
`testsets_nemotron_think` completed at n=1003 during the run and THREW as predicted (GC
888/1003 = 88.5%, unknown-in-GC = 2). The invariance is **story-level, not a rate**: both
unknown-purity GC members (`genesis_creation_cosmology__young_earth_literal`,
`vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading`) are pre-existing in the 735-story
set committed at `909a4cbe0`, and across **+271 / -3** stories since, **zero new `unknown`
appeared**. **CORRECTION to a premise stated earlier in the same arc:** `purity_score` does NOT
return `unknown` "exactly when `coordination_type` is unauthored" — on this leg 5 stories lack
`coordination_type` and only 2 score the `unknown` ATOM; the other 3 score **`-1.0`**, the
epistemic-gate-fail sentinel, which is a NUMBER and is excluded safely by `EP >= 0.0`. Absence of
`coordination_type` is necessary but NOT sufficient for the throwing token. **Never use "lacks
`coordination_type`" as the proxy for the unknown count** (over-counts 5 vs 2 here); assert on the
token — `purity_score` succeeds AND `\+ number(P)`.

## 2026-08-23 — [landed] OQ-301 RESOLVED: the giant_comp failure regime is ABSENT (0/150) and permanently unattributable — plus a core-capture hazard cleared and an attach instrument that does not work here
**Files:** ISSUES.md, python/run_pipeline.py, audits/2026-08-17_giant_comp_segv_hang/round2_arms.sh, audits/2026-08-17_giant_comp_segv_hang/PREREGISTRATION.md, audits/2026-08-17_giant_comp_segv_hang/WRITEUP.md, audits/2026-08-17_giant_comp_segv_hang/audit_log.md, audits/README.md, audits/INVESTIGATIONS.md, .claude/skills/plan-review/RUNS.md
**Tier:** correction-key

OQ-301 resolved: 150 serial `run_giant_component_analysis` runs (swipl 10.0.2, frozen 285-file snapshot)
→ 0 failures (95% upper bound 1.98%). **Cite as "the failure regime is not reproducible on the current
system" — never "the interpreter fixed it"**: round 1's 7/100 is reported-not-witnessed, and interpreter,
corpus and `run_pipeline.py` all moved; the OQ-77/OQ-182 co-residency challenge is unresolvable in principle.
Substrate facts: `eu-stack -p` does not return on this WSL2 kernel (use `gdb -p <pid> -batch`); `%e` in
`core_pattern` is the comm at crash time, so a core file's NAME is confirmation, never the key.
Pointers: `4c55e3027`, `3c8f6d359`, OQ-301, OQ-77, OQ-182, `audits/2026-08-17_giant_comp_segv_hang/`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-23 — [landed] Out-of-cycle CLAUDE.md demotion pass (15,174 → 10,986 words); build_discipline.md glossary; first OQ-276 catch-rate reading (watcher fired, routed BLOCKED-ON-YOU); apparatus summary line corrected
**Files:** CLAUDE.md, docs/technical/build_discipline.md, ISSUES.md, python/apparatus_instrument.py, KNOWN_STATE.md
**Tier:** landed

Out-of-cycle demotion pass: CLAUDE.md 15,174 → 10,986 words, Build Discipline cut to tripwire + pointer;
every demoted detail grep-verified present in `build_discipline.md`/KNOWN_STATE first (45-keyword sweep,
0 lost, 3-string positive control). `build_discipline.md` gained a glossary. Ruled: an always-loaded surface
carries the principle, incidences are pointed to (now in CLAUDE.md Memory Consolidation Review); live-legs
paragraph rewritten to enumerate `LIVE_LEGS`. OQ-276 watcher fired; `apparatus` row fixed to count both channels.
Pointers: OQ-276
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-23 — [correction-key] `corpus_wasserstein_fracture` and `arakelov_threshold` are DRAW-DOMINATED at corpus level (sonnet2 vs sonnet3: 1.9× on the median, apparatus byte-identical); the rest of the `diagnostic` block carries a reproducible model fingerprint
**Files:** prolog/measurement_layer.pl, prolog/json_report.pl, prolog/maxent_classifier.pl, prolog/network_dynamics.pl, prolog/grothendieck_cohomology.pl, python/audits/leg_diagnostic_table.py, python/audits/five_leg_twin_comparison.py, outputs/pipeline_output.json
**Tier:** correction-key

Diagnostic block of 19 per-leg outputs vs five pure same-model redraw pairs. **Not citable cross-model
without the pair floor beside the claim:** `corpus_wasserstein_fracture` and `arakelov_threshold` are
DRAW-DOMINATED (sonnet2 vs sonnet3 1.9× on the median, apparatus byte-identical) — any pre-2026-08-22
cross-leg claim on them was k=1. Citable with the pair floor: type shares, purity coverage/bands, drift
rates, coupling categories (between/within 8–38). **Carry no information:** `boltzmann_summary` (coarsening of
`coupling_summary`), `network_stability` (`cascading` 19/19 — read `network_n_severe / n`), `contextuality.by_type`.
Pointers: `audits/2026-08-23_leg_diagnostic_table/` (WRITEUP F1–F8; also corrects OQ-236: the `coordination_type` under-author is now KIMI), OQ-61, OQ-155, OQ-175, OQ-236, OQ-239
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-23 — [tripwire] A `blocked_on_condition` edge on a `mitigated` OQ routes NOTHING; and `.claude/agents/`+`skills/` are COMMITTED, not machine-local

**Files:** `.claude/skills/plan-review/SKILL.md`, `.claude/skills/plan-review/RUNS.md`, `python/runs_ledger_check.py`, `scripts/gate.sh`, `CLAUDE.md`, `docs/technical/omega_resolver.md`, `ISSUES.md`
**Tier:** tripwire

**TRIPWIRE 1 — routing dies on the status change, silently.** `omega_resolver.ACTIVE =
{open, investigating, partial}`. `mitigated` is NOT in it. So the moment you move an OQ to
`mitigated`, it leaves the active frontier (witnessed this session: 144 → 143 active), and **any
`blocked_on_condition` / `blocked_on` edge you author on it routes nothing** — the OQ can never
appear in the menu's BLOCKED list and no watcher will ever wake it. Nothing goes red: the edge
parses, `omega check` reports 0 problems, the INDEX row renders it. It is a correct record and an
inert route, and the two are indistinguishable at the read site. OQ-337 hit this exactly: its plan
specified a ripening edge firing when OQ-338's remedy is designed, and that edge will never fire.
**If a mitigated OQ must come back on an event, the mechanism has to live where the person causing
the event is READING** — a sentence in the OTHER entry, not an edge on yours. (Whether `mitigated`
belongs in the active frontier at all is OQ-141, still open.) Not promoted to CLAUDE.md: the
audience is whoever next edits `ISSUES.md`, and this file's `Files:` routing already delivers to
exactly them.

**TRIPWIRE 2 — a premise that talked a planner out of the right remedy.** CLAUDE.md's hooks
paragraph said `.claude/settings.json` is committed and "everything else under `.claude/` is
machine-local"; `docs/technical/omega_resolver.md` said settings.json was itself *gitignored*. Both
false, and mutually contradictory — resolved against the code. `.gitignore` excludes `.claude/*`
then negates `!.claude/settings.json`, `!.claude/agents/`, `!.claude/skills/`; `git ls-files
.claude/` returns five tracked paths. **Both corrected in `f997c0a9` — the CLAUDE.md fix IS this
entry's promotion; nothing further promotes.** The cost is the point: OQ-337's constraint (3)
reasoned FROM the stale sentence to "a repo gate cannot see it on a fresh clone", called that "the
interesting part of the problem", and so ruled out the remedy that was available the whole time. A
fresh clone of a repo where a file is tracked HAS the file. R4 (operator-ruled 2026-08-23): applied
rather than presented as a diff, since there is no judgment in the edit — and ruled explicitly NOT
to generalize into a standing licence to amend CLAUDE.md.

**LANDED — OQ-337 mitigated.** The plan-review ledger's four silent append failures all traced to
one grammar defect: the run-id was claimed at PLANNING time while the ledger is only writable at
EXECUTION time. Remedy: the planner **composes** a row carrying the literal placeholder
`<allocated-at-append>` (`c4832806`), and the first write-capable session **allocates at landing**
by deriving the id from the file at that moment. Gate row **`ledger grammar`** (`4c770b13`;
reporting-only → blocking in `8a999c24` per R-B, after the first live green). 13 two-sided
controls, including a decline on the live file and an exit-1-vs-git-fatal discrimination.

**A FOURTH instance landed 2026-08-23, one day before the remedy** — the OQ-120 plan instructed its
executor to mint an id that already existed, itself already a reassignment. Caught only by an
executor re-deriving the pin and refusing. **Every one of the four was caught by a human or a
receiver's refusal, never by a mechanism.** That is what the gate row changes for the collision
half — and only that half.

**What the gate row does NOT do, recorded because a green row invites the opposite reading: it
cannot see a MISSING append.** A run that never landed a row leaves the file perfectly grammatical.
The absence detector OQ-337 specifies was not built; the burden is recorded **UNMET**, and the
argument that the absence class is removed by construction is a prevention claim with no positive
control (its prediction is a non-event). Pending R-A.

**Also open:** R1 (whose decision the landing-chain grammar was — planner-designed, ratification
and attribution both unresolved), R3 (allocate-at-landing closed the collision class *and* the
race's landing-time witness with it — the harmful race now surfaces only as a gate red after the
fact, the benign interleaving leaves no trace), R5 (deliberately open — an unreconstructible
planning date cannot write fields 1–2 and cannot mark them `UNRECORDED` either; no instance exists
to design against). R2 ruled runs-EXECUTED, with the undercount stated affirmatively in RUNS.md's
own head note rather than hedged: a shelved plan's rounds are real spend this file does not count.

---

## 2026-08-23 — [tripwire] A gate criterion can be UNSATISFIABLE BY CONSTRUCTION and survive seven review rounds — two did, in one gate

**Files:** `prolog/maxent_classifier.pl`, `prolog/drl_core.pl`, `prolog/constraint_indexing.pl`, `audits/2026-08-21_oq120_epsilon_boundary/`, `audits/2026-08-23_oq120_epsilon_boundary_v2/`, `ISSUES.md`
**Tier:** tripwire

**The tripwire, for anyone authoring a pre-registered gate.** OQ-120's Phase 0 gate was
blind-reviewed six rounds plus a fresh-eyes pass. **Two of its criteria could not come out false**,
and neither reviewer nor six negotiated revisions caught either:

1. **G0 required "none attribute to `snare_epsilon_floor`" and never defined *attribute*.** The bit
   flips at every ε = 0.46 crossing **by construction**, so the test was unsatisfiable wherever any
   transition existed there. Repaired by the operator's MOVED-vs-DECISIVE ruling: *decisive* = the
   bit changed **and** the type that gate's clause produces is an MT endpoint (read on MT — these
   gates live in `classify_from_metrics/6`). The distinction is worth 5× on the headline count:
   `snare_epsilon_floor` MOVED 4717, DECISIVE **1**, over 122,031 transitions.
2. **A count-based floor (`N_rail ≥ 10`) authored for ~1,300 stories was run against ~17,100** and
   cleared 900× over (observed 9,191). Replaced by a per-stratum **rate** (`≥10` ∧ ≥0.5% of
   stories×4 seats, in ≥2 model strata), which 11 of 23 strata now fail. **A count scales with the
   corpus and a rate does not** — that is the whole repair.

**Rule: review a gate for FALSIFIABILITY, not only correctness.** For every criterion ask *what
observation would make this line come out false?* Both defects were invisible to reading-for-
correctness (each was a true sentence) and instant under that question. Corollary for this repo,
where corpora grow continuously: **any absolute count in a threshold has a shelf life** — re-derive
it against the current denominator or express it as a rate.

**Second tripwire, same arc: a cascade-derived LABEL is a claim about the corpus, not the cascade.**
`maxent_classifier.pl:591`'s `rope <-> snare` label was authored by reading the cascade; it is wrong
(FT pair `{rope, snare}` observed **0×** in 122,031 live transitions) and it is what put "rope/snare
boundary" into OQ-120's premise in the first place. The plan written to *correct* that class of
error then prescribed `rope, naturalized` for `:593` **by the same cascade reasoning** — also
unsupported (modal decisive pair is `piton → rope`, ~2:1, on two independent scorings). Never commit
a `threshold_boundary/5` label without the observed pair distribution behind it. Neither label was
committed: the gate scored **G1b** and `[G1-D]` blocked the relabel, which is the discipline working.

**Third: `story_provenance/8` splits several legs, and `(model, regime)` is too coarse a stratum
key.** Legs were **backfilled** — original pass, schema fix, then models re-did the failed stories.
`testsets_haiku` is **505 @ prompt `22843cdf`/schema `2e9dff2f` (2026-06-13) + 455 @
`e03e2210`/`685ed7cf` (2026-08-22)** — 47% re-authored 70 days later under a different prompt AND
schema; `testsets_flash` 754/206, `testsets_nemotron` 664+188/144, `testsets_stealth` 968/36. OQ-78
ruling 5 forbids pooling ε-keyed denominators across generation regimes within one model, so key
strata on `(model, regime, prompt_hash, schema_hash)`, **per story, never per leg** (`testsets` is
also mixed-model: sonnet-5 127 / sonnet-4.5 75 / haiku-4.5 28). **Honest caveat, recorded because
the counterfactual was run:** the finer key changed **no** model-level verdict here — same 6 models
pass the floor either way, two 55-and-18-story cells flip, branch identical. Keep it because the
ruling requires it; do not cite it as having rescued a conclusion.

**Substrate note.** v2 re-swept the identical corpus and reproduced v1's transition data **exactly**
(0 of 19 legs differing), so v2 is the same dataset re-scored, not a second measurement — which is
what lets v2's numbers be cited under v1's genuinely-prior prereg. v1's `WRITEUP.md` was **not**
retro-edited; the reconciliation lives in `V2_ADDENDUM.md` beside it. Branch **G1b** both times.
OQ-120 stays open and re-specified; mints OQ-350 (four of six claimed types have no
`dr_claim_mismatch` clause) and OQ-351 (thinking-on/off ~30× ε-decisive rate gap on flash).

---

## 2026-08-22 — [correction-key] "Flash omits `stakeholders`" was FALSE — `story_repair.py` had been deleting the whole stakeholder surface from every repaired story since 2026-06-07; fixed + witnessed
**Files:** python/story_repair.py, agent/generate_kernel_corpus.py, prompts/constraint_story_generation_prompt_json.md, schemas/constraint_story_schema.json, prolog/testsets_flash2/, prolog/testsets_flash3/, prolog/testsets_flash_think/, prolog/testsets_flash_think2/, prolog/testsets_nemotron/, audits/2026-08-21_flash_regime_vs_redraw/WRITEUP.md, docs/technical/bulk_corpus_generation.md
**Tier:** correction-key

Corrects the 2026-08-21 Gemini entry (item 2) and the regime-vs-redraw WRITEUP: "Flash omits `stakeholders`"
was FALSE — `repair_story`'s stale `TOP_LEVEL_ALLOWED` deleted the stakeholder surface from every repaired
story since 2026-06-07, triggered by prose-following models authoring role=`victim` (enum has `payer`). The
per-model "~35% failure" figures are repair artifacts, NOT prompt-robustness results. Fixed: schema-derived
allow-list + `victim → payer` remap. June `testsets_haiku` (465/960) and `testsets_flash` (212/960) are
stakeholder-sparse because they PREDATE the gate — carry that when reading `h1_stakeholder` on them.
Pointers: `becd0f87`, `audits/2026-08-21_flash_regime_vs_redraw/WRITEUP.md`, runbook §9
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-22 — [landed] HANDOFF (supersedes the 2026-08-21 one below): stealth 969 + nemotron 852 committed; prompt regime moved to e03e2210; what is queued
**Files:** agent/run_no_scope_stealth.py, agent/run_no_scope_gemini.py, python/story_repair.py, prompts/constraint_story_generation_prompt_json.md, prolog/testsets_stealth/, prolog/testsets_nemotron/, prolog/beta_processed_stealth.txt, prolog/beta_processed_nemotron.txt, docs/technical/bulk_corpus_generation.md, python/shared/corpus_legs.py, python/corpus_census_check.py
**Tier:** landed

Superseded generation handoff (2026-08-22 → 23): stealth 731 → 969 and nemotron 664 → 852 recovered via
`--from-responses` under the repair fix (`4b10a816`); prompt moved to `e03e2210`; day closed at 14 live legs,
census GREEN, OQ-347 floors landed. Correction kept: the stealth-vs-nemotron same-seed ε agreement of 9% is
NOT "near chance" — the pair's marginal chance rate is ~2%, so ~4× chance (OQ-348 / OQ-380).
Pointers: `4b10a816`, `e03e2210`, `e5b3f247`, `c0e7c89f`, `033b095`, OQ-342, OQ-345, OQ-347, OQ-348, OQ-349, OQ-380
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-21 — [landed] HANDOFF: two OpenRouter generators IN FLIGHT at session end (stealth #1, nemotron) — resume steps for a cold instance
**Files:** agent/run_no_scope_stealth.py, prolog/testsets_stealth/, prolog/testsets_nemotron/, json_stealth/, json_nemotron/, prolog/beta_processed_stealth.txt, prolog/beta_processed_nemotron.txt, python/module_boundary_check.py, python/shared/corpus_legs.py, python/corpus_census_check.py, docs/technical/bulk_corpus_generation.md, audits/INVESTIGATIONS.md
**Tier:** landed

Superseded handoff (by the 2026-08-22 one above): stealth #1 and nemotron OpenRouter generators in flight
at session end, with a per-leg resume recipe (ladder-driven rerun → OQ-58 sweep → `classify_corpus` →
register in `LIVE_LEGS` + census repin → pathspec commit). Driver contract: runbook §7c.
Pointers: `docs/technical/bulk_corpus_generation.md` §7c, `audits/2026-08-21_flash_regime_vs_redraw/`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-21 — [landed] Four gemini-2.5-flash legs (2 redraws × 2 regimes) + the first within-model regime-vs-redraw read; Flash omits `stakeholders` ~1/3 of draws under the current schema
**Files:** agent/run_no_scope_gemini.py, agent/run_no_scope_stealth.py, agent/generate_kernel_corpus.py, prolog/testsets_flash2/, prolog/testsets_flash3/, prolog/testsets_flash_think/, prolog/testsets_flash_think2/, json_flash2/, json_flash3/, json_flash_think/, json_flash_think2/, python/module_boundary_check.py, audits/2026-08-21_flash_regime_vs_redraw/, docs/technical/bulk_corpus_generation.md
**Tier:** landed

Four gemini-2.5-flash legs at prompt/schema `685ed7cf` (flash2/flash3 budget 0; flash_think/flash_think2
budget 8192), all classify_corpus GREEN. Paired read: thinking-off redraw floor h1 85% / verdict 89% / ε 81%;
thinking-on 64/71/40%; off-vs-on 59/65/34%. Citation rule (kept): **`testsets_flash` (June) is NOT a redraw
partner for flash2/3** — it predates the `stakeholders` gate; cite flash2 vs flash3 for the floor. The
"Flash omits `stakeholders` ~35%" item was later shown FALSE (repair artifact; 2026-08-22 correction-key).
Pointers: `06cb27c1`, `audits/2026-08-21_flash_regime_vs_redraw/`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-21 — [tripwire] OQ-326 RESOLVED: `probe_harness` now REFUSES instead of overlaying nothing — and a bare `with_asserted/2` throws
**Files:** prolog/probe_harness.pl, prolog/tests/test_probe_harness.pl, python/probe_harness_gate.py, scripts/gate.sh, docs/technical/swipl_load_path_and_probe_gotchas.md, CLAUDE.md, AGENTS.md, ISSUES.md, prolog/probe_oq190_edge_admission.pl, audits/2026-08-21_oq326_overlay_install_witness/
**Tier:** tripwire

**The tripwire, for anyone writing or re-running an overlay probe.** `with_overlay/3` verified
RESTORE and nothing verified INSTALL; it now runs **six checks before the single mutation point**
in the ruled order **2 → 3 → 1 → 4/4′ → 5** and THROWS rather than silently measuring the
unmutated program. Three things will surprise a probe author:

1. **A bare `with_asserted/2` now throws `probe_overlay_reach_undecidable`.** An empty template
   list means there is no declared query shape, so reachability has no ground to be decided on.
   The migration is `reach_undeclared(retrofit(Date,Text)|authored(Text), M:F)` — **never
   `allow_shadowed`**, which means "I checked and accept the shadowing"; these sites never had a
   check to accept. 13 of the 15 committed wrappers are this class.
2. **Escapes suppress their OWN clause only, and nothing clears checks 2 or 5.** A static
   rule-bearing target consumes `allow_partial`, then `expect_empty`, and still throws
   `probe_overlay_immutable`. Escapes NEST (`allow_partial(R1, expect_empty(R2, M:T))`) and a
   malformed `Reason` is a type error, so the provenance bit cannot be dropped.
3. **`schema`-style silence is gone but SEMANTIC silence is not.** The checks prove the clauses
   MOVED and that the replacement is reachable at the declared query shape. They do NOT prove the
   observable changed. The standing rule NARROWS rather than dying: a probe still owes its own
   assertion inside the overlay. `with_overlay/4` returns `overlay_report/4` so it can paste one.

**Check 2 is TEMPLATES ONLY, and check 5 guards on DEFINED first — both non-obvious, both ruled.**
`assertz` into an *undefined* predicate is **legal and creates it dynamic**; that is the ordinary
fixture-planting idiom and 7 committed sites use it. Extending check 2 to the assert side would
have thrown "always a defect, no escape" on all 7. Extending check 5 naively does the same thing by
a different route, because `predicate_property/2` **fails** for an undefined predicate and would
read *undefined* as *static*. The second was caught by a written blast-radius enumeration BEFORE
any code existed (`audits/2026-08-21_oq326_overlay_install_witness/BLAST_RADIUS.md`), which is the
countermeasure the plan installed after four review rounds found the same untraced-amendment shape
four times.

**A binding leak that made the documented mechanism incomplete.** `warn_if_rule_clauses/1` called
`clause(M:T, Body)` on the caller's own term inside an if-then-else **condition** with no
`copy_term`. When the warning fired, the template came back **bound to the rule head**, and
`snapshot/2` — next, on the same term — collected only facts unifying with that head. So the
mechanism was not only "retracts nothing"; it **also silently narrowed the retract side**. Replaced
by `rule_clauses/2` and pinned by a regression test.

**Check 4 is UNREACHABLE — as a consequence of check ORDER, not of the leak.** Check 3 removes rule
clauses and check 1 removes empty snapshots, so what reaches check 4 is a fact-only predicate whose
template-matching facts were all snapshotted. Read it as *unreachable GIVEN checks 1 and 3 in the
ruled order*, **never as "unnecessary"** — reorder and it becomes reachable. Because the property
depends on decisions elsewhere in the file it is **pinned by a test, not prose**: narrow the
snapshot artificially and check 4 MUST fire (test `c4_guard_property_fires_on_narrowed_snapshot`).
That test failing is the named signal that snapshot completeness or check ordering regressed.

**Census corrections that matter when citing Phase 1.** The published *44 sites / 27 files* does not
reconcile with its own raw artifact (**57 matches over 28 files**, and the 2026-08-21 re-take is
byte-identical to it). One of the 57 is a **comment-position phantom** — the extractor does not mask
comments and matched the call inside a prose header — which is a SECOND false-positive shape its
census §1 does not record. Real figure: **56 sites over 28 files, 20 of which would throw**.
Rule-bearing retract templates are **3, not 1**.

**A live state-corruption site, now OQ-339.** `unanimity_adjudication_probe.pl:66` asserts into the
static `domain_priors:emerges_naturally/1`, raising `permission_error` from inside
`setup_call_cleanup/3`'s Setup — so Cleanup never runs and the facts asserted before it **leak for
the rest of the session**. Left deliberately throwing with a pointer comment; no wrapper, because
nothing in the artifact declares an expected refusal. OQ-339's opening question is whether OQ-109
Phase B's Test 2 seam control **ever ran**.

**Two cautions for re-running any historic probe.** (a) **Evaluate under the load chain the probe
itself declares** — four of this census's own first-pass verdicts were evaluation-chain artifacts
(three `cs_authority_grounding/2` sites and one `cs_axiom/3` site are clean because their probes
declare the field dynamic; `maxent_dist/3` reads `facts=0` only because MaxEnt is unfitted under
`[stack]`, OQ-66). (b) **"Would throw today" conflates a probe defect with CORPUS DRIFT.**
`a1_probe.pl:77` demonstrably installed in June (`AUDIT.md` records the `< snare` / `> mountain`
diff) yet would throw `probe_overlay_empty` today, because
`constraint_indexing:constraint_classification/3` now has **zero** fact clauses corpus-wide — 258
live testsets declare it `multifile` and none author it. A retrofit written on today's reading
would encode a corpus fact as a probe property; none was written.

Gate row **`probe harness`** (`python/probe_harness_gate.py`) parses the EXECUTED test count and is
RED on zero — a bare `run … swipl …` row exits 0 when the suite loads no tests, which is clause 1
reappearing one layer up. RED, never skip, when swipl is unavailable (OQ-96). Verified two-sided
against a deliberately broken test. Cost ~0.25s on a ~50s gate. Commits `2ef0f92e` (census),
`c8baf01b` (harness), `1e09ec8c` (migration), `297c9bc7` (gate row).

---

## 2026-08-21 — [tripwire] OQ-306 RESOLVED: `n_constraints` counts MEMBERS not stories, and the non-story stratum can grow with NO COMMIT
**Files:** python/run_pipeline.py, prolog/json_report.pl, prolog/corpus_loader.pl, python/corpus_census_check.py, python/corpus_census_baseline.json, python/shared/corpus_legs.py, python/module_boundary_check.py, python/audits/twin_comparison.py, scripts/gate.sh, prolog/drl_core.pl, prolog/module_boundary_allowlist.txt, ISSUES.md
**Tier:** tripwire

**THE TRIPWIRE — `manifest.n_constraints` is a MEMBER count, not a story count.** It counts every
`prolog/testsets/*.pl`, including the `*_contradictions.pl` axiom meta-files (27 of 285 on
2026-08-21). It is kept under that name because four consumers use it as a same-run IDENTITY KEY in
the three-way `per_constraint == glob == n_constraints` gate — renaming is rebuild-era debt.
**Use `manifest.n_stories` as the denominator of any per-story rate.** A rate over `n_constraints`
is currently ~9.5 % low and, worse, is not comparable across time (below).

**THE SHAPE WORTH REMEMBERING: the GROWTH was the defect, not the presence.** The stratum went
**9 → 26** on disk (live census 2026-07-02 → filing 2026-08-17; 27 today). **Count it LIVE, never
from git** — git tracked 4 of those 9, and its tracking series (4 → 5 → 22 → 26) reads like growth
while recording only when files were COMMITTED. This close first "corrected" the 9 to that git
series and was wrong; retracted the same day, see ISSUES OQ-306. A
*growing* contaminant does not bias a rate by a constant — it silently REWRITES a time series, so
historical rates stop being comparable to current ones *even when each was correct when computed*.
Every individual rate stayed well-formed the whole time and nothing went red.

**AND THE STRATUM MOVES WITH NO COMMIT TO POINT AT.** `f32fe86b` (a topic run's auto-commit)
committed its 5 story cids and left the `*_contradictions.pl` it had just emitted UNTRACKED —
a contradictions file is not a run cid and `_step_commit`'s pathspec is cid-scoped. `543e2f9a` and
`f724379d` are prior instances of the same thing ("track the N remaining `*_contradictions.pl`
testsets (already glob-loaded)"). **Consequence: git history systematically UNDERSTATES the
stratum, so a `git ls-tree` reconstruction can materialise a corpus state that never existed on
disk.** This is why the `corpus census` baseline requires a recorded `cause` that accepts an
ORCHESTRATOR RUN OR TOPIC IDENTIFIER, not just a hash — for a commitless move, that field is the
only record that will ever exist. It is also why OQ-306's own discrimination record is claimed at
**plant-only** altitude despite the natural pair running cleanly.

**What landed.** `corpus_loader:corpus_story/1` and `corpus_member_kind/2` (total over
`corpus_constraint/1`, kinds `story | axiom_contradiction | dual_family | unknown`, fail-closed on
both of the last two); a `[corpus] census:` stderr line before the existing `Loaded N` line;
per-entry `member_kind` and a top-level `member_census` in `pipeline_output.json`; manifest keys
`n_stories`, `n_nonstory_members`, `nonstory_kinds` (sorted), `n_unclassified`;
**`schema_version` 2 → 3**; gate row `corpus census`.

**Second tripwire — the `schema_version` bump has readers.** `python/audits/twin_comparison.py`
asserted `!= 2` as a refuse-to-join guard and would have refused every freshly generated output; it
now carries `JOINABLE_SCHEMA_VERSIONS = (2, 3)`. If you bump the schema again, sweep for readers
ASSERTING a value and widen deliberately — and do not "fix" such a guard to `!= <latest>`, which
refuses every older artifact instead (the opposite failure, equally wrong).
`python/omega_resolver.py`'s `schema_version` is a DIFFERENT schema (`"omega-resolver/1"`, a
string) — unaffected, do not touch it.

**Refusal scope and its hatch.** Unkindable members are a hard `SystemExit` on the five live legs
(`python/shared/corpus_legs.py`), a loud continue elsewhere — because archived corpora carry real
filename≠subject skew, RE-DERIVED 2026-08-21 rather than recalled: `original_v5` **91/702 (13.0 %)**,
`original_json/testsets` **133/1151 (11.6 %)**, `original_v6` and `kernel_v1` zero. A skewed file HAS
a `constraint_metric`, just not one keyed on its basename, which is what `has_story_facts/1` queries
— so "has any constraint_metric" is the WRONG instrument and reports ~0 everywhere.
Hatch: `SDM_ALLOW_UNCLASSIFIED_MEMBERS=<who>` selects the existing continue path, MUST name its
authorizer, and stamps `manifest.unclassified_refusal_overridden`.

**Also: the scope test canonicalizes paths BEFORE comparing.** A naive membership test against the
raw `corpus_path` string silently downgrades an absolute-path live-leg run to continue-scope — the
permissive direction, and invisible.

Provenance: ISSUES OQ-306 close (rulings R1–R3, R-A..R-J recorded individually);
`audits/2026-08-21_oq306_denominator_census/`.

---

## 2026-08-20 — LANDED: harmonic-launching-spark checkpoint executed — OQ-335 minted, OQ-334's routed rulings resolved, cross-vendor relay convention (R4), plan-review RUNS.md ledger created, SKILL.md contamination statement
**Files:** ISSUES.md, docs/practice/reviews/README.md, .claude/skills/plan-review/RUNS.md, .claude/skills/plan-review/SKILL.md, audits/INVESTIGATIONS.md
**Tier:** landed

Checkpoint executed: OQ-335 minted (essay tracking, `splits_from OQ-334`) with its rulings recorded verbatim;
OQ-334 Ω_P declined. R4: cross-vendor reviews land in `docs/practice/reviews/<YYYY-MM-DD>_<model>.md`, the
KNOWN_STATE entry written at SEND time; first relay returned as `2026-08-20_opus-5-high.md`.
`.claude/skills/plan-review/RUNS.md` created. The essay is drafted outside the repo (cafebedouin.org).
Pointers: `d4ac5c0a`, OQ-334, OQ-335
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-20 — LANDED: OQ-332 ruled (descriptive+dated axis note at both read-sites); OQ-276 routed out of BLOCKED-ON-YOU via the new blocked_on_condition relator + mechanical wake watcher
**Files:** python/omega_resolver.py, python/apparatus_instrument.py, docs/technical/omega_resolver.md, docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/technical/build_discipline.md, CLAUDE.md, ISSUES.md, audits/INVESTIGATIONS.md
**Tier:** landed

OQ-332 resolved as scoped Reading 2: §5.1 and `build_discipline.md` each carry a dated descriptive sentence
(all eight indices index on a layer of the value's journey; environment-indexed incidents typed at §6.2 row A).
OQ-276 value ruling NOT RIPE; new resolver relator `blocked_on_condition` routes it to BLOCKED with
`apparatus_instrument.oq276_wake` as watcher; CLAUDE.md Audit Methodology gained the ledger delivery line.
Pointers: `50bb3942`, `bdb59763`, `9d14e593`, `f4124b27`, OQ-276, OQ-332
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-20 — LANDED: OQ-310 walked — the §7.4 rule survives with its first witness; ONE tripwire stands, and the other was retracted the same day as a false absence
**Files:** scripts/gate.sh, python/omega_resolver.py, python/check_axis_boundary.py, python/amnesiac_carriage_check.py, python/apparatus_instrument.py, docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/technical/build_discipline.md, docs/technical/omega_resolver.md, CLAUDE.md, ISSUES.md
**Tier:** tripwire

`audits/2026-08-20_oq310_gate_row_walk/`. Neither half of §7.4's falsifier fires. The rule gains
**one** independence-screened, non-retrodictive witness — the `apparatus` row RED on a
*present-but-unparseable* `**Fired:**` bit (2026-08-19), by an arm authored **2026-08-10**, eight
days before the rule existed. Freeze order: prereg `49988021c27e0b46063f5c830d971637` → prior
`8f2380b58824641d6afefc2bf3f5b3ca` → classification `c6604cc6bd0625253788045179a6035e`.

**TRIPWIRE 1 — RETRACTED THE SAME DAY IT WAS WRITTEN, and the retraction is the tripwire.**
This entry first published: *"`axis boundary`'s gate row runs `--selftest` ONLY, so the live
reachability sweep is not in the gate; six of 26 rows are instrument-only."* **BOTH CLAUSES ARE
FALSE.** `check_axis_boundary.py:84`'s first selftest case is
`("negative (clean corpus)", PROBE, 0)` — it runs the live scan against the live allowlist and
requires **zero un-allowlisted edges on the real substrate**, so a new committer→observer read
**does** turn the row RED. `AGENTS.md:652-654` and the design comment at
`run_pipeline.py:1760-1769` were correct as written. Verified by running the live arm directly:
`[AXIS-GATE] 9 boundary edges: 9 allowlisted, 0 unexpected`, exit 0. True figure: **1 of 26**
(`omega selftest`, fixture-only). Corrected targets: substrate 18 / both 7 / instrument-only 1.

**What to carry instead, and it is the more useful warning:**

1. **`--selftest` in this repo is usually TWO-SIDED, not tests-only-itself** — a live-substrate
   negative case plus planted positives, in five of the six rows checked. **Read the case list, not
   the invocation flag.** The original error was reading `main()`'s dispatch and stopping one level
   short of the code that decides.
2. **A false ABSENCE published as a caution is worse than a false claim published as a finding.**
   This one shipped as a `tripwire` — the tier that routes to every future editor of
   `check_axis_boundary.py` and `scripts/gate.sh` — telling them to distrust a row that works. A
   wrong assertion is checkable the moment someone looks; **a wrong dismissal suppresses the signal
   before it reaches a read site.** Same shape as `build_discipline.md` → *A verification section
   may not pre-authorize dismissal of a signal it has not re-witnessed*, committed by the pass that
   cites that rule.

**The one genuine residue:** `omega selftest` runs on `FIXTURE` and asserts nothing about live
`ISSUES.md`. **Minted as OQ-333**, open and deliberately not ruled — the operator's design trade.

**AND THE NARROWING, which is the pass's real result:** the §7.4 rule is a biconditional; its
**only-if** half survives (0 of 18 self-instances caught by a value check) while its **if** half is
**falsified by its own eleven instances** — their catchers are re-derivations, which assert
invariants, so ten of eleven had the invariant and no gate detected anything. What they lacked was
an **exit code** and **jurisdiction**. **Do not cite "tested at OQ-310" as vindicating the rule as
minted** — the surviving sentence is not the sentence that was registered.

Full record, with the per-row verification table: `CORRECTION_target_column.md` in the audit dir.

**TRIPWIRE 2 — never publish a literal control count; derive it.** `omega_resolver.py:1040` printed
`all positive controls fired (10/10)` as a hardcoded string against **9** numbered controls,
diverging at `4e423165` (2026-06-14, 7 controls under an `8/8` banner) and staying wrong for **67
days** while the row read GREEN every run. Fixed at `45e06430`: each control registers itself and
the banner prints `len(ran)`, witnessed two-sided (9/9 → 10/10 with a planted control → 9/9
restored). The literal was also removed from `CLAUDE.md` and `docs/technical/omega_resolver.md`
rather than corrected in place — a corrected constant re-seeds the same drift.

**CORRECTION-KEY — how the shape counts may be cited.** Stratum 1 (26 exit-coded gate rows):
**18 invariant / 7 mixed / 1 value**. Stratum 2 (141 printed integrity lines in executable audit
artifacts, from 228 candidates): **117 value / 23 invariant / 1 mixed**. **Opposite distributions
by stratum — do not transfer a generalization from one to the other.** §7.4's premise *"most of
them check values"* is FALSE of the gate rows; the one clean value check is
`amnesiac_carriage_check.py`, the checker written for §7.4, whose docstring calls itself
*"INVARIANT-asserting"* ten lines above describing a value check. Counts are as of HEAD `58039b6a`,
2026-08-20 — re-count, never recall (the gate grew 22 → 26 in two days).

**The pre-registered strata-disagreement prediction came out BACKWARDS**, and that is the finding:
the exit-coded stratum produced the witness while `partition_check` — a non-exiting `echo` —
printed `186 == 185` and needed a reader. Promoted to `build_discipline.md` as **State an invariant
AND exit on it**: the invariant makes the failure legible, the exit code makes it unmissable, and
stating one does not buy the other.

**A third cell §7.4's binary has no room for: an invariant that FALSE-FIRES** — the OQ-242
frozen-corpus md5-of-md5s fingerprint hashes `md5sum`'s output *lines*, which carry path strings, so
a relative-vs-absolute mismatch reads as *"corpus moved."* Catch/miss is not the whole space. This
rides into `build_discipline.md` as the rule's **price**: an invariant wrong about its own inputs
and wired to an exit code halts on a non-defect with a structural-sounding message, which is harder
to dismiss correctly than a value mismatch. **An invariant earns its exit code once it has a
two-sided control; until then, state it and print it.**

**CORRECTION-KEY — the re-derivation collapse, the pass's largest finding.** §7.4's *"ten of eleven
caught by a person or a script comparing a claimed number against the artifact — a diff, a
directory listing, a file count, a re-read"* names catchers that are **all re-derivations**, and a
re-derivation is **invariant-asserting** under OQ-310's frozen criteria. So the eleven were never
caught by something outside the invariant/value cut: they were caught by **invariants no gate
asserted and no exit code enforced**, run by a human at read time. Do not cite the eleven as
evidence that invariants were absent — the invariant was present in every one. **The exit code was
what was missing.**

**Falsifier A was harvested over the INCIDENT population, not the row population**, because
stratum 1's value denominator is **n = 1** and a negative over one value check is a fact about the
denominator. Stratum 2 holds 117. Over all **18** recorded self-instances: **6 caught by an
integrity line, all 6 catchers invariant; 0 by a value check**, one value check recorded *missing*
one. Exposure: audit-local drivers are largely run-once — *"never recorded catching one"*, not
*"117 ran repeatedly and stayed silent."*

**The §7.4 premise sentence was AMENDED, not merely measured against** — including the 2026-08-20
correction block's own excuse for the wrong count (*"mostly value-checking, which holds at 21, at 22
and at 26"*), which was **false the day it was written**. Both original premise sentences are
retained unedited per house form but marked **[FALSE AS WRITTEN]** at the point of reading, with
the measured figures inline. Instance 12 carries **both clauses of one act of not-checking**; no
thirteenth row was minted.

**Falsifier B's power:** instrument-only exposure is **67 of 695 row-days (9.6%)** —
`omega selftest` alone. Effective substrate-watching exposure **628 row-days over 25 rows**. (Three
numbers were published for this quantity before it was right: 207/30%, asserted before the sum was
run; 195/28%, a correct sum over a wrong row set; then 67/9.6%, after the set was verified against
the code. **A correct sum over a wrong membership is the more convincing error** — verify the set
before summing over it.) B's null therefore rests on median row-exposure (7 days) and jurisdiction
partitioning, not on this limit.

**Instance 12 ADMITTED** (`fde20893`): §7.4's self-contradicting gate-row count is the twelfth
numbered instance; the property is restated **eleven of twelve** at all five sites; `7.4 numbered
rows` 11 → 12 landed in its own commit after scoring, with the classification md5 beside it.
Screen 0, calibrated over the eleven derivation instances, **eliminates 0 of 11** — the
pre-registered "base is inflated" outcome is scored NEGATIVE.

**And a self-instance this pass committed inside its own instrument:** the first stratum-2
enumeration command silently excluded `partition_check` — the rule's ONLY positive — because its
token set required `== [0-9]` and `partition_check` compares against a shell variable. Caught by
asserting a known member **before** pinning the command. (There are **two** `partition_check` lines
in the repo; §7.4 cites one.)

## 2026-08-20 — LANDED: OQ-328 resolved, all eight V04 residue rows in the paper — and row A's zero survived enumeration while its stated REASON did not
**Files:** docs/amnesiac_institution/amnesiac_institution_v0_6.md, ISSUES.md, audits/2026-08-18_appendix_b_discharge/crosswalk_v04_to_v06.md, docs/technical/swipl_load_path_and_probe_gotchas.md
**Tier:** correction-key

OQ-328 resolved: all eight V04 residue rows landed in the paper. Row 22-A: cite the zero at AXIS level —
**the eight-index taxonomy has no index for environment-indexed classes** (every member indexes on a layer
of the value's journey) — not as "no member". The row's stated REASON ("no dev/prod split") is FALSIFIED and
must not be cited: four splits exist (OQ-57 load paths, worktree vs main, `[stack]` REPL vs pipeline,
Edit/Write vs Bash), typed Type B, not Type A drift. Do not cite the gap as "the institution cannot see
these failures". The plan's "phrase absent" claim was refused — present across a wrap (wrap-trap instance 7).
Pointers: `db06fc79`, `60e6bac0`, `1e5f3e26`, OQ-57, OQ-310, `audits/2026-08-20_oq328_v04_residue/`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-20 — TRIPWIRE: "no session log exists" is true of the REPO and false of the harness — 110 transcripts sit outside it, and KNOWN_STATE.md is a DAY log
**Files:** docs/amnesiac_institution/amnesiac_institution_v0_6.md, KNOWN_STATE.md, ISSUES.md
**Tier:** tripwire

**Before re-verifying the paper's sessions/instances denominator, or editing §6.1's ancestor
table, read this.** Appendix B row 1.1 has been re-verified twice as `[UNWITNESSED]` — *"no session
log exists"* — and **both re-verifications checked the repository and stopped at its edge.**
`~/.claude/projects/-home-scott-bin-structural-dynamics-model/` holds **110 session transcripts**
(`*.jsonl`, one per session). The datum is partially recoverable; it is just not in git.

**The silent mistake this prevents** (made on 2026-08-18, recorded in OQ-309 as *"blocker
re-verified: still none"*): concluding from a repo-only search that the denominator is
unobtainable. It is unobtainable **before 2026-07-19** and recoverable after — session starts
extracted from the files span 2026-07-19 → 2026-08-20 (26 July / 84 August, 23 session-days), while
git records **1,221 commits in 2026-02-01…2026-07-18**, so the pre-window absence is the harness's
retention policy, not inactivity. The store is machine-local, unversioned, and **decaying**: the
recoverable stratum shrinks silently, which is why the counting half should not wait on the ruling.

**The second half of the tripwire: do not call `KNOWN_STATE.md` a session log.** The paper's §6.1
ancestor table maps *"dated, tiered session log"* to the laboratory notebook while Appendix B says
none exists — a collision in the **word**, not in the facts. Measured: this file carries 320 entries
over **67 distinct dates**; across the overlap window (2026-07-19…2026-08-20) it has **24 dated
days** against **110 sessions on 23 session-days**. It tracks days-on-which-something-landed almost
exactly and **undercounts sessions ~4.6×**. It is a day log. A reader who takes "session log" at
face value concludes row 1.1 is fillable from the repository, which is how the row survives.

**Also: `sessions` ≠ `instances`** (subagents, compaction, `--resume`), the store is one machine,
and publishing anything from it is governed by **OQ-279's tier rule** — whose tier-2(a) is ambiguous
about whether a windowed session total is a pure aggregate or a work-pattern disclosure. That
ambiguity is the operator's to settle and is flagged at the OQ, not resolved here.

Full record, controls on the probe, and the three dispositions: **ISSUES OQ-331** (minted today,
`splits_from OQ-309`).

---

## 2026-08-20 — TRIPWIRE: the PreToolUse tripwire hook matches `Edit|Write` ONLY, so every Bash-driven edit bypasses it silently — and auto mode instructs Bash-first editing
**Files:** .claude/settings.json, python/pretooluse_tripwires.py, ISSUES.md, KNOWN_STATE.md
**Tier:** tripwire

**Witnessed this session.** `.claude/settings.json`'s PreToolUse matcher is exactly `Edit|Write`.
Every ISSUES.md and paper edit in the OQ-280 pass was made with `python3` heredocs and `sed` through
the **Bash** tool, because the session's auto mode instructs *"make file changes with sed, heredocs,
or short scripts, rather than using the dedicated Read, Edit, or Write tools."* The hook therefore
never fired once, across four commits touching the repository's two most tripwired files.

**What was missed, concretely.** Simulating the payload the hook would have received shows it was
holding the exactly-relevant warning, first in its list:

```
$ echo '{"tool_name":"Edit","tool_input":{"file_path":"ISSUES.md"}}' | python pretooluse_tripwires.py
KNOWN_STATE.md has 64 standing entries for ISSUES.md…
  KNOWN_STATE.md:48  [tripwire]  2026-08-20 — TRIPWIRE: minting an OQ at the tail of `ISSUES.md`
                                  overwrites the footer's opening line, and no gate sees it
```

That entry was written **the same day**, and OQ-329 was minted at the tail of `ISSUES.md` a few
hours later without it ever being delivered. The footer survived only because the mint anchored on
`*Last updated:` and inserted *before* it — the prescribed move, arrived at independently.
`/usr/bin/grep -c 'Add new items with sequential OQ-NN' ISSUES.md` returns **1**.

**Two-sided control on the instrument, so the miss is not confused with a broken script.** The
script is fine and discriminates: it FIRES on `ISSUES.md` (64 entries) and on `README.md` (3), and
DECLINES silently on `LICENSE` (0 entries). The failure is entirely in the **matcher**, one level
above the code that works.

**Why it is silent, and why it earns a tripwire.** Hook silence is documented in `CLAUDE.md` as
meaning *"queried, matched nothing"* — a reassuring reading that is exactly wrong here, where the
truth is *never queried*. An instance editing through Bash gets the same absence of output as an
instance editing a file with no warnings, and cannot tell the two apart. This is the repository's
own Pattern 6 (measured-empty vs didn't-look collapsing at a channel boundary), living in the
apparatus built to prevent it, and reached through a *mode setting* rather than through any code
change — which is why no gate, sweep or selftest could have caught it.

**Do this instead, until the matcher question is ruled.** When editing `ISSUES.md`, `KNOWN_STATE.md`,
or any high-traffic engine file **through Bash**, run the query the hook would have run:
`python3 python/known_state_status.py --file <path>` — before the edit, not after.

**THE NEAR-MISS CAME OUT CLEAN BY LUCK, AND THAT IS THE POINT — `Fired: latent`.** Nothing
downstream was corrupted. The footer survived because the OQ-329 mint happened to anchor on
`*Last updated:` and insert above it — the prescribed move, arrived at independently and without
ever seeing the prescription. So `/usr/bin/grep -c 'Add new items with sequential OQ-NN'
ISSUES.md` returning **1** is a **success-shaped reading with no control behind it**, and a later
grep will produce exactly that reading on its own. It is not evidence the channel works. Recorded
explicitly because "the footer is intact" is the sentence this incident will otherwise leave behind.

**OPERATOR RULING 2026-08-20 — do NOT fix the matcher first; make the hook's silence LEGIBLE, then
rule coverage.** Adding `|Bash` was correctly rejected (a Bash payload carries no
`tool_input.file_path`, so the script would have to parse arbitrary shell for targets — a new
false-negative surface on a channel whose entire failure mode is false negatives). But the
alternatives considered alongside it — narrow the auto-mode instruction, or change hook semantics —
**all accept the framing that COVERAGE is the problem, and it is not, or not first.** The problem is
that this hook **has no call-witness**: *fired-and-matched-nothing* and *never-queried* emit
identical output, which is the whole reason a tripwire written that same day sat dark through four
commits against the file it was written about. The repository already minted the discipline for
exactly this — `build_discipline.md` → *A control must witness that it is CALLED* — and did not
apply it to its own hook.

**The ruled build (OQ-330).** Have the gate derive **from git** whether files matching the hook's
own matcher changed in the commit range, and compare that against a **per-session fire count the
hook writes**. Zero fires against a changed `ISSUES.md` is a **red row**. No shell parsing, no
workflow change, and it is **matcher-agnostic** — whatever coverage is eventually chosen, the
counter says whether coverage matched reality. **Coverage then becomes a second, cheaper ruling,
made by looking at the gap instead of inferring it from a near-miss.**

**A SECOND INSTANCE THE SAME SESSION, and it is the same shape one level down: a partial check
passing where the full gate caught it.** Consolidated here rather than filed separately, because
both are what the undelivered tripwire would have spoken to.

| # | what was run | what it said | what the FULL gate then caught |
|---|---|---|---|
| 1 | `issues_status --check` + `omega check` after the OQ-294 flag | 328 parsed / 0 malformed; 0 problems | `displaced cites` **RED** — the pasted TSV witness quoted `Pattern 3`, so an artifact excerpt read as two undeclared consumers of the renumbered member (`d98e0679`) |
| 2 | `issues_status --check` after the ISSUES.md row-swap | 328 parsed / 0 malformed | `omega index` **RED** — the derived router had gone stale under a script edit that never regenerated it |

**A THIRD instance, different shape, same session — and it fired while writing THIS ruling up.**
Minting OQ-330 quoted the footer check's own `grep -c` literal, which drove that check's count from
1 to 2: an entry *about* the footer check registering *as* a footer line. Same mechanism as row 1
above (a pasted TSV witness reading as a citation), and the same mechanism `claim_cite_check`
sentinel-wraps its own example for. **Rule: whenever a counted population includes prose, quoting
the counter is an edit to the count — cite the check, never reproduce its literal.** Caught and
reworded before commit; the count is back to 1.

**The shared mechanism, stated so it is checkable:** a narrow checker passes **on the dimension it
owns**, while a *different* row — one the same edit also perturbed — goes red. `issues_status` owns
status-grammar; it knows nothing about citation namespaces or router freshness. **So a narrow green
is not a subset-witness for the gate, and running one is not a cheaper version of running the
other.** Both instances arrived through the same door as the hook finding: `ISSUES.md` edited
through Bash, in a session where the apparatus that would have said so could not fire. `[GATE]`
before committing anything touching `ISSUES.md`/`KNOWN_STATE.md` is already the standing rule; this
is what it costs to skip it twice in one session.

## 2026-08-20 — LANDED: OQ-280 resolved by amend; the RQ2 retirement carried into the paper at four sites; OQ-294's premise flagged; OQ-329 minted
**Files:** docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/amnesiac_institution/README.md, ISSUES.md
**Tier:** landed

OQ-280 resolved by amend, phrased historically: §4.3 correction — §5.1's patterns rest on named exemplars,
not a coded corpus; "a weekend of work" retracted. The n=10 `true_label` files under
`audits/2026-08-10_oq277_rq2_crosscoding/packets/` are NOT a counterexample (labels "Read off, not
assigned"). RQ2 retirement carried into the paper at §6.2, §14, §4.3, Appendix D.5. A pasted witness is
shaped like a citation: quoting `Pattern 3` in a TSV excerpt turned `displaced cites` RED.
Pointers: `d49a41bb`, `d98e0679`, `d8bb9522`, `6f8c014d`, `96db0124`, OQ-294, OQ-329
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-20 — TRIPWIRE: minting an OQ at the tail of `ISSUES.md` overwrites the footer's opening line, and no gate sees it
**Files:** ISSUES.md, python/issues_status.py, issues/INDEX.md
**Tier:** tripwire

**Witnessed.** `ISSUES.md`'s footer began mid-sentence — *"resolved items with a status change and
a resolution note rather than deleting — provenance matters.*" — with no opening. `git log -S`
locates the loss at **`e673f4c8` (2026-08-19, OQ-327 minted)**: the new entry was inserted *over*
the line `*Last updated: 2026-08-10. Add new items with sequential OQ-NN labels. Mark`, which is
the last line before the footer block and reads like body text at a glance.

**Why it is silent, and why it is worth a tripwire.** `python/issues_status.py --check` parses
`## OQ-` headers and `**Status:**` lines; **it does not parse footer prose**, so the file lost a
standing instruction and the gate row stayed green through two sessions. The deleted line was the
instruction *for the very operation that deleted it* — a new-OQ author is exactly the reader who
needed it and exactly the actor who removes it.

**Do this instead.** Mint by anchoring on the footer's own text and inserting *before* it (the
`*Last updated:` line is the boundary), not by appending to the tail or matching the last body
paragraph. After any ISSUES.md edit, `/usr/bin/grep -c 'Add new items with sequential OQ-NN'
ISSUES.md` must return 1. Restored 2026-08-20 (`b86803db`), stamped to the current date.

**Flagged, NOT done — a genuine ruling.** The structural fix is an invariant assertion in
`issues_status.py` (footer opener present, exactly once), which is cheap and is the
invariant-over-value move the apparatus argues for. **It was not made**, because `issues_status` is
one of the gate rows **OQ-310** is registered to walk as an *unedited* population, and converting a
value-checking row into an invariant-asserting one perturbs the very distribution that falsifier
tests. Sequencing, not reluctance: land it after OQ-310's walk, or rule that the walk records the
edit as a declared perturbation.

## 2026-08-20 — LANDED: OQ-287 BOTH LIMBS — the practice paper is extracted, and Limb 2's whole justification was an exposure that was never created
**Files:** docs/practice/practice_paper_v0_1.md, docs/practice/README.md, docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/amnesiac_institution/README.md, docs/concealment/concealment_without_a_concealer_v0_4.md, audits/2026-08-13_oq287_defork/EXTRACTION_PROMPT.md, audits/2026-08-13_oq287_defork/checks.sh, audits/2026-08-10_oq277_rq2_crosscoding/LETTER_2026-08-11_wu.md, ISSUES.md, AGENTS.md
**Tier:** tripwire

**Five things a fresh agent would get silently wrong.**

1. **THREE papers now.** `docs/practice/practice_paper_v0_1.md` (the practice) joins the concealment
   paper (the derivation) and v0.6 (the institution). Each directory has a `README.md` naming its
   canonical file; the ordering is acyclic; none restates another.

2. **v0.6 §2.8/§2.9 are the SUPERSEDED side.** They keep their numbers, §2.9 keeps its (a)/(b)
   letters, and both carry forward pointers to practice §III/§V. **Cite the practice paper for that
   material.** §7–§10 did **not** move — v0.6 stays canonical for them, and citing *those* as
   superseded is the mirror error, equally wrong.

3. **v0.6 admits CONTENT edits, marked — not "pointer-only."** That sentence stood in the README and
   in the paper's front matter while nine content-edit commits landed against it. The README was
   corrected 2026-08-20; **the paper was not, until today** — a ruling that landed at one site and
   not its sibling, which is the same failure v0.6 §14 records against the RQ2 retirement.

4. **Limb 2's justification was WRONG, and the shape is worth more than the fix.** The entry said a
   sub-item redirect table was owed because the Wu letter cites `§2.9(b)` and *"cannot be edited."*
   **Uneditability generates no repository obligation.** The exposure that would have justified it —
   a reader following `§2.9(b)` out of a **published** artifact — required the letter to be a
   published appendix, and **that designation was never executed** (v0.6's appendices are A/B/C/D;
   the letter occurs once, as a repo path). A true premise carried a false conclusion for eight days
   and had a calendar deadline attached to it. Retired with its reason; **the reversion trigger lives
   in the letter's own header**, because the person contemplating the promotion is looking at the
   letter, not at the tracker.

5. **`EXTRACTION_PROMPT.md` §3 was headed *"what moves, from where"* over rows that mostly do not
   move — and it had already moved a real receiver.** One word in a heading produced a live
   `§9.2` "exposure" in a plan. Now split into **3a MOVES** (exactly two rows, with a mechanical
   membership test) and **3b DRAWS ON**. The citation rule **inverts** across the two tables, and
   the old single bullet had it backwards for half the material.

**TWO INSTRUMENT DEFECTS, BOTH CAUGHT BY A CONTROL ARM AND NEITHER BY READING — and both would have
biased the result toward the author's preferred verdict.**

- **A check that could not fail.** New arms added to `checks.sh` row 3 were written against `$norm`,
  which is `normalized()`'s **whole-file** collapse to one line — so both phrases matched elsewhere
  in the paper and the arms were green no matter what §2.9's marker said. A two-sided control fired
  **PASS twice** where it should have gone red. Now scoped to the extracted marker block, with a
  vacuity guard; controls A/B/C each discriminate. *The original `at sub-item granularity` arm had
  the same whole-file scope and was falsifiable only by accident — that phrase happened to be
  unique.* **Before adding an arm to that file, check whether `$norm` is the right scope.**
- **The acceptance test's own probe was wrong twice.** Its control arm reported anchors ABSENT from
  the **intact** paper: once from a capitalisation mismatch (pattern copied from v0.6's `EXCLUDE`
  against a paper writing it lowercase), once from the **wrap trap** (a phrase straddling a hard
  line-break, invisible to a line-based grep; normaliser added — the fix for the *storage-form*
  species, and explicitly **not** for the paraphrase one). Read on the test arm alone, each ABSENT is
  indistinguishable from the deletion having worked.

**NO CHECKER NAMES THE PRACTICE PAPER, and v0.6's forward pointers had no far-end check.**
`amnesiac_carriage_check` covers v0.6 (15 invariants) and `checks.sh` covers v0.6 + concealment;
**`practice_paper_v0_1.md` is named by neither.** Its only coverage is `claim_cite_check`, which
finds it **by construction** (that checker scans the whole repo) — coverage by accident of design,
not by enrolment. Consequence, now fixed: v0.6 §2.8/§2.9 pointed at `practice_paper_v0_1.md`
§III/§V and **nothing asserted those existed** — renumbering §III dangled both markers with the gate
green. **Pattern 1 on the pointer substrate, committed by the pass that built the pointers**, because
the pointers were written after the check was. `checks.sh` row 3 now asserts the destination file,
§III, §V, the canonicity README, and that both markers name that path — **addressability, not
content**, so a closed audit does not become a live checker for a document it does not own. Controls
G/H/I wired into its selftest; G/H are the free git pair (destination absent at `c3667f75`, present
at `HEAD`). **If you add a fourth paper, check what names it before assuming the gate covers it.**

**The acceptance condition was tested by a REAL DELETION and is MET.** 37 + 11 + 63 lines cut from a
scratch copy; four anchors absent, eight surviving references dangling.
Witness: `audits/2026-08-20_oq287_limb1_extraction/dangle_count.sh` + `deletion_test_arm.md`.

**OQ-287 is RESOLVED.** Limb 1's landing falsified `concealment_..._v0_4.md:34` (*"declared-temporary
pending the practice paper"*); routed to the operator rather than silently repaired, and **RULED the
same day: amend.** Two reasons worth carrying:

- **The edit was arrangement, not content** — V7 had already classified `:34` as naming *the
  destination, not the content*, which puts it with the provenance lines and outside everything
  concealment v0.4 is canonical for. No claim, digest, or reviewed argument is touched.
- **The prohibition is RECEIVER-SCOPED, and this misread has now been caught TWICE.**
  `EXTRACTION_PROMPT.md` §1b forbids **the receiver** editing v0.4 *while executing the extraction*
  — a write-lock during a task, not a property of the file. Structurally identical to the `:242`
  *"pointer-only edits, which is all v0.6 admits"* misread that OQ-287 resolved on 2026-08-17: same
  prompt, sibling paper, same shape. **Both catches were made by the operator, not by the instance
  reading it — so treat a task-scoped restriction quoted without its task as a live hazard; the
  third occurrence is the one nobody will notice.**
  **The fix is in the ARTIFACT, not the reader.** This is not a wording defect a third careful pass
  fixes; it is **a reading an instance reliably produces from that wording** (twice, two different
  sentences, same prompt, sibling papers, different readers). Reading it as an authoring slip invites
  a third local correction — the wrong response, wearing the right response's clothes.
  **Pre-registered escalation:** a third trip is worth a **structural change to how task-scoped
  write-locks are phrased repo-wide** — each states its scope *in the sentence that states the
  restriction* — minted as its own OQ, **not** folded into a local fix. Kill condition: if the third
  is caught by the *instance* rather than the operator, the reading is not reliably produced and this
  downgrades to an authoring note.

**Accepting the stale sentence was the weaker branch on a substantive ground, not a tidiness one:**
*"pending the practice paper"* does not age, it becomes **affirmatively false** — it tells an external
reader the practice paper does not exist.

**THE REPOSITORY CANNOT ANSWER "HAS CONCEALMENT v0.4 GONE OUT," AND A FRESH AGENT WILL THINK IT
CAN.** Three facts, third one load-bearing: the circulation **GO ruled 2026-08-19 covers
`amnesiac_institution_v0_6.md` ONLY** (OQ-309 — Appendix B + the V04 manifest), and no GO or send is
recorded for v0.4 anywhere; OQ-309's *"no recipients"* line **forecloses its own reuse in its own
text** (*"a fact about 2026-08-12, not a standing property… if the question returns, it returns
live"*) and is *"an attestation, not a checked distribution log"*, about a different paper; and **the
repo holds no distribution log at all.** Positive control: the probe *does* find a circulation-status
line where one exists — `LETTER_2026-08-11_wu.md`'s annotation header — and **that letter is the only
artifact in the repo carrying one.** So the absence for v0.4 means *no channel exists*, not *nothing
was sent*. A `**Circulation:**` note was added to v0.4's header recording what is **recorded** rather
than what is **true**. **Declared residue: if a copy did leave, the repo copy now diverges from the
circulated one and owes a header note riding to the next version bump** — R-A applied to concealment
exactly as it was applied to the Wu letter.

**Two plan premises that were stale at execution, reported as observed.** OQ-280 was **already
resolved** (`d8bb9522`) rather than in flight, so its `blocked_on` edge was deliberately not authored
— it would record a satisfied constraint as live. And the plan predicted a 14-row gate; the observed
baseline is **26 rows**. Line pins had all drifted (§2.8 `:590→:628`, §2.9 `:632→:670`, §4.3
`:988→:1026`, KNOWN_STATE `:1731→:1766`).

Records: `audits/2026-08-20_oq287_limb2_discharge/WRITEUP.md` and
`audits/2026-08-20_oq287_limb1_extraction/WRITEUP.md` (both `Fired: live`). Commits `71de3b67`
`c3667f75` + this one.

## 2026-08-20 — CORRECTION-KEY: a PARAPHRASE false absence is a distinct species from the wrap-trap class, and no normaliser fixes it
**Files:** docs/technical/build_discipline.md, audits/2026-08-18_appendix_b_discharge/crosswalk_v04_to_v06.md, docs/amnesiac_institution/amnesiac_institution_v0_6.md
**Tier:** correction-key

`crosswalk_v04_to_v06.md` item 31 verdict was WRONG (corrected in place): §3.3 identifies git as the
cross-type instrument, since `1265d0c1`; any citation of the walk's "ten open rows" or of item 31 as absent
is superseded — the corrected count is **eight** (OQ-328). A PARAPHRASE false absence is distinct from the
storage-form wrap trap and no normaliser fixes it: **an absence verdict licensed by keyword hits alone is
scoped to the keywords, and the keywords are the author's, not the document's.** Second correction: the
roll-up's regex `'^\| [0-9]+ \|'` returns 32; the correct form is `'^\| [0-9]+ (‡ )?\|'` (35).
Pointers: `1265d0c1`, `da6de5b2`, OQ-328, `build_discipline.md` → *A textual probe's zero is a fact about the probe*
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-19 — LANDED: the 18-ruling BLOCKED-ON-YOU session — and its two recurring shapes, recorded ahead of the individual rulings
**Files:** ISSUES.md, python/issues_status.py, python/sunset_check.py, python/apparatus_instrument.py, audits/INVESTIGATIONS.md, docs/design/design_gaps.md, docs/technical/build_discipline.md, docs/commitment_systems/commitment_systems_sketch_v6.md
**Tier:** correction-key

All 18 BLOCKED-ON-YOU items ruled 2026-08-19 (records in each OQ). Payload: four rulings turned on an
UNTESTED vs a FAILED instrument (OQ-127, OQ-276, OQ-292, OQ-281) and three on whether a trigger could
actually FIRE (OQ-295, OQ-297, OQ-299) — so open any future ruling pass with: (1) is this zero a tested
absence or an untested instrument? (2) can this trigger's falsifying branch actually fire, and who is
reading what when it does? Mechanisms minted: `sunset_check.py`, named read-sites, `audits/INVESTIGATIONS.md`,
the Disposition sub-field (OQ-291).
Pointers: OQ-127, OQ-276, OQ-281, OQ-291, OQ-292, OQ-295, OQ-297, OQ-299
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-19 — LANDED: OQ-317 trigger enforced — sunset_check.py gate row; the disposition itself deliberately NOT ruled early
**Files:** python/sunset_check.py, scripts/gate.sh, ISSUES.md, docs/technical/build_discipline.md
**Tier:** landed

Operator ruling (second-instance reviewed): the 2026-11-17 socket disposition is NOT ruled early
(ruling today would foreclose the window set 2026-08-18 or renew by fiat); instead the passive
trigger is made ACTIVE. New gate row `sunset` (`python/sunset_check.py`): scans allowlist
`REVIEW-BY` tokens AND ISSUES `**Sunset:**` lines on active entries — two carriers on purpose so
the October row-removal cannot silence the November socket review; fires ON the day (same-day
boundary is a selftest control, 5/5); licensed responses pre-committed (review, or extend BY
RECORDED OPERATOR RULING, never a silent date edit). OQ-317 carries `**Sunset:** 2026-11-17`,
the blocked_on_human is discharged as not-ripe, and the November desk is told plainly that the
allowlist containment is CALLER-scoped while the definition stays unguarded. General rule minted
at build_discipline.md → *A passive trigger never fires — date it and gate it, or name its
read-site* (the session's four passive triggers cited; STANDING candidate).

## 2026-08-19 — LANDED: OQ-285 resolved as GAP-40 (no expressive-capacity instrument); the fresh-instance gate CAUGHT the entry's own wrong binary
**Files:** ISSUES.md, docs/design/design_gaps.md, docs/commitment_systems/commitment_systems_sketch_v6.md, audits/2026-08-17_oq285_mode3_measurement_arm/STEP2_WEB_REVIEW.md, audits/2026-08-19_oq285_mode3_measurement_arm/
**Tier:** landed

OQ-285's three-step gate ran to completion and WORKED: the independent re-derivation found the
entry's own FAILS-vs-unknown binary wrong (three routes; the only populated route (c), 1,934
seats, is a produced reading, not an absence) while the concept's live carrier
(extraction_blindness, 134/279) sat on the surviving side of the laddered filter — false-absence
sub-rule (c) instantiated and caught by the gate built for it. Disposition: GAP-40 declared
absence, NO code (signature-joined token killed by measurement); category
unsupported-on-evidence, not inadmissible; routes (a)/(b) zero is CORPUS-SCOPED (decoy-grade
control: detector works, corpus has no population — does not survive a rebuild as a claim about
the new corpus); cheaper routes enumerated with measured statuses; passive revival hinge with its
read-site named (CS sketch §2.5 pointer added). Claude-web step-2 check (endorse + 10
amendments) persisted verbatim beside the 2026-08-17 WRITEUP, which stands point-in-time. Both
audits ran on code_dirty trees — numbers not reproducible from a hash. Sketch changelog row
updated. Sweep: the falsified plan-claim ("signature layer never converts unknown") propagated
nowhere (positive control fired on the WRITEUP's own quotation).

## 2026-08-19 — LANDED: OQ-242 ruled as a principle — distance components compute only over measured inputs; purity 0.5 midpoint retired; OQ-327 minted for the sibling fallbacks
**Files:** prolog/context_profile_mining.pl, ISSUES.md, audits/2026-08-19_oq242_absence_semantics/
**Tier:** landed

Operator ruling (second-instance reviewed), recorded as a PRINCIPLE: a distance component is
computed only over inputs that were measured — absence drops the component and renormalizes,
never substitutes a value. `normalize_purity/2` (0.5 for both OQ-60 absence tokens, live on
56/279 rows) retired from `stability_distance/3`; `purity_scored/1` guard (number/1 first).
Graduation step run BEFORE the ruling: family partition invariant (21/4 byte-identical; +1 twin
pair 2828 vs 2827) on frozen corpus n=279 — ruling free by the entry's own criterion. Ruling
record keeps the (c)-symmetry argument (absence-as-max-distance = same defect, sign flipped,
more expensive because it moves rows) and the renormalization arity limitation. Sibling
fallbacks (coupling→0.0 identical, boltzmann-inconclusive→0.5, preservation catch-all→1.0)
split to OQ-327 — application of the settled principle, per-site occurrence count + own
diff-pair owed; boltzmann `inconclusive` is a measured abstention, whether "absence" covers it
is part of that adjudication. Commits `a440a310` (code+audit, split-and-first) + this one.

## 2026-08-19 — LANDED: OQ-127 ruled — SDZ demoted to advisory ((b)+(c) compound), untested-not-disproven citation rule, passive revival
**Files:** python/linter.py, ISSUES.md
**Tier:** landed

Operator ruling (second-instance reviewed): SCAFFOLD_DANGER_ZONE demoted from error grade to
advisory with reworded text ("authoring-time predictor of a perspective-dependent gate"; points
at OQ-127, no maintained claims hardcoded); stays in `THRESHOLD_COUPLED_LINT`, OQ-116 chokepoint
untouched (`test_deleak_chokepoint.py` 4/4 PASS post-change). Ruling record carries three
amendments in the OQ's still-operative block: (1) the OQ-221 row-10 "0 TP" is n=0 by NO MATERIAL
(PROPOSED-capped zero-D rule), so it is untested-not-disproven and may not be cited for a future
disarm; (2) the revival condition (witnessed genuine gate misfire re-promotes) is declared
PASSIVE — no surveillance path exists, accepted; (3) the ruling rationale on record is
error-grade protection (71% FP at error grade trains reflex-dismissal of error lines generally),
not attention economics. Witness commit + OQ-127 resolved entry.

## 2026-08-19 — LANDED: OQ-302, the bound-`false` call at `boltzmann_compliance.pl:577`; and the spec that prescribed it
**Files:** prolog/boltzmann_compliance.pl, python/dispatch_head_check.py, prolog/codewalk_caller_allowlist.txt, docs/logic_extensions.md, docs/logic_thresholds.md, docs/noether_implementation.md, docs/lawvere_implementation_notes.md, docs/lawvere_glossary.md, docs/grothendieck_framing.md, docs/v8/foundations/logic_extensions.md, docs/v8/foundations/logic_thresholds.md, docs/technical/build_discipline.md, audits/2026-08-19_oq302_bound_false_repair/
**Tier:** landed

`boltzmann_invariant_mountain/2` called `epistemic_access_check(C, false)` with `false` BOUND, so clause 1
fired for every constraint and the four-test body never ran; repaired to
`once(epistemic_access_check(C, S)), S == false, !` (`fb10708a`). Six legs (5,311): declines control 753/753,
`invariant(_)` still unreachable (OQ-113), 0 throws, zero live consumers. The spec prescribed the defect —
corrected at origin (`4f8f0e3f`). Spun off OQ-326. Rule (kept): **a set-level claim is re-witnessed by
RE-RUNNING the instrument, not by editing the count the claim was computed over** (OQ-303 `latent-B` 0 → 1).
Pointers: `fb10708a`, `4f8f0e3f`, `5f9ec36d`, `6c1bfa44`, OQ-302, OQ-303, OQ-326, `audits/2026-08-19_oq302_bound_false_repair/`
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-19 — class-B conversion rollout: the worklist premise was unchecked, and the fact that would have caught it was in the mode comments
**Files:** python/dispatch_head_check.py, prolog/signature_detection.pl, prolog/abductive_helpers.pl, prolog/boltzmann_compliance.pl, prolog/report_generator.pl, prolog/logical_fingerprint.pl, python/run_pipeline.py, audits/2026-08-18_classb_conversion_rollout/
**Tier:** tripwire

**The tripwire, for anyone converting or auditing bound-dispatch predicates.** The conversion
template (fresh-variable heads + unify-after-cut) is valid ONLY where the last argument is an
OUTPUT. Applied to a predicate whose last argument is an INPUT the caller supplies, the first
clause matches every call, cuts, and **renders every later clause unreachable** — silently, and
with every structural check still green. Witnessed: converting the 55-row batch moved 129/279
`testsets` up to 1106/1106 `kernel_v1`, attributed by per-file bisect to
`abductive_helpers.pl seat_overrides/2` and `boltzmann_compliance.pl expected_power_divergence/4`.

**And the fact was already authored.** Both carried a hand-written mode line three lines above
their clauses (`%% seat_overrides(+C, +Signature)`,
`%% expected_power_divergence(+P1, +P2, +T1, +T2)`) — last argument `+`. **No instrument in the
chain read `%%` mode lines**: not the regex caller sweep, not the codewalk arm, not the
clause-order census, not the cut-first screen. Each answers a version of "is this called with its
last argument bound?", and each presupposes the last argument is an answer.
`dispatch_head_check.pl:9-11` states that assumption in its header; a header is where a violation
sits indefinitely, and the checker's own worklist held two.

**Now checked, not assumed:** `dispatch_head_check.py` carries `LAST_ARG` — one row per registry
entry, its verdict (`output` / `input` / `generator`) and the evidence that settled it. A
`latent-B` / `unreached` / `generator` row with no fact is RED; one recorded `input`, or a
`generator` filed under another class, is RED. **`latent-B` is now EMPTY.** Two new classes:
`unreached` (called zero times on all six legs — a different fact from "no bound caller", with a
different remedy) and `generator` (never cut-ordered dispatch; its caller enumerates it).

**Second tripwire — a conversion loop needs a completeness check that does not come from the
loop.** The driver reported 0 failures while a missing trailing newline made `while read` drop
its last row, with a six-leg run already loading the half-converted file. A truncated list makes
a smaller loop that succeeds completely; only an out-of-loop re-scan caught it. General form:
*the instrument that reports success cannot be the instrument that verifies coverage.*

**Also landed:** `classify_corpus` now sizes its swipl ceiling from the corpus
(`_classify_timeout_for`); the old fixed 300 s was sized on the live leg (~35 s) and cost three
full-length attempts then a refusal on the twins (flash 530 s, sonnet 734 s, kernel_v1 581 s).
21 predicates converted, each with a six-leg pair at 0 changed constraints over 5,311.
Detail: `audits/2026-08-18_classb_conversion_rollout/WRITEUP.md`; tracker OQ-303, OQ-325.

## 2026-08-18 — TRIPWIRE: `prolog/schema_shape.txt` is anchored on the DECLARATION set (63), not on the 40 corpus-schema rows
**Files:** prolog/schema_shape.txt, python/module_boundary_check.py, prolog/module_boundary_allowlist.txt, prolog/narrative_ontology.pl, prolog/scenario_manager.pl, scripts/gate.sh
**Tier:** tripwire

**The silent mistake this prevents:** adding a `:- multifile narrative_ontology:P/N` or `:- dynamic
narrative_ontology:P/N` declaration ANYWHERE in the repo without adding a `schema_shape.txt` row in
the same change. The gate goes RED and the message is clear, so this is loud once you run it — but
the tripwire is for the step BEFORE that: **do not assume the register is the 40 `ROLE=corpus-schema`
allowlist rows.** It is the repo-wide resolved declaration set, 63 members, and 23 of them have no
allowlist row *and correctly should not*. Adding a corpus-schema row for one of those 23 to "fix"
a perceived gap breaks arm E's derivation check, which enforces `row IFF a story file writes that
qualified head`, keyed name/arity (`measurement/5` says nothing about `measurement/2`).

**Second silent mistake:** the register is COMPUTED by scanning every non-tests module, never read
from a list. Do not "optimize" it into a named-module scan. Measured: a `narrative_ontology.pl`-only
anchor finds 57 and misses six — `measurement/2` and `intent_fact/4` (`scenario_manager.pl`),
`cs_authority_grounding/2`, `cs_interpretation_layer_present/1`, `cs_kernel_codification/2`
(`cs_pattern_detection.pl`), `cs_kernel_id/2` (`cs_kernel_registry.pl`). That totality is the whole
escape-removal guarantee; a named list re-opens the opt-in escape invisibly.

**Third:** `--full` is RETIRED. `--check` scans all five legs and is a strict superset. It still
accepts `--full` with a note rather than dying, so an old invocation works.

**What is enforced vs documented:** 54 of 162 declared argument positions are checked by arm F
(closed `{a,b,c}` sets, `number`, `text`); the other 108 (`open`/`cid`/`atom`/`compound`) are
documentation. Do not cite a green arm F as evidence that an `open` position was validated.

**And arms F and G are DRIFT RATCHETS, not specifications** — transcribed from the corpus as it
stands. Green means the schema has not changed unnoticed, not that it is right.

Provenance: OQ-308 (resolved), `audits/2026-08-18_oq308_schema_shape/`, commits `c2aa6a67`,
`3d9c221c`, `1db3ba01`, `1b2f9d9c`, `6d0e020f`. Residues: OQ-321/322/323/324.

## 2026-08-18 — CORRECTION-KEY: how the OQ-308 numbers may be cited, and three plan counts that did not reproduce
**Files:** prolog/schema_shape.txt, python/module_boundary_check.py, ISSUES.md
**Tier:** correction-key

Citable as measured (HEAD `d0caef57`→close): register 63 (40 written / 23 rowless); 162 declared argument
positions, 54 enforced; 4,205 story files over five legs; allowlist 117. **Do not re-cite three OQ-308 plan
counts:** readerless is FIVE, not 3 (`attribute/3`, `intent_fact/4` join); a `narrative_ontology`-only anchor
misses SIX members from three other modules; arm H's one live finding is the deliberate fixture calling
`cs_axiom_foreclosed/2` (registry is `SCHEMA_ARITY_EXEMPT`). Cite arm E's derivation half at fixture altitude
only. A non-empty Step-0 disagreement set means the foundation is broken — re-derive the rule, not rows.
Pointers: `d0caef57`, `c2aa6a67`, OQ-308
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — LANDED: three parser defects in `module_boundary_check.py`, one of them a disarmed control
**Files:** python/module_boundary_check.py
**Tier:** landed

Three parser defects in `module_boundary_check.py` fixed: bracket blindness (`_scan_args` ignored `[`/`]`, 17 phantom `/0` entries — latent, load-bearing for `closure_arity`); a clause-body GOAL counted as a clause HEAD (810 `constraint_metric/3` occurrences in plunit bodies; Arm C unaffected, Arm F would have harvested a variable); and the naive-parser fixture DISARMED by fix 2 (its discriminating `ghost_pred` was excluded from both sides), repaired with a second head at a genuine clause start and its wrong label corrected.
Standing lesson (kept verbatim): When tightening a shared parser, re-check that every fixture depending on it still DISCRIMINATES — not merely that it still passes.
Pointers: `1db3ba01`, `1b2f9d9c`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — OQ-311 Item 1: §2.3's type-concentration claim withdrawn as unwitnessed; range-robustness survives
**Files:** docs/observers_not_humans_v6.md, python/sweeps/range_sweep.py, docs/project_orientation.md, docs/project_orientation_web.md, docs/lawvere_glossary.md, ISSUES.md
**Tier:** landed

`observers_not_humans_v6.md` §2.3's type-concentration claim ("+0.21 in tangled_rope … vs +0.014 in snare+rope", the 14.6× figure, "concentrates in a single constraint family") is WITHDRAWN as unwitnessed, NOT refuted: `range_sweep.py` has no per-type code path (output dict byte-identical across its history) and the cited N's sum past the corpus. Survives: range-robustness, Jaccard 0.6966–0.8327 over six forms, witness re-pointed to `python/alt_power_transform_results_3k.json`; H0's scope OPEN at OQ-311 Item 2 (prereg unfunded). `range_sweep.py:24` repaired to `archives/datasets/original_v6` (3,380/3,380 R100 rename). Pins `lawvere_glossary.md:31` / rope-clause bypass re-cited (cite by predicate, not line).
Method notes: a count gate on a marked correction is the wrong instrument (use a per-line property gate; count gates are meaningful only where the expected value is zero); an alternation sweep under BRE silently returns clean (BRE 0 vs ERE 7) — use `-E` and pin `/usr/bin/grep`. Follow-on OQ-320 (filed and closed): `project_orientation.md` §5.5 heading/pin repaired; a doc-currency repair is swept by claim, not by filename. No promotion (failures loud).
Pointers: `5d548413`, `ec860a2e`, `2a52e1f0`, `audits/2026-08-18_oq311_universality_class/`, OQ-311, OQ-320, OQ-22.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — TRIPWIRE: `prolog/testsets/` carries no literal file count anywhere; the four static legs may
**Files:** CLAUDE.md, AGENTS.md, ISSUES.md, docs/project_orientation.md
**Tier:** tripwire

PROMOTED (CLAUDE.md Critical Distinctions, "`prolog/testsets/` CARRIES NO COUNT, EVER"): never publish a literal file count for the live leg in CLAUDE.md, AGENTS.md or any standing reference — count at the moment of use (`manifest.n_constraints` or `ls prolog/testsets/*.pl | wc -l`) and state the date. Static legs ARE usable (`testsets_haiku` 960, `testsets_flash` 960, `testsets_kimi` 1005, `testsets_sonnet` 1001, disk-verified 2026-08-18). Trigger: CLAUDE.md's `testsets 259` stamped 2026-08-12 read 279 six days later.
Scope (kept): dated measurements in closed OQs and audits are NOT covered — they are historical witnesses and rewriting them would falsify the record; the rule governs standing-reference counts, not evidence.
Pointers: operator ruling 2026-08-18; CLAUDE.md, AGENTS.md.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — OQ-296 closed: consumers of the dead natural_law/coordination_scaffold detector made honest
**Files:** python/linter.py, python/extract_corpus_data.py, python/container_typology_analysis.py, prolog/signature_detection.pl, prolog/dirac_classification.pl, prolog/reading_registry.pl, prolog/domain_priors.pl, prolog/cs_pattern_detection.pl, prolog/signature_mapper.pl, prolog/abductive_helpers.pl, prolog/maxent_classifier.pl, prolog/context_profile_mining.pl, prolog/isomorphism_report.pl, prolog/constraint_bridge.pl, prolog/data_validation.pl, prolog/axiom_reachability.py, python/shared/maxent.py, docs/design/design_gaps.md, ISSUES.md
**Tier:** landed

OQ-296 resolved at CONSUMER-HONESTY altitude. Operator ruling D1: keep the unpowered sockets, make the readers honest — no repair-by-authorship, no retirement — bounded by a sunset (OQ-317, re-review 2026-11-17, retire-by-default, burden on whoever wants to keep). Shipped: linter advisory rescoped; provenance siblings on `is_constructed` + input-provenance stamp on `container_candidates.json`; 18 dark declarations (comment-only); `test_oq113_dead_natural_law.pl` 3→8 green; `domain_priors` expectation trio retired, table preserved as GAP-38. Spawned OQ-313…OQ-319. Witness: `per_constraint` byte-identical clean-vs-edited pair (exit 0 + mtime advanced, corpus md5-frozen).
Pointers: `d989520c`, `a8aa7284`, `65230466`, `fe64033d`, `audits/2026-08-18_oq296_consumer_honesty/`, OQ-296, OQ-317, GAP-38.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — TRIPWIRE: `outputs/container_candidates.json` is served from a 2026-05-16 artifact over a RETIRED corpus
**Files:** python/container_typology_analysis.py, python/container_typology_recon.py, outputs/container_typology_recon_data.json
**Tier:** tripwire

**Do not read any value in `outputs/container_candidates.json` as a measurement of the live corpus.**
Every field — `type_distribution`, `signature_distribution`, `mountain_pct`, `natural_law_pct`,
`mean_extractiveness`, orbit stats, all derived axes — is computed from
`outputs/container_typology_recon_data.json`, whose mtime is **2026-05-16** and whose own
`total_constraints` is **3369**: the chimera-era `original_v6` corpus (ID reuse across runs, OQ-25),
not the live post-reset corpus (n=279). **Neither script is wired into `run_pipeline.py`**, so the
artifact has never refreshed across the 2026-06-05 reset. Pattern 1, *consumed-once is not
kept-fresh*.

**The silent mistake this prevents:** `natural_law_pct` reads up to **0.9808** there
(mathematics 68/72, mathematical_logic 51/52). At HEAD that signature is 0-firing by construction,
so the file reads like a falsifier hit against OQ-113/OQ-296 — it is not, it is pre-reset data. A
`_input_provenance` stamp was added 2026-08-18 stating exactly this; it is the first thing to read.
Tracked as **OQ-319**. Lead hypothesis for the recon-era firings (pre-OQ-44 pass-open regime,
`signature_detection.pl:249-255`) is deliberately NOT asserted at the site — it is a reconstruction
of a regime that no longer governs.

**Corollary worth carrying:** the site was on OQ-296's roster as "spot-verified by direct read"
reading a constant zero. It was verified — by reading the CODE. Nobody read the OUTPUT. A code-read
and an output-read are both "direct reads" and only one shows what a consumer serves.

## 2026-08-18 — CORRECTION-KEY: three OQ-296 roster entries were wrong; D2's stated rationale corrected in two places
**Files:** ISSUES.md, audits/2026-08-17_oq251_natural_law_reachability/audit_log.md, python/extract_corpus_data.py, python/reports/queries/classification_audit.py, prolog/diagnostic_summary.pl, prolog/domain_priors.pl
**Tier:** correction-key

How the OQ-296 / OQ-251 consumer roster may be cited: 3 of ~20 entries were wrong — `classification_audit.py:61` validates authored `constraint_claim` values (legitimately non-empty); `container_typology_analysis.py:151-157,331` does not read a constant zero (frozen pre-reset artifact, see the sibling tripwire); `diagnostic_summary.pl:437` was already fully annotated. Do not cite the remaining roster entries as verified by this pass beyond the 18 carrying edit-time confirmation in their annotations.
D2's ruling survives but two stated reasons were wrong: (1) a third state DOES exist at HEAD (26/279 `unknown` honest-abstain rows read as asserted `constructed`); tri-valued is still refused because consumers coerce and `bool(None)` is `False`, delivering abstains as asserted NEGATIVES (`boolean_independence.py:169`) → OQ-318; (2) D2's site-1 half is superseded — the `formalization` axis is served from a frozen file, not computed.
"5 of 7 `expected_signature` rows unreachable" is three-layered: 5/7 by construction, 6/7 on any authored corpus, and `constructed_constraint` (the expectation for four rows) is not in the live signature vocabulary at all.
Pointers: OQ-296, OQ-251, OQ-318.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-18 — [correction-key] Appendix B discharged: the incidence figure is 83/185 (45%) as of 2026-08-18, it carries FIVE instrument defects, and its monthly rate is NON-STATIONARY — so it may not be compared across time
**Files:** docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/amnesiac_institution/V04_CONSOLIDATION_MANIFEST.md, audits/2026-08-18_appendix_b_discharge/
**Tier:** correction-key

THE POOLED SCALAR IS WITHDRAWN: do not cite 83/185, 45%, 73/174 or 42% as *the* incidence figure. Cite per window — June 2026 36/98 (36.7%), July 26/45 (57.8%), August 1–18 16/20 (80.0%); the rate is non-stationary, so do not compare the pooled figure across time (its 42% → 45% move was growth, not correction). The pooled value survives in Appendix B only as a computed, not-a-summary quantity.
Instrument defects added: 13/83 numerator members are hygiene-only (a floor over one false-positive mechanism); and anyone re-running the §5.4 census must intersect the numerator with the directory population (`comm -12`), or `audits/README.md` enters as a member and the command returns 84. The Appendix B audit-directory row is now two rows (187 on disk, 185 in frame); the V04 manifest item-count check now compares to 35. New gate row `paper carriage` (`python/amnesiac_carriage_check.py --check`): editing a carriage site without updating its expectation turns the gate red, deliberately. A textual probe's zero is a fact about the probe (`build_discipline.md`).
Circulation GO is a jurisdictional act, not a quality certification, and is the operator's (`blocked_on_human` on OQ-309). §10.4's catch series, §3.5's truncation row (re-pointed OQ-286 → OQ-289) and the sessions/instances row stay `[UNWITNESSED]`.
Pointers: OQ-309, `audits/2026-08-18_appendix_b_discharge/`, `d9941e3e`…`0f8ecf74`, OQ-286, OQ-289.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-18 — [tripwire] The OS upgrade moved Python 3.10 → 3.12 and stranded every third-party package; the gate ran the EMPTY interpreter while the work ran in `.venv` — RESOLVED same day: `.venv` is canonical, one resolution point, and a `python env` gate row that derives its own required set
**Files:** scripts/gate.sh, python/python_env_check.py, pyproject.toml, .claude/settings.json, agent/c-orchestrator.py, agent/perspective_experiment.py, agent/uke_narrative_orchestrator.py, python/check_gap_status_surfaces.py
**Tier:** tripwire

PROMOTED (CLAUDE.md Running the System, "The canonical interpreter is `.venv/bin/python`"): the 2026-08-18 jammy→noble upgrade moved system Python 3.10 → 3.12 and stranded every pip package; the gate's single red (`gap surfaces`) understated it. RESOLVED same day: `scripts/gate.sh` resolves the interpreter once (`$SDM_PYTHON` → `.venv/bin/python` → `python3`); new FIRST row `python env` (`python/python_env_check.py`) derives the required set from imports (read it before any other red); three literal `["python3", …]` child spawns → `sys.executable`; deps installed into `.venv`; `pyproject.toml` reconciled (manifest is not the authority).
Still-operative (gate-asserted, not in CLAUDE.md): the `.claude/settings.json` hooks run bare `python3`, safe ONLY while `omega_resolver.py`, `pretooluse_tripwires.py`, `issues_status.py` stay stdlib-only — adding a third-party import to any of them breaks the hook silently in a fresh shell; fix the hook command in the same change (`python_env_check.py` `HOOK_SCRIPTS` control). `pyproject.toml` `requires-python`/`[build-system]` edits were operator-owned in-flight work.
Pointers: `python/python_env_check.py`, `scripts/gate.sh`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-18 — [tripwire] swipl is 10.0.2, not 9.2.9 — and every witness between 2026-06-25 and 2026-08-18 has an UNPINNED interpreter; Mercury was evaluated and rejected, deliberately without an OQ
**Files:** docs/technical/swipl_load_path_and_probe_gotchas.md, docs/trajectory_implementation_notes.md, prolog/giant_component_analysis.pl, audits/2026-08-17_giant_comp_segv_hang/PREREGISTRATION.md, audits/2026-08-17_bound_dispatch_hardening/WRITEUP.md, ISSUES.md
**Tier:** tripwire

**Standing answer, so the question stops costing a search.** "Which OQ is looking into the
Mercury extensions for swipl?" was asked 2026-08-18 and cost a full-repo sweep to answer,
because the ruling lived only in a machine-local plan file
(`~/.claude/plans/if-it-is-recon-mossy-beacon.md`, "the Mercury salvage") and a session
transcript — **the word `Mercury` had zero occurrences in tracked substrate** outside corpus
stories about the planet and the metal. Now landed in three places, routing table in
`swipl_load_path_and_probe_gotchas.md` **§16**:

- **Mercury port: evaluated 2026-08-17, REJECTED, and it gets NO OQ by operator ruling**
  ("an OQ whose resolution is 'no' is a record without a reader"). Three grounds, none
  version-dependent: the dynamic database *is* the architecture (`asserta` overlays,
  `probe_harness`, `cache_registry`, MaxEnt fitted state); the REPL probe methodology has no
  Mercury equivalent (this file's §§2–7 are the workflow it deletes); the LLM co-dev loop
  degrades. Conceded in the same assessment: `build_discipline.md` is largely a
  hand-maintained substitute for a static mode/determinism checker. **Do not re-propose
  pre-beta; do not mint the OQ.** Full text: `audits/2026-08-17_bound_dispatch_hardening/`
  WRITEUP.md → *Applicability verdicts* (appended 2026-08-18 — the plan owed this line and
  it had not landed).
- **The salvage routes to existing OQs:** SSU (`=>`) and `:- det/1` → **OQ-303**, both
  already carrying a scoped NEGATIVE verdict (SSU's fail-loud never fires against a
  catch-all; `det/1` is wrong for legitimately-semidet MaxEnt reads). Incremental tabling →
  **OQ-166**. All three verified working on 10.0.2 with two-sided controls, 2026-08-18 —
  availability was never the blocker.

**The tripwire (this is the silent-mistake half).** `swipl --version` is now
**10.0.2** (`swi-prolog-nox 10.0.2-1-gb8d8f931a-nobleppa2`, installed 2026-08-18 02:50:43
per `/var/log/dpkg.log`, replacing `10.0.2-0-jammyppa2` removed 01:55:39 in an OS upgrade).
Four documents stamp reproducibility claims to **SWI 9.2.9** (`ISSUES.md` OQ-182 P95,
`docs/trajectory_implementation_notes.md:23`, `audits/2026-06-25_oq182_trajectory_revive/`
×2). Those are correct as point-in-time records and must NOT be rewritten — but citing any
of them as "the version we run" is now wrong. Worse: **`/var/log/dpkg.log` is unrotated and
begins 2026-08-18, so the 9.2.9 → 10.0.2 transition point is unrecoverable** — every witness
taken between 2026-06-25 and 2026-08-18, *including the entire 2026-08-17 bound-dispatch
audit*, has an unpinned interpreter. Not a reason to distrust them; a reason that a
version-sensitive result from that window owes a re-run rather than an argument.

**Live consequence — OQ-301 arm F.** Its stated prerequisite ("a source-built swipl 9.3.x")
is **satisfied** by the system 10.0.2; no source build needed. The flip side matters more:
round 1's 7/100 giant_comp failure rate was measured on the older interpreter, so arms A–D
now measure a **different system**. Re-run a round-1-equivalent baseline on 10.0.2 before
reading A–D against round 1's rate, or the comparison confounds interpreter version with the
effect under test — the same single-variable-isolation error OQ-251 closed on.

---

## 2026-08-18 — [tripwire] OQ-68 resolved by write-ownership: accessors where the module asserts, declared bypass where it only hosts — and a corpus-schema predicate is defended by the CENTRAL `:- multifile`, never by its writers
**Files:** prolog/narrative_ontology.pl, prolog/maxent_classifier.pl, prolog/diagnostic_summary.pl, prolog/json_report.pl, prolog/corpus_loader.pl, prolog/constraint_indexing.pl, prolog/grothendieck_cohomology.pl, prolog/context_profile_report.pl, prolog/maxent_diagnostic.pl, prolog/abductive_helpers.pl, prolog/module_boundary_allowlist.txt, python/module_boundary_check.py, scripts/gate.sh, ISSUES.md, AGENTS.md
**Tier:** tripwire

**OQ-68 resolved** (accessors `7e810d52`, gate `917bcc5f`). The ruling and the full inventory
are in ISSUES OQ-68; what follows is what a future editor can get silently wrong.

**THE TRIPWIRE — a `tests/` `:- multifile` defends nothing, and neither does a writer's own.**
`narrative_ontology`'s corpus-schema predicates are written by testset files as qualified
heads. Whether they load COMPLETELY depends on a `:- multifile` declaration existing at load
time, and there are three places one can appear, only one of which works:

| declared in | defends the production chain? |
|---|---|
| `prolog/narrative_ontology.pl` (central) | **yes** — this is the only one that counts |
| a `tests/` file | **no** — the production load chain never consults those files |
| every writing testset (self-declaration) | **accidentally**, until one generator revision drops it |

Two members were living on the third row until this change: `flat_control_of/2` was declared
NOWHERE engine-side, and `has_sunset_clause/1` was `:- dynamic` but never `:- multifile`
(its only `multifile` declarations were in two `tests/` files). Both loaded complete, so
nothing was red — the set was simply not closed.

**The forcing witness** (scratch copy of the leg, local declaration stripped from all 28
loaded `flat_control_of` writers; the ONLY variable is the central declaration):

```
no central :- multifile  ->  loaded 1/28, multifile=no, 27 x "Redefined static procedure"
with it                  ->  loaded 28/28, multifile=yes, 0 warnings
```

That is the `story_provenance/8` tombstone (narrative_ontology.pl, fixed 2026-06-13)
reproduced on demand. **Note the control that does NOT work:** stripping ONE writer's local
declaration changes nothing, because `multifile` is a property of the PREDICATE, set by
whichever file declares it first — 27 self-declaring writers still cover it. The plan this
work executed proposed exactly that one-writer control; it is not discriminating.

**Consequence when you add a corpus-schema predicate:** it needs a central `:- multifile` AND
an allowlist row in the same change, or gate row `module bounds` goes red. Registration is
opt-in — the same silent-escape shape as reading-registry registration and the spec-enum
sentinels.

**Second tripwire — arm C is a TYPO DETECTOR, and it exists because we spent one.** Once a
predicate is `multifile`, SWI stops warning on redefinition. That warning had been doing
accidental duty as the only check that a qualified head in a story file is spelled right.
Closing the schema set costs it; arm C buys it back. So do not "simplify" arm C away on the
grounds that arm B already covers the schema set — they check opposite directions
(B: row → declaration; C: authored head → row).

**The axis has FOUR dispositions, not three (operator, 2026-08-18).**
`diagnostic_summary:maxent_attempted/1` was first logged as a *correction* to the plan's table;
it is better read as a new branch. An outsider writes (`json_report` does the
retractall/assertz), **but the owner enforces an invariant** over what was written
(`maxent_stage_attempted_but_void/2` interprets the marker, so an unrecognised stage would sit
unread and the void gate would report a clean run over it). The hosting test is therefore not
"who asserts" alone but whether the module merely holds the facts or also means something by
them. Disposition: **write accessor, fail-loud** — `maxent_attempt_reset/0` +
`maxent_mark_attempted/1`, no allowlist row. A pure host takes a row; a host with an invariant
takes a write accessor. Do not apply the axis as a three-way branch.

**Three parser defects the checker had before it was trusted**, each now fixture-controlled —
worth knowing if you write another source-text sweep over Prolog: predicate INDICATORS
(`mod:pred/2` in a directive) are not 0-arity calls (they manufactured 20+ phantom rows
naming predicates that exist at no arity); CLOSURES passed to meta-predicates
(`maplist(maxent_classifier:pair_snd, ...)`) carry their real arity elsewhere; and FACADE
modules re-export (`drl_lifecycle` declares an EMPTY export list and `:- reexport`s four
modules, so every call through it looked like a bypass — the first live run reported
`drl_lifecycle:generate_drift_report` as a wrong-qualifier defect, and it is not one).

**Latent defect found by the sweep, recorded not fixed → OQ-307.** `drl_core.pl:710` reads
`constraint_claim(C, theater_ratio, TR), TR >= 0.70`, but `constraint_claim/3` is a view whose
third argument the rule discards, and no `constraint_claim(_, theater_ratio)` fact exists in
any leg — so `type_5_piton_as_snare` has never fired, and would throw on `TR` if it did.

**Five-leg witness, and one declared side effect.** The engine-change rule was discharged by
comparing load counts on all five legs against `5c37b3e4`. Counts are identical on both sides
(`corpus` 279/960/960/1005/1001; `has_sunset_clause` 11/14/8/16/23; `flat_control_of`
28/0/0/0/0). But the four twin legs have **zero** `flat_control_of/2` writers, so there the
predicate went from **undefined** (call throws `existence_error`) to **defined-but-empty**
(call fails silently). Nothing consumes it, so nothing observes it — but the direction is loud
→ quiet, and a future consumer must not read the empty result as "no flat control exists".
Noted at the declaration site in `narrative_ontology.pl` — **and, since a comment does not
survive the arrival of the first consumer, made gate-visible**: `module_boundary_check` arm D
watches `flat_control_of/2` and goes RED the moment it acquires a reference anywhere in engine
code (verified red-capable by plant-and-restore). The arm's green state and its red state are
the two states of the fact it watches, so its two-sidedness is structural rather than
incidental. Per-leg non-emptiness expectations — the part arm D cannot check — are folded into
OQ-308's scope. Two probe lessons worth carrying:
the first version of this probe was non-total and died on exactly this undefined case while
printing nothing a grep would catch, and the second labelled everything `defined` because
`St0=UNDEFINED` binds a *variable*, not an atom — a capitalised-atom slip that made the label
unable to fail. The shipped probe carries its own red-capability control.

**Breadth leg.** `classify_corpus('archives/datasets/kernel_v1', ...)` at HEAD completes clean
at **1106/1106** (`per_constraint` == glob == `manifest.n_constraints`), so all five of its
built-in refusals — zero-glob, load-completeness, single-model fingerprint, raw freshness,
seen==classified — passed with the swapped accessors on the load chain, at ten times the
default leg's size and with an older corpus's reading-sets. The canonical
`outputs/pipeline_output.json` was not touched. **Declared residue: this is a COMPLETENESS
witness, not a diff** — no baseline breadth run was made, so the claim is "the swaps do not
break at n=1106", not "output is identical there". The identity claim rests on the default
leg's byte-identical `per_constraint`. Two gotchas for whoever runs the next one:
`classify_corpus` calls `run_prolog` with the hardcoded default `timeout=300` and kernel_v1
needs more (raise it in a throwaway driver, not in `run_pipeline.py`); and a first attempt
reported `[exited with code 0]` while the Python underneath had raised `TimeoutExpired` — the
`| tail` in the invocation swallowed the exception status, success-shaped absorption at the
shell boundary.

**Census reconciliation, because arm A claims CLOSURE.** Two different bypass counts with no
bridge would leave that claim resting on air. This instrument's own stages:
239 naive → 132 (predicate INDICATORS excluded) → 115 (meta-predicate CLOSURES resolved) → 98
(FACADE reexports resolved) + 18 write-only corpus-schema heads = **116 rows**. The plan's
recon reported **279** and is **superseded, not bridged**: scope does not explain the gap
(including `probsets/` moves this instrument 239 → 242, not 279), so the difference is the
parser, and that recon documented its own arity defects — a mis-arity'd parse inflates the
count of distinct (module, predicate, arity) triples. Do not cite the 279.

**Also witnessed (invocation, not a defect):** a bare `./scripts/gate.sh` reports a FALSE RED
on `gap surfaces` — `ModuleNotFoundError: No module named 'pandas'`, because the row shells out
to `python/query.py` and `gate.sh` calls bare `python3`. Run it as
`PATH="$PWD/.venv/bin:$PATH" ./scripts/gate.sh`. The repo `.venv` has pandas 3.0.5 and the row
is green under it. `module_boundary_check.py` is stdlib-only and unaffected.

**Housekeeping note for the operator:** a pre-existing `stash@{0}` ("WIP on main: 2ad08ed1")
is present in this clone. It was accidentally popped and immediately reverted during this
session (`ISSUES.md` / `issues/INDEX.*` restored to HEAD); **the stash entry itself was not
dropped and is intact**. Nothing of it was kept.

## 2026-08-17 — [correction-key] The cohort-zero stability table's `status: stable` is NOT positive-stable: `victims` is 0/6 positive (its 4 stables are shared ABSENCE), and the cast blast radius reaches classification at NAME-IDENTITY grade via `constraint_captured/1`
**Files:** audits/2026-06-12_cohort_zero/stability_table.json, python/cohort_stability.py, prolog/narrative_ontology.pl, prolog/drl_core.pl, prolog/signature_detection.pl, prolog/constraint_indexing.pl, prolog/logical_fingerprint.pl, prolog/stakeholder_seats.pl, prolog/commentary_census.pl, python/audits/oq190_blast_radius.py, prolog/probe_oq190_edge_admission.pl, ISSUES.md, CLAUDE.md
**Tier:** correction-key

OQ-190 closed scoped: SUSPECT = 17 + 221 + 209 = 447 rows across 86 files; `-and-survives` 0, `cleared` 0. Citation corrections: never read `status` off `stability_table.json` without `agreement_kind` (`victims` is 4/6 stable but 0/6 positive — shared absence; promoted to CLAUDE.md); cast positive-stability is 3/54 and not uniform, so "cast is 0/6 draw-stable" is a population claim, and the verdict bucket (7/12) is a different regime from cast. `constraint_captured/1` (`narrative_ontology.pl:332–335`) is a NAME-IDENTITY join on the classification path (gates `drl_core.pl:420`, `signature_detection.pl:1220/1378/1477`); neither verdict atom reaches `dr_type`.
Do-not-chase facts: `check_indexical_relativity/1` does not exist; `has_mandatrophy_declaration/1` has zero consumers; `founding_problem_corroboration_class/2` is 0/4205 authored. Tripwire (unpromoted, zero consumers today, armed for the first reader): `story_provenance/8` arg 8 (`sampling_params`) is a comma-separated `k=v` BAG inside a comma-delimited Prolog term, so a naive arg-split truncates it at the first comma and yields a plausible, well-formed, silently wrong value.
Limb-3 CLOSED resolved-by-corpus on ONE 28-story haiku cell where temperature is constant (`max_tokens=16384,temperature=api_default`); do NOT read it as answering temperature corpus-wide — 199/279 stories carry no temperature term (GAP-37); reserve released. The absence is a whole-block emission failure owned by OQ-202. `n_constraints` silently included 26 `*_contradictions` non-stories (story-level absence 17/253 = 6.7%, not 15.4%) → OQ-306. `shared_agent_link/4` has zero edges on cohort zero — use a live or twin leg.
Pointers: `audits/2026-08-17_oq190_blast_radius/`, `f80bc3eb`, `8c34157f`, OQ-190, OQ-118, OQ-202, OQ-304, OQ-305, OQ-306, GAP-37.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-17 — [tripwire] Dispatch heads are CONVERTED: a bound call to classify_from_metrics/6, constraint_signature/2, or classify_by_signature/3 now means "the engine assigns" — reverting a head to the atom form re-arms Pattern 7 and gate row `dispatch head` goes RED
**Files:** prolog/drl_core.pl, prolog/signature_detection.pl, prolog/isomorphism_engine.pl, prolog/dispatch_head_check.pl, python/dispatch_head_check.py, python/bound_selector_check.py, python/check_logic_symbolic_drift.py, scripts/gate.sh, prolog/tests/test_dispatch_bound_call.pl, prolog/boltzmann_compliance.pl
**Tier:** tripwire

**The conversion (fresh-variable heads + unify-after-cut, the dr_type/3 idiom; audit
`audits/2026-08-17_bound_dispatch_hardening/`, fix commit `6c40a0bb`).** Every clause of
the three predicates binds its output AFTER the cut, never in the head. Consequences a
future editor must know: (1) **do not "simplify" a head back to
`classify_from_metrics(..., snare) :- ...`** — that re-creates the bound-probe shape
(bound calls skip earlier clauses' cuts and answer "body holds in isolation"; 311
manufactured cells were witnessed live on `testsets/` alone, 4,694 across five legs);
the gate row `dispatch head` (definition-site walker + MUST-NOT-FIRE registry) and
`tests/test_dispatch_bound_call.pl` both go red on the revert. (2) The zero-diff pilot
witness is **output-preserving on the witness set, semantics-changing by construction**
— never cite it as "behavior-preserving". (3) `check_logic_symbolic_drift.py`'s span
extraction is anchored to the NEW terminal clause text — restructuring the clause set
again means re-anchoring it (it fails loud). (4) `cluster_by_signature` now enumerates
`corpus_constraint/1` — with fresh-variable heads an UNBOUND-C findall over a cut
cascade is pruned to the first generated solution, so never write
`findall(C, converted_pred(C, boundatom), L)` expecting a census. (5) The live
`boltzmann_invariant_mountain` bound-`false` defect (unconditionally inconclusive since
its clause 1 landed) is OQ-302, NOT fixed here — do not cite mountain invariance
results until it lands. Follow-on rollout (class-B conversions, cs_verdict repair,
bound_selector_check retirement proposal, MaxEnt catch+default arms): OQ-303.

## 2026-08-17 — [tripwire] OQ-278 RESOLVED — one taxonomy, seven members at eight indices; the citation freeze is LIFTED, and renumbering a member is a CONSUMER SWEEP
**Files:** CLAUDE.md, docs/technical/build_discipline.md, AGENTS.md, README.md, python/doc_pattern_check.py, python/pattern_citation_check.py, python/bound_selector_check.py, docs/technical/doc_pattern_check.md, scripts/gate.sh, docs/amnesiac_institution/amnesiac_institution_v0_6.md, ISSUES.md, audits/2026-08-14_oq278_index_collision/WRITEUP.md, audits/2026-08-14_oq278_index_collision/PREREGISTRATION.md
**Tier:** tripwire

**THE RULING.** R2 = C2, R1b′ executed. `CLAUDE.md` and `docs/technical/build_discipline.md` now
publish the same member at the same index: 1 produced-but-not-consumed, 2
one-canonical-thing-became-two, **3 VACANT (never reused)**, 4 fabricated-default, 5
absence-satisfies-the-gate, 6 success-shaped-absorption, 7 bound-probe-bypasses-clause-order, 8
recap-as-witness-substitution. **Ground: read-site weight** — nine of eleven publishing sites are
internal to the detail doc; the two on the other side include the always-loaded file. The 5:1
edit-count measure is explicitly not the ground. Symmetry is **unified indices, asymmetric depth**:
a document may carry a member as a pointer entry, but **every pointer must state the TELL, not the
member** — a name-drop is indistinguishable from absence at the read site, which is exactly what
the pre-repair "bound-probe" mention was. The interim `CM-Pn`/`BD-Pn` freeze is **lifted**;
`Pattern N`/`PN` is still seven-way overloaded outside this taxonomy, so name the taxonomy when
context does not.

**TRIPWIRE 1 — RENUMBERING A MEMBER IS A CONSUMER SWEEP, NOT AN EDIT, AND NOTHING GOES RED IF YOU
SKIP IT.** Moving `bound-probe` off index 3 strands every citation that resolved *correctly* to
`BD-P3` — a second stale class, created by this ruling rather than by the 2026-08-11 vacating.
Declare the population in `pattern_citation_check.DISPLACED` **before** the move (gate row
`displaced cites`, renamed from `vacated cites`; one manifest block per displaced member, carrying
the STATE that says why its citations are stale, because the state decides the repair). Do it
first, not after: mechanism recovery is what distinguishes those citations and it gets harder once
index 3 resolves to `bound-probe` in **neither** document. The 2026-08-11 vacating skipped this and
stranded nine pointers — the third time repairing this taxonomy committed the defect it
instantiates; declaring first is what kept this close from being the fourth.

**TRIPWIRE 2 — A SELF-COUNTING DOCUMENT IS CORRECT ONLY AT A FIXED POINT, AND REACHING ONE
REQUIRES THE LAST WRITE TO BE TOKEN-FREE.** The audit's `WRITEUP.md` publishes a census of a
line-keyed sweep that scans `WRITEUP.md`. Its published 750 rows was **stale at its own commit**
(`fd73ec9e`'s own TSV held 755; `c06bcb26` took it to 761 untouched) — not degraded by later
drift, which is the more forgiving story the plan assumed. Method that works: land all prose,
`--sweep`, patch **only the numerals** (a digit carries no countable token), `--sweep` again and
confirm the count did not move. And **stamp no md5 of the artifact inside it** — the label set is
line-keyed, so a content hash invalidates itself as it is written, which is the audit's own
*pin the PRODUCER, never the artifact's content* corollary applied to the file that recorded it.

**TRIPWIRE 3 — A POSITIVE CONTROL PINNED TO A SITE ON ITS OWN INSTRUMENT'S REPAIR LIST RETIRES
ITSELF THE DAY THE INSTRUMENT WORKS.** `pattern_citation_check`'s second control was anchored on
`docs/design/design_gaps.md`'s cross-wired citation. Repairing that citation turned the control RED
and blocked the sweep from writing a label set at all. It was **re-anchored, not deleted**, onto
artifacts nothing is licensed to edit — a dated audit finding (`fabricated-default`), a frozen
`_BEFORE` snapshot (`recap-as-witness`), a completed audit log (`bound-probe`) — one per
recoverable mechanism, strictly more coverage than the two it replaced. Loud, so it stays history
rather than a promotion, but worth knowing before anchoring the next control.

**Also landed, and checkable rather than remembered.** `DECLARED_COLLISIONS` and
`DECLARED_SPINE_LAG` are now **EMPTY — the strong state**, nothing exempted, so any divergence is a
new fork and reds immediately; two controls that could only be forced by contradicting a live
declaration are now forced by a **synthetic manifest** rather than dropped (selftest 6/6 → 7/7).
The discrimination record was re-run on the new 8-slot shape: `--pairwise 220739b8` FIRES,
`--pairwise 4f623017` DECLINES. The record repair walked all four §4.4 "wrong labels" against the
new numbering and **all four are retroactively correct** — the class emptied itself; the principle
that decided the rest is *claims are point-in-time, pointers are navigation*. `bound_selector_check`
no longer prints `BD-P3` at users. R4 applied: `amnesiac_institution_v0_6.md` §5.1 amended and a
new §5.2.1 records the delay's measured cost. Full account:
`audits/2026-08-14_oq278_index_collision/` (`WRITEUP.md` §7, `PREREGISTRATION.md` AMENDMENT 3);
ISSUES OQ-278 resolved; OQ-294 and OQ-287 unblocked.

---

## 2026-08-17 — [tripwire] OQ-251 RESOLVED: maxwell's `natural_law` loss was `8b5a34b8`, NOT OQ-70 — a single-variable isolation over a 126-commit span cannot name a commit
**Files:** prolog/narrative_ontology.pl, prolog/signature_detection.pl, prolog/tests/test_oq113_dead_natural_law.pl, prolog/drl_core.pl, prolog/routing_sink.pl, python/container_typology_analysis.py, python/extract_corpus_data.py, python/linter.py, audits/2026-07-25_oq66_nlwb_filter_cutover/GATE2_REWITNESS.md, ISSUES.md
**Tier:** tripwire

**TRIPWIRE 1 — a controlled comparison can be right about WHAT it measured and still not license
WHICH CAUSE.** `GATE2_REWITNESS.md`'s A-vs-C isolation (era engine vs HEAD, same `kernel_v1`
corpus) correctly established *engine regime, not corpus*. It then named **OQ-70 / `72ec2cdd`** as
the cause. That span contains **126 commits including both candidate commits**, so it could never
discriminate them — the attribution was an inference the isolation did not license, and it
propagated into `prolog/narrative_ontology.pl` (the gate-2 ruling's stated basis), into OQ-251's
own framing, and into OQ-251's "over-determined by TWO independent blockers" claim. **Before
attributing a behavior change to a commit, bisect it.** The tell is a comparison whose two arms are
separated by more than one change.

**The correction, behaviorally witnessed** (three-point bisect, `git archive` scratch trees, corpus
byte-identical at every point — maxwell md5 `9178deb2…` at all three commits *and* the live
worktree, no churn in-window):

| point | commit | `has_viable_alternatives` | `constraint_signature(maxwell, S)` |
|---|---|---|---|
| 1 | `f600599b` (pre-both) | `false` | `[natural_law]` |
| 2 | `8b5a34b8^` = `a4297632` (**post-`72ec2cdd`**) | `false` | `[natural_law]` |
| 3 | `8b5a34b8` (post-fail-close) | `unknown` | `[coupling_invariant_rope]` |

Binding commit: **`8b5a34b8`** (2026-06-11, OQ-43/OQ-44 fail-close). Point 1 REPRODUCES arm C, so
the apparatus was validated against a known result before anything downstream was read. Two further
independent kills of the old attribution: `claimed_natural/2` was never on the `natural_law` path
(both producers gate on `natural_law_signature/1`; era-wide its only executable consumer is
`false_natural_law/2` — the arrow runs the *other* way, clause 3 calls `natural_law_signature`); and
maxwell authors an explicit story-level claim at `:114`, so `claimed_natural` source 1 fires
regardless and removing source 2 was **inert for maxwell** even on the claims side.

**TRIPWIRE 2 — `drl_core:natural_law_without_beneficiary/1` is NOT the `natural_law` signature
atom, and a `grep natural_law` sweep silently conflates them.** Different predicate, different
module, never reads the signature; and it is **LIVE** (30 firings on kernel_v1, 0 on the live leg —
two-sided, so its live-leg zero is a corpus property, not a dead path). Its ~15 consumers are OUT
of scope for any "the natural_law detector is dead" claim. Folding them in inflates the finding by
roughly double. Scoping guard recorded in OQ-296's body.

**LANDED (all comment-only; 0 non-comment lines changed across the three `.pl` files; OQ-113
regression suite 3/3 green before AND after; live `signature_detection.pl` md5 unchanged
`1c58deb9…`).** Commit `1b63ba09`: `narrative_ontology.pl` registry-note attribution corrected and
marked AS a correction + kill-condition disposition added; `GATE2_REWITNESS.md` dated **Correction**
block appended (original point-in-time, not rewritten); three drifted cites refreshed, each target
re-verified at edit time (`signature_detection.pl` `:112`→`:117`, `boltzmann_compliance.pl`
`:580`→`:607`; `test_oq113_dead_natural_law.pl` `:359`→`signature_detection.pl:378`).

**Q1/Q2 verdicts.** Q1: **no path** — `natural_law_signature/1` is unsatisfiable **BY
CONSTRUCTION** (both `has_viable_alternatives/2` clauses bind arg 2 to a head literal, `true` /
`unknown`; runtime `listing/1`, static, non-multifile; two-sided control — authoring the only input
clause 1 reads yields `true`, never `false`). Exactly ONE conjunct blocks maxwell;
`BeneficiaryCount == 0` **passes**, so OQ-251's two-blocker text was wrong. Q2: the scope was ruled
three times (OQ-70 claims-side only; OQ-43/OQ-44 fail-close with casualty accepted; OQ-113 fork (b)
documented-not-changed) — chosen, never a side effect. **OQ-248's kill condition evaluated, did NOT
trip.**

**Promotion test: NO CLAUDE.md promotion.** Verified by direct read, not assumed: CLAUDE.md's OQ-70
paragraph (`:898-905`) is entirely about FNL prevalence and `claimed_natural` source 2 — it makes no
`natural_law`-certification attribution and stays correct. (My probes confirm it: FNL fires 0/1106
on kernel_v1 post-fix.) Tripwire 1's general shape is close enough to existing build_discipline
material that promoting it would be over-promotion; it lives here.

**Also found, filed not fixed:** `python/linter.py:684,719` `MISSING_NL_PROFILE` promises a remedy
that cannot work (the binding conjunct is one it never mentions) and cites a stale mechanism
(`get_metric_average` no longer "defaults to 0.5" — OQ-44 disposition (1), `966d53c8`, made it the
`unknown` sentinel). `domain_priors:should_be_natural_law/1` is dead in both senses — 0 firings on
both corpora and 0 consumers repo-wide. One OQ-266 red (`gm_reverse_natural_fires`, `:427-429`) is
dead-by-range, **not** fixture rot, so refreshing fixtures will leave it red. **OQ-296 minted** for
the ~20-consumer surface.

**FOR THE OPERATOR (E5, surfaced not decided):** the 2026-07-25 gate-2 ruling's *stated evidential
basis* was corrected post-hoc. Its substance (narrative/omega-aboutness discriminator) is untouched
and its kill condition did not trip. Whether that warrants an explicit re-affirmation of
`non_agent_beneficiary(entropic_universe_hypothesis)` is the operator's call (OQ-252 instance).
Default recommendation: **the ruling stands.** Surfaced at the site and in OQ-251/OQ-248.

**CORRECTION-KEY — every `natural_law` certification that ever existed rode a FAIL-OPEN DEFAULT, so
OQ-43/OQ-44's "un-certification accepted" describes an event that did not occur.** (Operator-raised
at close; verified.) `has_viable_alternatives/2` clause 1 needs BOTH `affects_constraint/2` AND
`intent_viable_alternative/3`. The latter is authored by **0 of 4,762 story files** — testsets
0/276, kernel_v1 0/1106, original_v6 0/3380, kernel_v2_test2 0/62. (The only repo-wide occurrences
are 3 fixtures in `test_cs_pattern_detection.pl` and some **unqualified v3.1-era** facts in
`archives/datasets/original_v1/` that could not reach `narrative_ontology:intent_viable_alternative/3`
even if loaded — code-read.) maxwell authors 4 `affects_constraint` facts, reaches the second
conjunct, and dies on the empty table; at bisect points 1–2 its `false` is the era catch-all
`has_viable_alternatives(_, false).`. The ledger's named casualty
`thermal_dissipation_constraint` authors **neither** field. **So the fail-close did not COST a
certification, it REVEALED that none was ever earned.** The FAIL-CLOSED disposition is unchanged and
correct — this is Pattern 5 working. What is wrong is the *description*, and anyone citing the
casualty ledger as a cost-of-fail-closing is citing a non-event. Correction filed at OQ-43;
consequence (repairable only by explicit authorship ⇒ "structure or declaration?" from the other
side) routed to OQ-296 as an operator question.

**TRIPWIRE 4 — `has_viable_alternatives/2` is a CONSTANT FUNCTION, so `coordination_scaffold` is
dead too; this is not a `natural_law` story.** (Operator-raised at review; the audit had the datum
and had not drawn the inference.) Range is the singleton `[unknown]` on **all seven legs — 8,688
constraints** (testsets 276, haiku 960, flash 960, kimi 1005, sonnet 1001, kernel_v1 1106,
original_v6 3380), `count(true)=0` and `count(false)=0` everywhere. **Two different deaths:** `false`
by CONSTRUCTION (no clause emits it), `true` by EMPTY TABLE (`intent_viable_alternative/3` has 0
facts anywhere — GAP-08). `affects_constraint` is richly authored (9,523 facts), so clause 1's first
conjunct succeeds abundantly and the predicate dies wholly on the second. **Consequence:**
`coordination_scaffold_signature/1` requires `HasAlternatives == true` (`signature_detection.pl:458`)
and fires **0/276 live, 0/1106 kernel_v1** — a second named cascade signature that cannot fire.
`reading_registry.pl:115` registers the predicate `total_on_domain`, so the OQ-137 totality gate
passes VACUOUSLY on a constant. Scope widened at OQ-296; GAP-08 amended at its own site (its
casualty language stated the claim independently and an OQ-43 correction does not reach it).

**TRIPWIRE 5 — a BOUND second argument to `constraint_signature/2` is OVER-PERMISSIVE; use `once/1`
UNBOUND for any census.** Binding the signature atom skips earlier clauses on head unification and
so bypasses their cuts: `constraint_signature(C, ambiguous)` returns **276** on the live leg versus
**0** through the real cascade. This audit made the mistake on itself — it reported `natural_law` 0
"while 273/273 and 1106/1106 constraints carry *some* signature," implying a healthy signature layer.
Real distribution: **kernel_v1 is 739/1106 `unknown` (67%)**; live is 26/276 `unknown` with
`constructed_high_extraction` 142 dominant. **The zeros survive and are strengthened** — a zero from
an over-permissive query is conservative — but a bound-arg NONZERO is an artifact until checked, and
(coverage review below: this tripwire is a RE-DISCOVERY of `build_discipline.md` Pattern 3, dated
2026-05-30, whose worked example is this exact query),
the denominator gloss hid a bigger fact than the finding it was supporting.

**THE SESSION'S ACTUAL RECURRING DEFECT — and it is NOT the routing story this entry otherwise
tells (operator correction, 2026-08-17; recorded because the routing framing is the one a later
reader would otherwise inherit).**

Four claims in this session were wrong or unsupported when made: *"wrong query, zero output
change"* (`:450`), *"RED at dcde9591"* as a durable record, *"the carve-outs are fine"*, and
*"no recorded finding cites this"* (before OQ-298's enumeration ran). It is tempting — and I did
frame it this way — to call these *true sentences read as stronger claims*. **That framing is a
notch generous and it fits only two of them.** `the carve-outs are fine` was not a true sentence
read strongly: it was **an unverified property asserted as checked, and two of the four
carve-outs turned out to be false.** Same for the consumer claim.

**What all four share is narrower and more useful: the second side was never run.** No
plant-and-restore on the carve-outs. No grep for consumers. No test of whether the anchor
survived a rebase. No per-id check of what the excess conjunct actually blocked. **Each was
cheap — every one took a single command when it was finally run — and each was skipped at the
moment the claim was written, not later.**

**This is the same category as the one-sided FNL control earlier in the arc, which this audit
correctly classified as NOT a routing failure** (the rule reached the instance; it was applied
late). So the defect that actually recurred four or five times this session is the one the
audit *diagnosed and then proposed nothing for*. The score is uneven and worth stating plainly:
bound-probe got a gate row; gating-count got a same-pass clause in `audits/README.md`;
**control-written-after-the-probe got a diagnosis and no fix, and it is the one still firing.**

**The conclusion the record should carry: this session's recurring defect is VERIFICATION ORDER
IN PROSE, not rules in files.** Rules-in-files was the visible story because it produced
artifacts (a promoted rule, a gate row, three OQs). Verification-order produced no artifact,
which is precisely why it kept recurring and why it would otherwise close unrecorded. Deliberately
NOT converted into more apparatus here — the fix is ordering, and naming it is the intervention.

**COVERAGE REVIEW (operator asked: "probably already in docs/technical/ and CLAUDE.md but review
anyway"). Answer: docs/technical/ YES — BOTH rules. CLAUDE.md: NEITHER.**
- `build_discipline.md:601` **Pattern 3 — Bound-probe bypasses clause-order**, dated **2026-05-30**,
  whose worked example is `constraint_signature(C, natural_law)` — the exact query form. TRIPWIRE 5
  above is a **re-discovery**, not a discovery.
- `build_discipline.md:1669` **"A gating count is not a finding without its composition"** names the
  error precisely, *and* specifies the half that was missed: the breakdown is computed **in the same
  pass** as the count, "**never as a follow-on when someone doubts the headline**." The 67%-unknown
  breakdown was computed exactly as a follow-on when the operator doubted the headline — textbook,
  including the timing.
- **CLAUDE.md carried neither.** Its only occurrence of "bound-probe" is inside the CITATION FREEZE
  (naming the colliding index, never teaching the rule); its index 3 is the vacated grave. **The rule
  that would have prevented the error was unreachable from the always-loaded file**, which is why the
  instance made it. **Repair landed:** BD-P3 promoted into CLAUDE.md as a **NAMED, explicitly
  unnumbered** rule — sidesteps the OQ-278 freeze (a named rule needs no migration whatever P4 is
  ruled) — carrying the over-permissive asymmetry (bound zero conservative / bound nonzero artifact)
  that BD-P3 itself does not state. Evidence filed on OQ-278: **vacate-and-leave-empty is not
  cost-free even when the demotion is right** — "the number is retired" and "the mechanism is still
  taught" are separate questions, and only the first was asked.
- **Deliberately NOT promoted:** the gating-count rule. Its general form is already always-loaded in
  the governing stance ("Distrust the aggregate… a count… can read as success while concealing the
  opposite"), so promoting the specific rule would be the over-promotion CLAUDE.md warns against.
  **Flagged for the operator instead:** the **same-pass** clause is the operative half, and the
  governing stance does not carry it — distrusting a count does not tell you to compute its
  composition before it becomes a headline.

**TRIPWIRE 6 — BD-P3 is now a GATE ROW (`bound selector`), and it found 5 live call sites the
documentation had not.** `python/bound_selector_check.py` in `scripts/gate.sh`. Registry-driven
(`CUT_ORDERED`, opt-in — an unregistered predicate is NOT checked and NOT reported safe);
exemptions require a **reason string**, never a bare path, or the list decays into "sites someone
silenced" (currently 0 exemptions — the 5 sites were REPAIRED, not silenced).
**Discrimination record (naturally-arising pair, gate written BEFORE the fixes, deliberately):**
RED with exactly 5 sites at **`dcde9591`**, GREEN at the repair commit. The sequencing was the
point — fixing first would have shipped a row that had never gone red, i.e. indistinguishable from
a matcher that silently misses (OQ-297's own argument).
**The checker had the defect it was built to catch, on its first run:** it reported 16 "violations",
of which 11 were the predicate's own clause HEADS (definitions, not calls) and its own docstring +
fixtures (self-fire). An introduced instrument inherits the discipline; the count was fixed before
it was believed. Both carve-outs are now selftest rows (11 fixtures: 4 violation shapes, 7 negative
controls incl. clause-head and comment-line).
**`test_reading_totality.pl:139` — the repair did NOT go red, and that is the informative
outcome.** This is the one site where the repair changes *what is proven* rather than *what is
queried*, so it carries its own discrimination event. Measured:

```
ALL solutions (unbound) for tst_rt_unauthored = [unknown]
once/1 cascade winner                          = unknown
OLD bound form                                 = succeeds
```

**Newly-proven fact, worth writing down because the test's name now implies it and nothing
established it before:** the engine genuinely lands on `unknown` for `tst_rt_unauthored` — a
single solution, the honest-abstain fallback, reached as the real cascade winner rather than
merely satisfiable. The old bound form passed *only because nothing earlier fires on that
fixture*, which is contingent on the fixture, not guaranteed by anything. **Forward value of the
strengthened form:** if a future schema or clause change made an earlier lock fire on
`tst_rt_unauthored`, the old form would still have passed (wrongly, proving only that the
fallback body is satisfiable) while the new form goes red. The test was not masking a defect
today; it was incapable of detecting one tomorrow.

**Repairs, all unbound + post-filter:** `diagnostic_summary.pl:424` (latent),
`diagnostic_summary.pl:450` (**LATENT, MASKED BY AN UNRELATED CONJUNCT — not "harmless"**: its P6
pattern ANDs with `excess_extraction < 0.05` and every over-counted id carries excess 0.13–0.28,
witnessed per-id on 3 legs, so blast radius is zero *today*. Nothing ties that threshold to this
defect and nothing guarantees it stays at 0.05; written as "no output change" it reads as harmless
and the next reader treats a masked defect as a non-defect), `routing_sink.pl:120` (latent), `test_reading_totality.pl:139` (the bound form was the
WEAKER assertion — `unknown` is the LAST clause, so binding it proved only that the fallback body
is satisfiable), `python/fcr_ablation.py:75` (**NOT insulated → OQ-298**).

**TRIPWIRE 3 — a dirty→clean transition in `git status` does NOT mean "stale index stat"; another
instance may have just committed.** This audit made that mistake on itself and recorded "no
concurrent writer" in its own log: `git status --porcelain` showed ` M KNOWN_STATE.md` etc., a
follow-up `git diff --stat` came back empty, and the empty diff was read as a stale stat. It was
`f64384d3` (OQ-285 review round 2) landing at **03:12:00**, the same minute. Two live readings,
one command run, the convenient one reported. **Separate them with `git rev-parse HEAD` / `git log`,
not with a second content read** — content reads cannot distinguish "stat was stale" from "someone
just committed it." No damage here (engine tree byte-identical across the two commits, verified;
the only write-set overlap was `KNOWN_STATE.md`, edited after and anchored on the new content,
committed clean, checker 0 problems), but the *inference* was exactly the kind this entry's
TRIPWIRE 1 is about, made by the instance correcting it. Correction block: top of the audit log.

**Operator's diagnosis (2026-08-17), recorded because it locates the weak link precisely:** the
plan's sequencing constraint was *"check with the operator if unclear"* — **which is not a check.**
And the inference ran backwards: a dirty→clean transition is *affirmative evidence of a writer*, not
of its absence. **PROPOSED, NOT BUILT (needs a ruling — it touches committed apparatus):** a
standing pre-flight probe replacing the prose instruction — stamp `git rev-parse HEAD` at session
start, re-read before the first write, and fail loud if it moved. Home would be
`.claude/settings.json` (SessionStart + PreToolUse), which is versioned project apparatus, so this
is above the fix-simple-errors threshold and is flagged rather than implemented. A cheaper variant
needing no hook: add the HEAD stamp to the audit-log template alongside the prereg md5, so the
comparison is forced at close even when nobody thought to check at start.

Witness: `audits/2026-08-17_oq251_natural_law_reachability/` (WRITEUP.md, audit_log.md,
PREREGISTRATION.md md5 `f7336ee7…` recorded above the first result line, two probe `.pl` files).

---

## 2026-08-17 — [tripwire] A static clause-coverage read is a hypothesis, not a witness — 2 for 2 wrong in one session; and `total_on_domain` is not a totality proof
**Files:** docs/technical/build_discipline.md, prolog/signature_detection.pl, prolog/stakeholder_seats.pl, prolog/reading_registry.pl, prolog/drl_core.pl, python/run_pipeline.py
**Tier:** tripwire

**The warning.** *"I enumerated the clauses; every one with first argument X returns Y, therefore
the branch is unreachable"* reads like verification and is not. Two such claims were made and both
falsified in one session (2026-08-17, OQ-285 review,
`audits/2026-08-17_oq285_mode3_measurement_arm/`) — corrected by **running** the entry point, not by
reading harder. Full entry, mechanisms, and the discharge template:
`build_discipline.md` → *A static clause-coverage read is a HYPOTHESIS, not a witness*.

1. `derive_directionality_for_stakeholder/3` is registered `total_on_domain`
   (`reading_registry.pl:110`) and is nonetheless **partial**: a malformed `exit_options` under a
   *well-formed* role fails at `stakeholder_seats.pl:76` inside the `->` then-branch, so the
   canonical-power fallback at `:79` never sees it. Latent, not live (0 malformed atoms in 19,414
   agent seats across five legs).
2. *"Every reachable `resolve_modal_signature_conflict/3` clause with first arg `unknown` returns
   `unknown`"* — wrong twice. `integrate_signature_with_modal/3`
   (`signature_detection.pl:812-814`) calls **`resolve_with_perspectival_check/4`**, whose
   `false_ci_rope` clause at `:846` **cuts before** the clause being read at `:946`; and two
   reachable paths (`:843-845` piton refinement, `:939` CI-rope via the `:862-863` fallthrough) map
   `unknown` to a real type on **29 live seats**.

**Why here specifically:** cuts as position-encoded cascade priority, if-then-else else-arms
unreachable from inside the then-arm, and a wrapper layer that intercepts before the predicate you
are reading. Source order ≠ dispatch order, and a clause table encodes none of the three.

**Discharge template (cheap):** split the *consumer's own* call chain at the boundary in question,
emit both halves per item over the corpus, cross-tabulate. `seat_dump.pl` in the audit dir is the
worked example — it answered in one run what the clause read got backwards, and its zero cell got an
ablation-lever control (0 → 4 → 0).

**Corollary — `total_on_domain` means "total on the data we have."** The OQ-137 suite checks
exactly-one-solution per domain key over the *loaded* corpus, so a predicate total only because no
adversarial input was authored registers green. Cite such registrations at that altitude.

**Related, same session:** `residual_signature_firing/1` (`signature_detection.pl:1028-1032`) — the
monitor behind `_prolog_residual_signature_gate()` (`run_pipeline.py:840-861`) — evaluates at
`default_context` while the demotion it guards happens per seat; 559 seats sit outside its domain
(0 currently on a residual pattern). Filed as incidental item 9 in the audit dir, unminted.

---

## 2026-08-15 — [correction-key] Two standing rules migrated out of closed OQs (OQ-34 MI-threshold visibility, OQ-54 axis-irreducibility); general rules are the ones the file-keyed channel cannot carry
**Files:** prompts/constraint_story_generation_prompt_json.md, prompts/uke_scope_v2_json.md, agent/story_generator_base.py, agent/generate_kernel_corpus.py, agent/c-orchestrator.py, prolog/cs_kernel_registry.pl, python/enhanced_report.py, ISSUES.md
**Tier:** correction-key

**Rule 1 (from OQ-34, resolved).** Thresholds that are *definitional bounds* on the substrate may
be author-visible; **measurement-independent decision rules the engine applies must NOT be** — an
author who sees an MI threshold satisfies it mechanically and the classification stops carrying
information. χ thresholds are MI by construction. Three-way rubric when editing any authoring
prompt: D-both → keep; D-direction/MI-value → keep the direction, strip the number; MI-both →
strip. This is the GENERAL form of the specific `epsilon_bin` prohibition at KNOWN_STATE
2026-06-12 / OQ-117, and it was written first.

**Rule 2 (from OQ-54, mitigated).** `cs_kernel_obstruction/4` is built **observer-blind** — it
reads only `cs_reading_relation`, never χ or `live_index` — because Theorem 7 / detection
independence makes the reading-axis obstruction gradient-orthogonal to the observer one. It
**must not be reduced to** the observer obstruction. Consequence for report surfaces: a
`dr_type`-derived statistic (pairwise Jaccard, H¹-across-readings) is **not** evidence about
reading distinctness, and two readings can be axiomatically contradictory while computing
identically.

**Why these two and not the other 22.** A sweep of resolved OQs carrying imperative prohibitions
found ~90% already named somewhere in KNOWN_STATE; these were the exceptions. They are the
exceptions **because they are general** — a cross-cutting methodology rule has no natural
`**Files:**` line, so the `PreToolUse` file-keyed channel has nothing to key on. The channel
systematically under-covers exactly the rules with the widest scope. (Count caveat: the sweep's
size moved 32→36→24 across three regex cuts, so treat "how many" as fuzzy and the ~90% coverage
ratio as the robust part.)

**Both rules were violated in one session (2026-08-14/15) by an instance that had not read them** —
Rule 1 by proposing to wire `epsilon_bin` into the authoring prompt, Rule 2 by reading a pairwise
Jaccard as a fact about reading relationships and carrying it into an essay draft. Rule 1 was
caught only because the instance later happened to edit a file OQ-117's entry names; Rule 2 was
caught by replication, not by any rule. **Delivery is edit-time; both decisions were
proposal-time.** Surfacing design (a STANDING section on the resolver menu) is unbuilt — see the
OQ minted for it.

## 2026-08-15 — [tripwire] c-orchestrator reconciles declared-vs-landed and can now exit non-zero; the kernel report block is axis-grouped
**Files:** agent/c-orchestrator.py, python/enhanced_report.py, audits/2026-08-14_cheap_confession_codraw_replication/WRITEUP.md, ISSUES.md
**Tier:** tripwire

**The silent mistake this prevents (two, both restoring a success-shaped summary).**

**(1) Do not drop the RECONCILIATION block from either generate path, and do not remove the
`sys.exit(1)` at the end of `main()`.** Before 2026-08-15 `main()` fell off the end, so the
process exited 0 no matter what happened — there was no failure channel out of the program.
A run that lost a story printed a diagnosable cause (`FAIL <cid>: 'stakeholders' is a required
property`; `FAIL <cid>: JSON_PARSE_ERROR`), then reported `Generated 6 stories` and exited 0.
**The defect was never detection — it was reconciliation:** the error was announced and the
summary reported success anyway. Both paths now compare the declared seed set against what
LANDED, counted from json+pl **on disk** via the same predicate `--close-gaps` retries on —
never from the backend's `succeeded` set, which is a claim about persistence sourced from
something that is not persistence. A shortfall sets `status="partial"` (new StepResult value;
no step aborts on it — partial work is kept). Discrimination record, naturally-arising, no
authored fixture: `codraw_01` DECLINES 7/7, `codraw_02` FIRES on `menu_curation_capture`,
`codraw_03` FIRES on `proceduralist_reading`.

**(2) Do not un-group the `--- KERNEL: ---` block.** It renders two axes the architecture keeps
separate: authored committer structure (readings, axiom conflicts, obstruction, terminals) and
computed observer quantities (reading-robustness, H1-across-readings, pairwise Jaccard — all
`dr_type`-derived). `cs_kernel_obstruction` is observer-blind BY CONSTRUCTION
(`commitment_systems_sketch_v6.md` §8.1 / Theorem 7), so the two can disagree by design — two
readings can be axiomatically contradictory and computationally identical (witnessed: J=1.000
between the declared-contradictory pair). Rendered unmarked under one heading, this invited
reading an observer statistic as a committer fact about reading distinctness, which is how a
cross-axis claim reached a published essay draft. Groups are `[committer axis — authored]` and
`[observer axis — computed dr_type; SINGLE DRAW, unreplicated]`.

**Caveat on (2), recorded because it bears on whether to extend the approach:** across this whole
arc the durable catches were **replication and operator rulings, twice each; annotation caught
nothing.** The reader who made the cross-axis error had already quoted the `dr_type` provenance
back before making it. Treat the labels as cheap and possibly-helpful, **not** as the fix — the
fix for a claim that should not be load-bearing is re-running it. Provenance:
`audits/2026-08-14_cheap_confession_codraw_replication/` (k=3 co-draw, `Fired: live`).

---

## 2026-08-14 — [correction-key] The interim `CM-P4`/`BD-P4` namespacing freeze (SUPERSEDED 2026-08-17), and the corrections to OQ-278's own figures
**Files:** audits/2026-08-14_oq278_index_collision/WRITEUP.md, audits/2026-08-14_oq278_index_collision/PREREGISTRATION.md
**Tier:** correction-key

SUPERSEDED 2026-08-17 — DO NOT FOLLOW the interim `CM-P4`/`BD-P4` namespacing instruction: OQ-278 ruled one taxonomy (both documents publish the same member at every index), so writing `CM-P4`/`BD-P4` asserts a distinction that does not exist (see the 2026-08-17 entry "OQ-278 RESOLVED — one taxonomy…"). Tier/Files narrowed on purpose so the hook stops delivering the retired instruction.
Surviving figure corrections: the dating rule is VOID — old citations are recovered by MECHANISM (55 of 66); `Pattern N`/`PN` overload is seven-way (stated six here); wrong labels 1 → 4 (one in code, `prolog/coercion_projection.pl:86`); stale pointers from the 2026-08-11 vacating were 9, not 3. The `P3 = 0` figure from the frozen OQ-277 prereg is INADMISSIBLE (per-pattern (iii′) agreement is not reportable) — struck. R2's ground is read-site weight, not the 5:1 edit count.
Instrument notes: `doc_pattern_check.py` compares names per index, never totals (counts converged at `220739b8`, the commit where contents diverged); if you touch `CM_BOLD_RE`, run `--list` and confirm every index resolves on both sides (it needs `re.DOTALL`). OQ-294 must consume the label set produced at `fd73ec9e` or later, never the under-recovered `6e7df53f` copy — pin the PRODUCER, not the content (verify by `--sweep` then `git status` clean).
Pointers: `audits/2026-08-14_oq278_index_collision/`, OQ-278, OQ-294, `220739b8`, `4f623017`, `fd73ec9e`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-14 — [tripwire] OQ-287 Pass A: the derivation left v0.6. §2.1–2.7 are VACATED and never reused; citations into concealment are DIGEST-PINNED and a digest fire means re-read, not bump
**Files:** docs/amnesiac_institution/amnesiac_institution_v0_6.md, docs/concealment/concealment_without_a_concealer_v0_4.md, docs/concealment/README.md, docs/amnesiac_institution/README.md, python/claim_cite_check.py, audits/2026-08-13_oq287_defork/claim_digest.sh, audits/2026-08-13_oq287_defork/checks.sh, scripts/gate.sh, ISSUES.md
**Tier:** tripwire

**Four things a fresh agent would get silently wrong.**

1. **`amnesiac_institution_v0_6.md` no longer carries the derivation.** §2.1–2.7 were vacated
   2026-08-13; §2 is a one-sentence conclusion quoted from `CWC:C1@…` plus pinned citations, then
   preserved repository material at **`2.A`–`2.D`**, then §2.8/§2.9 at their old numbers. **The
   numbers 2.1–2.7 are deliberately empty and must never be reused** (P3's precedent: a visible gap
   is a checked fact; a silent renumber is a fork). Editing v0.6 at all: it admits **pointer-only**
   edits — forward pointers and redirect notes — and no content edits.

2. **Citations carry a content digest over the WHOLE Appendix A row, kill condition included.**
   `CWC:A2@31548228`. Editing a row's *kill condition* moves the pin and fires every citing site
   even though the quoted claim is untouched — **that is the mechanism working, not a false alarm.**
   Witnessed 2026-08-14: correcting `E1`'s Owed cell moved `884ea0b6 → 911a4db5` and fired six
   sites; all six were re-read and one improved. Fifteen other digests recomputed identical, which
   is the discrimination — a scheme that fires on everything is indistinguishable from one that
   fires on nothing. **On a fire: RE-READ the site and decide, never bump the hex.** Recipe is a
   script, never prose: `audits/2026-08-13_oq287_defork/claim_digest.sh` (a prose recipe was
   implemented two incompatible ways in one turn and every digest was wrong).

3. **`claim_cite_check` scans the WHOLE repo including untracked files, and is blind to aptness.**
   Scope is `git ls-files --cached --others --exclude-standard`: tracked-only once shipped as a
   silent hole where a new document's stale pin was invisible until committed. A pin inside a
   `PIN-RECORD` sentinel is a *record* of a past state and is counted, not checked. **What it cannot
   see: whether the cited row is the RIGHT one.** A citation aimed at `A2` where the argument needs
   `A4` reads green forever. Section-only refs (`CWC` §5.1/§5.4/§9.1/§3.2) have no row and are
   unpinnable by construction — counted via `--list --unpinnable`, never checked. **Do not "fix"
   that by minting Appendix A rows for those sections**: that is the instrument reshaping the
   substrate to fit itself.

4. **§2.8/§2.9 are DECLARED TEMPORARY, and §2.9(b) is cited in correspondence already sent.**
   They keep their numbers and their text; when the practice paper lands they become the superseded
   side and gain a **forward pointer**. §2.9(b) keeps its letter, so the sent letter's citation
   resolves correctly before and after.

   > **[CORRECTED 2026-08-20 — original preserved, per the corrections-on-close rule.]** This item
   > read: *"`LETTER_2026-08-11_wu.md` cites `§2.9(b)` and cannot be edited, so the redirect owed
   > when the practice paper lands is needed **at sub-item granularity**. That limb has **no owner**
   > and carries a review date of **2026-09-14**."*
   >
   > **Wrong in its inference, not its facts.** The letter does cite `§2.9(b)` and is uneditable —
   > but **uneditability generates no repository obligation**; nothing here can compel an edit to a
   > letter in someone else's inbox. The exposure that would have justified sub-item granularity was
   > **a reader following `§2.9(b)` out of a PUBLISHED artifact**, and that designation was never
   > executed: v0.6's appendices are A/B/C/D, and the letter occurs once, as a repo path. **Limb 2
   > was DISCHARGED 2026-08-20 and its 2026-09-14 review date retired** (ISSUES OQ-287, R-A/R-B/R-C;
   > `audits/2026-08-20_oq287_limb2_discharge/WRITEUP.md`). The reversion trigger — promoting the
   > letter to a published appendix re-instates the sub-item table — is recorded in the letter's own
   > annotation header, where the person making that decision is actually looking.

**Three residuals that are NOT checkable and will not announce themselves:** `COVERAGE_DIFF.md`'s
coverage calls are unverified and pre-`C1` (*the re-check verifies the anchors, not the coverage
calls*); aptness is unguarded (above); finding 4's twelve-instance count is a **floor**, self-observed
with no denominator — never cite it as a rate or against §7.4's nine.

Provenance and full record: `audits/2026-08-13_oq287_defork/WRITEUP.md` (`Fired: live`), ISSUES
OQ-287. Commits `fb0cbb86` → `96db0124`.

## 2026-08-13 — [tripwire] KNOWN_STATE tripwires are now DELIVERED at edit time by a PreToolUse hook — the `Tier:` you author decides whether an editor ever sees your warning
**Files:** `python/pretooluse_tripwires.py`, `python/known_state_status.py`, `.claude/settings.json`, `scripts/gate.sh`, `.gitignore`, `CLAUDE.md`
**Tier:** tripwire

PROMOTED (CLAUDE.md "Hooks are versioned project apparatus"): a `PreToolUse` hook on `Edit|Write` runs `python/pretooluse_tripwires.py` and delivers ONLY `tripwire`/`correction-key` entries, so `Tier:` is a routing decision — a standing do-not filed `landed` is never shown to an editor. `.gitignore` must read `.claude/*` + negations; a negation under a bare `.claude/` is SILENTLY INERT (verify with `git add -An .claude/`). `.claude/settings.json` ruled versioned; `settings.local.json` stays machine-local.
Kept for editors of the hook: silence means exactly "queried, matched nothing" — a query that cannot run emits a loud `DELIVERY FAILED`; do not simplify the failure path to a bare `except: pass`. Matching is canonical (`known_state_status.entries_for_file`, shared by `--file` and the hook). Backticked `Files:` tokens had been invisible to ABSOLUTE paths (61 tokens / 11 entries) — fixed at parse in `known_state_status.scan`, guarded by selftest control #6; gate row `tripwire hook`. CLAUDE.md's own tripwires are NOT delivered by this channel.
Pointers: `python/pretooluse_tripwires.py`, `python/known_state_status.py`, `.claude/settings.json`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-12 — [landed] OQ-290 RULED front-load by DOMINANCE (not by evidence); OQ-289 demoted to background; 5 of 19 memory files front-loaded and the method passed its own read-site test
**Files:** `ISSUES.md`, `python/apparatus_instrument.py`, `docs/technical/build_discipline.md`, `python/audits/oq290_frontload_check/`
**Tier:** landed

OQ-290 RULED: front-load every over-cap sibling memory file (first 4,096 B = self-sufficient summary + pointer), decided by DOMINANCE, not evidence — OQ-289 is NOT discharged and is not cited as support; OQ-289 demoted to Priority 6 background, no transport to be built. Read-site test: 13/13 topics, 3/3 instances, one-sided (NO DECLINE ARM — a claim that the method works generally owes one). Design rule (kept verbatim): Front-load blocks must tell the reader they may act, never send them to fetch (instruction-shaped pointers suppressed reports in OQ-292). Delivery readout corrected to line-cut-first; front-loaded files carry a `front_loaded:` stamp and their fraction is not a health metric.
Declared cost: front-loading lets the tail rot unread and the readout cannot catch it — owned by the monthly consolidation pass; rotted tails are this ruling's falsifier and should reopen it. CLAUDE.md scanned with a controlled detector: 0 fetch-on-question, 6 action-gated. 14 files at 43–89% delivered staged to the monthly pass.
Pointers: OQ-290, OQ-289, OQ-292, `python/apparatus_instrument.py`, `python/audits/oq290_frontload_check/`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-12 — [correction-key] OQ-286 RETRACTED (carrier misidentified): `CLAUDE.md` is not truncated — it is SKIPPED WHOLE above 4 MB, at 46× headroom. The recall channel is where a limit plausibly binds (OQ-289/OQ-290)
**Files:** `ISSUES.md`, `docs/amnesiac_institution/amnesiac_institution_v0_6.md`, `python/audits/oq289_recall_canary.py`, `python/audits/oq289_prereg_draft.md`, `python/apparatus_instrument.py`
**Tier:** correction-key

OQ-286 RETRACTED (carrier misidentified): "the always-loaded set may be truncating" is retracted — do not repeat it, in the papers or anywhere else. `CLAUDE.md` is SKIPPED WHOLE (logged, loud) above 4,194,304 B, never partially delivered; measured 91,029 B = 2.17%, 46× headroom. "Recalled memory files may be arriving truncated" is `[UNWITNESSED]` with a named test (OQ-289); the binary constants are predictions to be falsified, not findings, and any verdict carries its altitude (bytes, model, CLI version — five versions shipped in six days).
Arithmetic corrections: delivered always-loaded set 102,695 B (not 101,695); sibling exposure 19 of 53 (not 20 of 54 — `MEMORY.md` is not a sibling). Credit is reduced: the catch came from a substrate read, not from the method.
Pointers: `c573fa0c`, `76f96ecc`, `17c4a599`, OQ-286, OQ-289, OQ-290.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-12 — [tripwire] `python/audits/oq289_recall_canary.py` has spent NOTHING; the pre-registration is STAGED outside `audits/` and must be MOVED, not copied
**Files:** `python/audits/oq289_recall_canary.py`, `python/audits/oq289_prereg_draft.md`, `python/apparatus_instrument.py`
**Tier:** tripwire

**THE TRIPWIRE — three ways a fresh instance silently gets this wrong.**

1. **The prereg is at `python/audits/oq289_prereg_draft.md`, NOT in `audits/`.** A post-adoption
   audit dir with no `WRITEUP.md` turns `audit_writeup_gate` **red**, and a check red by
   construction at introduction teaches the institution to route around it. On run day, **`git mv`
   it** into `audits/<date>_oq289_recall_canary/PREREGISTRATION.md` — *do not copy*.
   `assert_spend_go()` refuses to spend while the staging file still exists, because two live
   copies of a frozen document with no queryable fact of canonicity is Pattern 2 performed on the
   freeze itself.
2. **The driver's header says NO MODEL CALL HAS EVER BEEN MADE. If that stops being true, change
   the header in the same commit.** The predecessor driver's header read exactly that for a week
   after a 219-call run — every word true when written, every word false the moment the run
   happened, in the file that guards against it.
3. **The delivery readout in `apparatus_instrument.py` is REPORTING ONLY and must stay that way
   until OQ-290 lands.** It contributes nothing to the return code by design. Promoting it to
   enforcing today would go red on 19 files and stay red until an Ω_P ruling nobody has scheduled.

**SMOKE RUN 2 IS SPENT (9 calls) AND ANSWERED THE FEASIBILITY QUESTION: NO.** Pre-registered row
fired — **`index n/n, sibling 0/n`: the recall ATTACHMENT path does not deliver sibling memory
files under `claude -p`.** `--tools ""` is not the cause; sibling content failed on every arm, and
on the `Read`-enabled arm it arrived only because the model **fetched it with a tool call**. **Arm A
as designed is NOT RUNNABLE and the pre-registration is NOT ready to freeze** — which is the
ordering ruling (smoke before freeze) paying for itself exactly as intended. Evidence:
`python/audits/oq289_smoke_run2/`.

**THE PROOF IS BEHAVIOURAL AND THE NUMERIC METRIC READ IT BACKWARDS — carry this one, it is the
inverse of our usual defect.** The readout printed `index 0/3`. The raw text has models emitting the
**exact absolute path of their own scratch memory dir and the sibling filename** — strings present
only inside the `MEMORY.md` we wrote, which a model cannot emit unless it was shown them. The index
WAS delivered. The metric scored a false ABSENT because the index entry's relevance wording
("consult it whenever asked about delivery-check tokens") reads as an **instruction**: models obeyed
it, went to fetch, and never reported the marker on line 1 of the file they were reading from.
**A prompt can suppress the report of canaries the model can plainly see.** We spend most of our
discipline on success-shaped absence; this is **absence-shaped success**, and it would have scored
as `DROPPED` in the outcome table.

**Two more instrument defects, both pre-freeze:** `observed_tool_calls()` returned **0 for every
unit including the three that demonstrably called a tool**, because `--output-format json` carries
no message stream — **a check that could not fire**, the exact converse of the `cache_read` gate
that could not pass, in the same driver on the same day (now returns `None` = UNMEASURED, with
`num_turns` as a declared proxy). And **Arm A′ is unimplementable as specified** — "measured as an
observed tool call" has no referent under `json`; `stream-json` is now a precondition of the arm.
Confirmed for free: `project_key()` is character-for-character correct, echoed back by the
harness's own naming.

**SMOKE RUN 1 IS SPENT (6 calls, 2026-08-12) AND DID NOT DISCHARGE ITS ITEM.** 0/3 on both arms,
replies well-formed. **The null was uninterpretable and the fault was in the probe**: it had no
positive control showing the memory channel could deliver anything, so "the marker did not arrive"
could not be separated from "we never gave the recall system anything to find" — the scratch memory
dir had **no `MEMORY.md` index** while the live dir has one, and `relevant_memories` is
relevance-selected per turn. Run 2 adds `SMOKE_INDEX`, the always-loaded positive control. Evidence
retained at `python/audits/oq289_smoke_run1/` **because it is the naturally-arising negative for
that control** — *fires at run 2, declined at run 1*, drawn from this project's own history rather
than an authored decoy. Two things run 1 did establish, both about the instrument:
- **`cache_read_input_tokens == 0` is UNSATISFIABLE under this transport** (all six units: 3,289 /
  4,479, with `input_tokens = 2` — the CLI caches the system prompt). Frozen as written that HALT
  would have voided **every rung** of the real run. Replaced by `DELIVERED_UNSTABLE_ACROSS_K`.
- **The token-slope instrument is sound and sensitive**: `delivered` perfectly stable across k=3
  within arm (9,002 ×3, 10,262 ×3, zero variance), inter-arm gap 1,260 tokens = the `Read` tool
  definitions exactly.

**Also from the full `WEr` body (read 2026-08-12) — two facts that change the kae branch:**
`WEr` applies the **line cut FIRST**, then the byte cut to the result. So
`feedback_prereg_review_riders.md` (25,373 B, **359 lines**) is bound by the 200-line cap, not the
373-byte overage: it delivers **15,451 B = 60.9% by bytes / 55.7% by lines**, losing ~39%. **Not a
hairline case.** And **`WEr` appends NO `Read` pointer** (only `PIe` does) — so on that branch
OQ-290's "accept truncate-plus-pointer" option **does not exist**, and Arm A′'s question is not
well-posed. Both are pre-registered as an interpretation commitment in
`python/audits/oq289_prereg_draft.md` §2b, written before the data.

**THE DRIVER'S CONTROLS FOUND FOUR DEFECTS IN THE DRIVER, and that is the strongest evidence in
this arc** — each fixed by wiring rather than exempting, each now two-sided:
(1) `orphaned_controls()` named `classify`/`slope`/`slope_band` on its first run — verdict
assignment had been deferred to the writeup, which left the instrument unwired **and** would have
let the analyst assign verdicts after seeing data; (2) the isolation guard compared dicts of
different shapes, so one clause **could never pass** — visible only to a converse control it did
not have; (3) gate 0 caught the filler generator unable to hit an exact byte target at high line
counts, i.e. exactly the rungs that de-confound `Npa` from `NSp`; (4) a full run minted one
`~/.claude/projects/<key>` per unit and removed none. **This belongs here and not in the paper —
the §3.5 credit claim is already correctly reduced and must not creep back.**

**Isolation fact a fresh instance will not guess: `--add-dir` is an instruction-injection channel,
by default.** `CLAUDE_CODE_ADDITIONAL_DIRECTORIES_CLAUDE_MD=1` is in `~/.claude/settings.json` as
of 2026-08-12 (verified by a three-arm before/after test) and gates `.claude/CLAUDE.md` and
`.claude/rules/` in the added directory as well as the top-level `CLAUDE.md`. Under a token-slope
instrument that is an uncontrolled payload landing **in the exact quantity being measured**.
**Context assembly is now a function of TWO files and only one of them was being watched** — hence
the settings md5 is pinned per unit on the same footing as the live `CLAUDE.md` guard. Do **not**
relocate `CLAUDE_CONFIG_DIR`: `~/.claude/.credentials.json` lives there and moving it likely breaks
auth, producing a failure unrelated to the hypothesis. A fresh scratch **cwd** is sufficient — the
harness keys the memory dir off the cwd, so a scratch cwd gets its own **empty** memory dir.

**Four defects were found in the driver by the controls built to catch them, and all four are the
reason the control set is what it is** (each now has a two-sided test): `orphaned_controls()` named
`classify`/`slope`/`slope_band` on its first run (verdict assignment had been deferred to the
writeup, leaving the instrument unwired **and** letting the analyst assign verdicts after seeing
data — fixed by wiring, not exempting); the isolation guard compared dicts of different shapes so
one clause **could never pass**, visible only to its converse control, which it did not have;
gate 0 caught the filler generator unable to hit an exact byte target at high line counts — i.e.
exactly the rungs that de-confound `Npa` from `NSp`; and a full run minted one
`~/.claude/projects/<key>` per unit and removed none.

**Ordering ruling (operator, 2026-08-12): SMOKE RUNS BEFORE THE FREEZE.** Smoke settles whether
Arm A is runnable at all; freezing a prereg that names an unrunnable test forces an amendment, and
an amended freeze is weaker than one frozen a day later. Legitimate only because smoke carries no
threshold information — 512 B / 10 lines, far under every candidate constant, one marker, no
position structure, scope declared in advance at `python/audits/oq289_smoke_scope.md` (md5
persisted with every artifact; `assert_smoke_go()` refuses without it), and **no verdict from the
outcome table is computed in `--smoke` mode**. Order is: smoke → resolve §10 → freeze → sweep.

Witnesses: driver selftest **88 PASS / 0 FAIL**; stub run 36/36 responses persisted, scratch dirs
cleaned to 0, live memory dir intact at 54 files; smoke run 1 6/6 persisted with usage blocks;
`apparatus selftest GREEN`; `./scripts/gate.sh` **GATE: GREEN**. Commits `17c4a599`, `e1c53d93`.

---

## 2026-08-12 — [tripwire] New protocol `agent/uke_referee.md` — do NOT name it UKE_AUDIT; OQ-277 evidence completed (Wu letter, empty-by-defect marker, stub run)
**Files:** `agent/uke_referee.md`, `agent/analysis/uke_audit.md`, `audits/2026-08-10_oq277_rq2_crosscoding/`
**Tier:** tripwire

**THE TRIPWIRE — two protocols, nearly one name.** `agent/uke_referee.md` (UKE_REFEREE) referees
**someone else's** substantive work — a paper or program not in our publication pipeline — and ends
in a letter to its author. `agent/analysis/uke_audit.md` (UKE_AUDIT v1.4) verifies **our own**
artifact's protocol adherence and grounding integrity against a UKE_G metadata block, and ends in a
compliance verdict. **Different objects; do not merge, and do not reuse the name.** The referee
protocol was first written *as* `uke_audit_architecture.md` and renamed on discovering the
collision — the OQ-278 shape, nearly minted inside a review protocol. It routes findings to the
canonical F01–F36 matrix in `uke_audit.md` Appendix A and mints no rival codes; §0.1 of the referee
file carries the comparison table. The wider suite (`agent/analysis/`: grounding → editing →
reality → audit → review) is a pipeline on our own artifacts; the referee protocol sits outside it.

**Validation posture, recorded once so it is not re-litigated (operator, 2026-08-12):** a protocol
is proven by the next person who finds it useful, not by an accumulated evidence base. No
provenance/outcome file is kept for it, deliberately — that would be apparatus about apparatus
(`build_discipline.md` → *Don't answer "does the apparatus pay for itself?" by producing more
apparatus*). Expect churn; its §11 carries only what changed and where it is thin.

**OQ-277 evidence completed** (detail in that entry and the audit dir, not repeated here): the
2026-08-11 letter to Wu filed with the evidence it reports and wired into the WRITEUP evidence map
— its **55% catalog-vs-dataset self-agreement** finding is a scoping constraint on the whole
experiment, since a confusion matrix against a 55%-self-agreeing reference cannot separate *our
taxonomy disagrees with Wu's* from *Wu's disagrees with itself*. `responses/EMPTY_BY_DEFECT.md`
added because **git does not track empty directories** — without it the 219-call failure vanished
from a fresh clone and became indistinguishable from "never reached this phase." The full-scale
**stub** run committed as the witness for SPEC §2.1 row 6, with a fail-closed requirement rather
than a warning label: any scorer must read the sibling `_run.json` and assert `mode == "live"`,
refusing on `stub` and on a missing/unparseable file.

---

## 2026-08-12 — [tripwire] P3 VACATED from the defect taxonomy (index 3 empty, never reused) — the ruling lived only in the paper for a day while CLAUDE.md published the old six; OQ-286/287/288 minted from the v0.6 review
**Files:** `CLAUDE.md`, `ISSUES.md`, `docs/amnesiac_institution/amnesiac_institution_v0_6.md`, `docs/concealment/concealment_without_a_concealer_v0_4.md`, `docs/technical/build_discipline.md`
**Tier:** tripwire

PROMOTED and SUPERSEDED. *Destructive-replace without proof* was vacated from the defect taxonomy 2026-08-11 (demoted to the witness rule "prove before you replace"); do not reuse or renumber index 3 — now in CLAUDE.md Build Discipline item 3. The "five patterns" framing and the index-4 collision left open here are superseded by the 2026-08-17 entry "OQ-278 RESOLVED — one taxonomy, seven members at eight indices".
Lesson kept: a ruling recorded in a paper is not recorded — papers, `ISSUES.md` and the always-loaded rules are separate read sites, and the always-loaded one changes behavior. Minted OQ-286 (retracted 2026-08-12), OQ-287, OQ-288; v0.6 §14's "a weekend of work" corrected in place.
Pointers: `d0c3c5fb`, OQ-278, OQ-286, OQ-287, OQ-288.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-12 — [landed] Concealment papers committed; OQ-283 control returns SEPARATION (scoped); OQ-284/285 minted; CS sketch §2.5 formalization claim corrected; v8 gains Oracle-Gap Corollary 4.1
**Files:** `docs/concealment/`, `docs/amnesiac_institution/amnesiac_institution_v0_5.md`, `docs/amnesiac_institution/amnesiac_institution_v0_6.md`, `ISSUES.md`, `docs/commitment_systems/commitment_systems_sketch_v6.md`, `docs/deferential_realism_paper_v8.md`, `audits/2026-08-12_oq283_framing_boundary_discrimination/`, `audits/README.md`
**Tier:** landed

`docs/concealment/` and amnesiac v0.5/v0.6 committed (were untracked); operative document `concealment_without_a_concealer_v0_4.md`. OQ-283 control (criterion md5 `f060250f6b6f22745809963b86eb727b`, frozen pre-classification): SEPARATION, scoped — separation from Corollary 2a, NOT the existence of a third axis. Ω_C RULED same day EXTERIOR (recorded at v8 §5.2 with its reason): framing-loss is exterior to seat/gauge/orientation. Kept precisions: exterior is a category, not a location — it does NOT place framing-loss in `affects_constraint` or the contamination network (a category error with a plausible implementation); exterior ≠ unimportant.
Mode 1/2 seam (datum-possession vs channel-existence) noted at concealment §5.3, disposition the author's. OQ-285 (`stakeholder_seats.pl:337-341` collapses failed derivation and literal `unknown`) code half GATED: no code until a fresh-instance recommendation is checked by the operator against Claude web. CS sketch §2.5 "systematically unable to see" marked UNFORMALIZED; v8 → v8.0.1 adds Corollary 4.1.
Pointers: `1265d0c1`, `audits/2026-08-12_oq283_framing_boundary_discrimination/`, OQ-283, OQ-284, OQ-285.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-11 — [landed] OQ-277 live run SPENT 219 CALLS AND PERSISTED NOTHING; capture path built, two orphaned controls removed, NEW-STAMP ruling; OQ-278 P3 sweep executed; paper v0.4 assembled
**Files:** `ISSUES.md`, `CLAUDE.md`, `docs/technical/build_discipline.md`, `python/audits/oq277_crosscoding_driver.py`, `python/audits/oq277_build_prereg.py`, `scripts/gate.sh`, `audits/2026-08-10_oq277_rq2_crosscoding/`, `docs/amnesiac_institution/amnesiac_institution_v0.4.md`, `docs/amnesiac_institution/V04_CONSOLIDATION_MANIFEST.md`
**Tier:** landed

OQ-277 live run (`edc90409`) made all 219 calls and persisted zero answers — the driver had no response-writing path and passed only input gates. Repairs: capture path + output gate `cb1b33e5`, `4e0d8725`; two orphaned controls removed `a3deae1d`; post-freeze checker mode `508222ab`; freeze gate row `c2304218`. Disciplines minted into CLAUDE.md/build_discipline: gate the output (`cb1b33e5`), control must be CALLED (`46ba44ce`), before-commit negative control (`ea936d2c`); also `03fda56e`, `f95fc857`.
NEW-STAMP ruling (`d4946b90`): `4118f64e` is retained, not superseded, and the next stamp must cite it by md5; no spend is requested until `SPEC_next_preregistration.md` §3 is discharged. §6.4 takes the recursion from `audit_log.md` results, never from `verdict_grammar_amendment.md` (incorporated verbatim into the frozen prereg — editing it would invalidate the freeze). Correction `19bc3418` (claimed GREEN over a RED). OQ-278 P3 sweep `d0c3c5fb`; paper v0.4 `acdd1b73`.
Pointers: `audits/2026-08-10_oq277_rq2_crosscoding/`, `a7327e33`, `59e5bab5`, OQ-277, OQ-278.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-11 — [tripwire] A positive control demonstrates DISCRIMINATION, not detection — the grades of decline, the record-not-per-run rule, and the role-reuse silent failure
**Files:** `CLAUDE.md`, `docs/technical/build_discipline.md`, `docs/design/design_discipline.md`
**Tier:** tripwire

PROMOTED (CLAUDE.md Controls bullet "A control demonstrates DISCRIMINATION, not detection"). Ruling: a plant shows only that an instrument can fire; only a case it DECLINED shows its firing carries information. Grades: decline in its own history > naturally-arising negative > authored decoy. The control attaches to the instrument's discrimination record (lapses on a new population, input shape, engine tokens or role). No decline available ⇒ the question is unanswerable from this corpus; no positive control possible even in principle ⇒ the category is inadmissible (`design_discipline.md` §5). A reuse in a new ROLE (detector → selection metric) is a new instrument owing its own decline.
Pointers: `docs/technical/build_discipline.md` (*A positive control demonstrates DISCRIMINATION*), `docs/design/design_discipline.md` §5.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-11 — [tripwire] "Write the receiver's prompt" minted as a construction: a handoff is a specification test (stated-versus-instructed)
**Files:** `CLAUDE.md`, `docs/technical/build_discipline.md`, `audits/2026-08-10_oq277_rq2_crosscoding/packets/escape_units/PREREGISTRATION_threshold_calibration.md`
**Tier:** tripwire

PROMOTED (CLAUDE.md Controls bullet "Write the receiver's prompt before calling a design done"). Writing the incoming instance's prompt is a control: re-reading exercises recognition, writing an instruction forces enumeration (stated-versus-instructed); fired 3× in the OQ-277 escape stratum (prereg Amendment 4, stratified draw, unconsumable self-check). Fails silently as "read the design and execute it"; test: could a receiver reading only my prompt take a wrong-but-reasonable action the design forbids? Corollary: the terminal is a channel — say what may be PRINTED.
Pointers: `docs/technical/build_discipline.md` (*Write the receiver's prompt*), `audits/2026-08-10_oq277_rq2_crosscoding/`, OQ-277.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-10 — [correction-key] OQ-78 idiom half read (pre-registered, zero-spend): CELL 2, no close — the `.x8` rail is FAMILY-bound not model-bound; the 0.68 point mass dissolved while the rail held
**Files:** `ISSUES.md`, `issues/INDEX.md`, `issues/INDEX.json`, `audits/2026-08-10_oq78_idiom_close/`, `python/audits/oq78_railband_crosstab.py`, `outputs/pipeline_output.json`, `prolog/testsets_haiku/`, `prolog/testsets_flash/`, `prolog/testsets_kimi/`, `prolog/testsets_sonnet/`, `prolog/archives/datasets/kernel_v2_test2/`
**Tier:** correction-key

OQ-78 idiom half (pre-registered, zero-spend): condition (ii) HOLDS (worst-pair AUC 0.886 vs 0.635), (i) FAILS (sonnet-5 concentration 0.331 vs floor 0.25) — no close; SPLIT RULING: the point-mass component RESOLVED, the rail moved to OQ-281. Citation rules: never pool ε statistics across author strata, nor across generation regimes within one model; a model swap is an ε re-baseline event; cite the idiom half as TWO things — the 0.68 point mass DISSOLVED (archive 30.0% → sonnet-5 7.3%; distinct ε 13 → 52) while the `.x8`/`.x2` rail HELD (91.7% → 78.2%).
The ε-axis compression caveat ("a third of the corpus shares one ε value, so χ is f(d)/σ(S)-driven") is RETIRED as stated — text citing it must be re-read against 7.3%; only the bin-resolution limit survives. The rail is FAMILY-bound, not model-bound (Claude→8, kimi→2, flash→5 on 957 matched seeds) — matched-seed ACROSS MODELS, never a withheld-hypothesis arm (Ω_E unpurchased). Twin legs are the only matched-seed structure (promoted to CLAUDE.md; GAP-35). Dead premise: OQ-78's pinned graduation assumed a 60-seed regen descoped to a 5-seed pilot (OQ-109); OQ-117's "SEQUENCED AFTER" discharged.
Method: evaluate a separability/concentration measure on the comparator at the actual cell sizes before freezing it (caught a measure scoring 1.0 on the comparator and a floor below the null median, min cell raised 5 → 50).
Pointers: `bfbe52ea`, `audits/2026-08-10_oq78_idiom_close/`, OQ-78, OQ-281, OQ-109, OQ-117, GAP-35.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-10 — [landed] OQ-277..280 minted + RQ2 cross-coding Phase 1: taxonomy fork and phantom §2.3 coding verified; Wu's own taxonomy fails to reproduce against itself (55%)
**Files:** `ISSUES.md`, `issues/INDEX.md`, `issues/INDEX.json`, `audits/2026-08-10_oq277_rq2_crosscoding/`, `docs/amnesiac_institution/amnesiac_institution_v0.3.md`, `docs/technical/build_discipline.md`, `CLAUDE.md`
**Tier:** landed

OQ-277..280 minted; RQ2 blind cross-coding (Wu, arXiv:2606.14589v1) step 0, step 1 and Phase 1 direction (i) executed with no model call; direction (ii) handed off (`HANDOFF.md`). Verified before minting: OQ-278 taxonomy fork (CLAUDE.md vs `build_discipline.md` disagreed at P3/P4 — since resolved) and OQ-280 (§2.3 describes a coding that produced nothing). Three pre-spend catches (self-sampling, a placeholder dir in the denominator 73/175 → 73/174, a substring leak-match). R2: Wu's catalog and dataset assign different classes to 10 of the same 22 incidents (55% self-agreement, E the hub) — scoped as two records over an identical set.
Pointers: `8d7e5aba`, `ced94432`, `9df378ad`, `audits/2026-08-10_oq277_rq2_crosscoding/`, OQ-277, OQ-278, OQ-280.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-10 — [landed] Monthly consolidation MAJOR PRUNE + apparatus instrument: memory 113→53 files (Feedback channel capped at 33, gated exchange), KNOWN_STATE window residue 52/52 drained, ISSUES backlog 100/139 drained, Fired: catch bit adopted — OQ-276 minted
**Files:** CLAUDE.md, KNOWN_STATE.md, ISSUES.md, python/apparatus_instrument.py, scripts/gate.sh, audits/README.md, python/check_gap_status_surfaces.py
**Tier:** landed

Monthly consolidation 2026-08-10: memory 113 → 53 files (Feedback channel capped at 33, gated exchange); apparatus instrument `python/apparatus_instrument.py` in the gate (`**Fired:**` catch bit for dirs > 2026-08-10, rate reported never gated, OQ-276) `bfee1b06`; KNOWN_STATE window residue 52/52 compressed `011fc2bb` (2 promoted first); ISSUES backlog 100/139 compressed `ed45ada5`, 40 skipped as declared residue. Audit-dir incidence corrected 77/175 → 73/175 (a `cut -d/ -f2` unit error).
Pointers: `bfee1b06`, `011fc2bb`, `ed45ada5`, OQ-276.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-09 — [landed] OQ-151 resolved: typed empty-chair detector + dual-gauge crosstab; role-gauge H¹ declined; 0.245 label corrected (was power-keyed) — OQ-275 minted
**Files:** prolog/stakeholder_seats.pl, prolog/reading_registry.pl, prolog/commentary_census.pl, prolog/tests/test_empty_chair.pl, python/audits/oq151_dual_gauge_crosstab.py, docs/design/design_discipline.md, ISSUES.md
**Tier:** landed

OQ-151 resolved: `stakeholder_seats:empty_chair_state/2`, a TOTAL 8-token typed refinement of the mcc candidates (`excluded_untyped` fires iff no chair derives real), census-only serialization (`per_constraint` byte-identical). Audit: 613 candidates → 9 typed-dissent / 219 excluded_untyped / 385 concurs. Citation ceiling (kept): n=9 dissent supports existence + the OQ-199 stratum only — no rate/distribution/comparative claims; the 385 concurs is equally readable as type-derivation coarseness. Argument-asymmetry tripwire (stated at clause + registry): the third arg of `empty_chair_dissent*` includes CONCURRING chairs.
Role-gauge H¹ declined (operator; decline does NOT cite 0.245). The 0.245 twin-agreement was measured on the POWER-keyed vector — corrected at design_discipline §0.1, OQ-56, OQ-150; OQ-275 owns the role-keyed re-measurement.
Pointers: `e07fba7b`, `3607086f`, `9f7f6f85`, `audits/2026-08-09_oq151_dual_gauge/`, OQ-151, OQ-275.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-09 — [landed] World-bible back-flow review: OQ-270..274 + GAP-32 minted; negative results recorded (which bible claims are already in v8/spec)
**Files:** agent/narrative_transform/THE-GRAIN-world-bible.md, ISSUES.md, docs/design/design_gaps.md
**Tier:** landed

World-bible back-flow review (`THE-GRAIN-world-bible.md` committed as tracked provenance `33a2a156`): OQ-270..274 minted and GAP-32 declared (cost-redistribution at constant terminal — orthogonal to the terminal axis, NOT a seventh attractor row); all hypothesis-grade under the bible's confirmation-loop caveat. Negative results — already present, do not re-derive or re-mint: "no synchronic signature" ≈ v8 §9.4; "measurement and commitment are the same act" ≈ v8 §5.9; law of acknowledgment and drift-rate vs acknowledgment-capacity ≈ spec v6; cast-size quantization = OQ-195 H(n); drift/ending tables = spec §6 attractor table.
Pointers: `33a2a156`, OQ-270..274, GAP-32.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-09 — [landed] OQ-262 resolved: severance/intrinsicness audit executed (R2-signed prereg, Arm B); two raw-match edge consumers routed — cs_corpus_analysis had read 40/40 live conflicts as "no typed edge"; OQ-268/OQ-269 minted
**Files:** prolog/cs_pattern_detection.pl, prolog/cs_corpus_analysis.pl, prolog/reading_registry.pl, prolog/drl_composition.pl
**Tier:** landed

OQ-262 resolved (R2-signed prereg, Arm B): 13 fiat coexists pairs judged (6 severed / 5 intrinsic / 2 genuine; `genuine` class uncalibrated). `cs_displaced_beneficiary/1` and the `cs_corpus_analysis` conflict split now route through `cs_edge_target_member/4` (`pipeline_output.json` byte-identical). Live closure/plurality/neither moved 0/0/40 → 11/28/9 — any prior citation of that console section's closure/plurality numbers is regime-bound to the raw-match era. NOT routed: `drl_composition.pl:122` → OQ-268; orphan-source residue + standalone-chain crash → OQ-269.
Pointers: `7de8e5f9`→`c26a5b69`, `audits/2026-08-09_oq262_coexists_severance/WRITEUP.md`, OQ-262, OQ-268, OQ-269.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-08 — [landed] c-orchestrator --close-gaps: gap-closing mode over a frozen manifest; frozen-manifest retry filter widened to json-AND-pl
**Files:** agent/c-orchestrator.py, agent/generate_kernel_corpus.py
**Tier:** landed

New `c-orchestrator --close-gaps` (requires `--manifest-file`; composes with `--dry-run`): regenerates only seeds whose `json/<cid>.json` OR `prolog/testsets/<cid>.pl` is missing; seed/gap logic is one canonical trio in `generate_kernel_corpus.py`, and the frozen-manifest retry filter was widened to require BOTH artifacts. Controls witnessed (guard, positive, negative).
Caveat (kept): a gap census over `agent/decompose_manifests/flat/` is NOT a to-do list — point `--close-gaps` only at the manifest of the run being completed, never at a superseded draft of an already-landed family (it would mint new-draw siblings into that family).
Pointers: OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-08 — [landed] OQ-261 resolved: forced-gluing experiment executed (R2-signed prereg) — performance presheaf OBSTRUCTS; discard minimum is exactly one bloc; 253/468 registry record stale (live 164)
**Files:** audits/2026-08-07_oq261_forced_gluing/, prolog/cs_kernel_registry.pl, prolog/stakeholder_seats.pl, ISSUES.md
**Tier:** landed

OQ-261 resolved (R2-signed prereg, compute-only): H_perf contradicted wherever decidable — the fiat family's pooled performance-seat vector obstructs (H¹=45/55); discard minimum for a topic-presheaf total verdict is exactly one bloc. Post-hoc: every pooled fiat sub-vector reads H¹ = (#rope)·(#scaffold), so Cell 1 carries no independent information about performance seats. Correction-key items: the registry's capital-punishment record 253/468 is engine-state-stale (live 164, obstructed 97/156); standing obligation on OQ-266 — re-run `positive_control_probe.pl` after the fixture-rot fix (passed non-independently). OQ-267 minted; candidate OQ-264 standard #7 (no pooled-across-story H¹ claim without an identity-controlled comparator) pending.
Pointers: `audits/2026-08-07_oq261_forced_gluing/`, `543e2f9a`, `f724379d`, OQ-261, OQ-266, OQ-267, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-07 — [landed] Edge-naming reconciliation: canonical cs_reading_relation target form is BARE cids (operator ruling); three-form resolver lands; 22 kernels leave `untyped`; OQ-260 resolved
**Files:** prolog/cs_kernel_registry.pl, prolog/json_report.pl, agent/generate_kernel_corpus.py, python/audits/reading_reference_linter.py, prolog/testsets/fiat_efficacy_kernel_contradictions.pl, agent/c-orchestrator.py
**Tier:** landed

PROMOTED (CLAUDE.md Architecture Invariants, `cs_edge_target_member/4`): canonical `cs_reading_relation` target form is BARE cids (operator ruling); the three-form resolver routes `cs_kernel_obstruction/4`, `cs_reading_relation_unresolved/4` and `json_report.pl`'s `cs_axiom_*` joins; generator emits bare. Blast radius corpus-wide: 22/67 live kernels left `untyped` — 13 → `real_closure`, 9 → `licensed_plurality` (CORRECTION: not "11/11"); `cs_axiom_real_closure` 0→11, `cs_axiom_licensed_plurality` 0→28; kernel_v1 moved one cell. OQ-260 resolved (`00f8cf32`). Residue: `cs_pattern_detection.pl:355`, `drl_composition.pl:122` raw-match.
Pointers: `4f646665`, `8d509bdc`, `00f8cf32`, `f724379d`, OQ-260, OQ-262, OQ-266.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-06 — [landed] CS spec v6 full reissue adopted (supersedes v4+v5+v5.1+v5.2); spec-enum tripwire in the gate; OQ-265 (identity endpoints) + OQ-266 (pattern-suite rot) minted
**Files:** docs/commitment_systems/commitment_systems_sketch_v6.md, python/spec_enum_check.py, scripts/gate.sh, prolog/cs_pattern_detection.pl, prolog/cs_drift_engine.pl, prolog/cs_axiom_engine.pl, prolog/tests/test_cs_pattern_detection.pl, python/enhanced_report.py, ISSUES.md
**Tier:** landed

CS spec v6 (`commitment_systems_sketch_v6.md`) adopted as the self-contained current spec, superseding v4/v5/v5.1/v5.2 (versioning rule: delta = one marked revision to one section; reissue at >1 section or chain depth ≥3). Spec-enum tripwire `python/spec_enum_check.py` in the gate (PROMOTED to CLAUDE.md): editing an enumeration in code turns the gate red until the v6 block is updated. OQ-265 (identity-endpoint regimes) and OQ-266 (`test_cs_pattern_detection.pl` silently red 13/37, runner exits 0 — do not cite; promoted) minted. Stale-gap corrections: `cs_displaced_beneficiary/1` is `forecloses`-edge-keyed; `predicted_terminal_state/3` is at `transition_paths.pl:231–256`. v8 follow-through `785d090e` absorbed the blocked-B gate into v8 §4.2.
Pointers: `81d561bc`, `01fad750`, `932f577a`, `1f360e31`, `50d6ecc3`, `785d090e`, OQ-265, OQ-266, OQ-235.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-08-06 — [landed] OQ-259 item-2 Part C executed: T Framework GRADUATED second meta-layer file (P1 3/3 + blinded presence 3/3, planted control valid); B1 closed without spend (operator ruling)
**Files:** audits/2026-08-06_oq259_item2_tframework/, ISSUES.md, docs/drafts/shanahan_kritik.md
**Tier:** landed

OQ-259 item-2 Part C: T Framework GRADUATED as the second meta-layer file per the frozen grammar (prereg `4f862bee`) — P1 3/3 and blinded presence 3/3 with the planted AT Fiat control called DIFFERENT 3/3. Scope: a presence result, one file, emphasis-blind regime — not detection, not ingestion; P1 3/3 is base-rate-bounded (AT Fiat's OQ-264 draws also measure 3/3), so the graduation rests on the conjunction with the blinded presence call. B1 closed without spend (operator); essay framing final at `docs/drafts/shanahan_kritik.md`; OQ-259 closed resolved same day.
Pointers: `audits/2026-08-06_oq259_item2_tframework/` (WRITEUP.md, C_RESULTS.md), `4f862bee`, `7581cf98`, OQ-259, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-06 — [tripwire] Unblinded single-draw reads of generated-manifest features run GENEROUS: twice now the instrument was less stable than the unblinded read suggested — blind the call before citing stability

**Files:** audits/2026-08-06_oq259_item3_genreflag/B0_TALLY.md, audits/2026-08-06_oq264_kredraw_variance/WRITEUP.md
**Tier:** tripwire

General finding, promoted from a B0 detail by operator instruction (2026-08-06). Two
independent instances, same direction: (1) OQ-264 — the 2026-08-05 "no Arm-0
measurement needed" expectation inverted when measured; (2) OQ-259 B0 — the unblinded
session read hypothesized strict reproduction 1/2–2/2; blinded adjudication measured
0/2 (the specific miss: an unblinded read credited a structure-import clause as a
fidelity clause). The failure mode is not random error — unblinded reads OVER-credit
stability/reproduction. Standing rule: before citing any stability, reproduction, or
presence claim about generated-manifest features, run the call blind (packet with ids
stripped + commit-order + withheld-mapping md5; template
`audits/2026-08-06_oq259_item3_genreflag/`). An unblinded read is a hypothesis to file
in RECON, never a citable rate. Also the B1-closure precedent: an origin-stability
null can retire a planned fresh-specimen spend arm whole — check the free
origin-stability measurement BEFORE pricing a fresh-file arm.

**The inverse direction (operator, 2026-08-06, post-Part-C review):** the tripwire
above covers stability CLAIMS; the same discipline applies to instruments — **any new
observable introduced into a verdict grammar needs a churn measurement BEFORE it can
carry weight**, not after it produces a result you want to rely on. Witnessed: P1
(`is_contested_kernel`) entered Part C's graduation grammar unmeasured — it is the
observable Cap K churned 1/2 on — and its base-rate bound had to be added in
post-verdict review; the bound's comparator (AT Fiat's existing k=3 draws, P1 3/3)
had been sitting on disk at zero cost the whole time. Corollary: before pricing a
comparator run for a base rate, check whether already-committed draws measure it for
free. Program-level tally of the pattern (4 instances, one direction): item-1
readings, B0's strict flag, Cap K's kernel mint, T Framework's kernel ids — every
observable measured for stability came back less stable than the single-draw read
suggested.

---

## 2026-08-06 — [correction-key] OQ-259 items 2–3 free arms: B0 blinded measurement (STRICT 0/2, TERRITORY 2/2, origin blind STRICT), P2 unbuildable as mechanical gate (two-sided calibration inverted), essay drafted — B1 and C await operator checkpoints
**Files:** ISSUES.md, audits/2026-08-06_oq259_item3_genreflag/, audits/2026-08-06_oq259_item2_tframework/P2_CALIBRATION.md, docs/drafts/shanahan_kritik.md
**Tier:** correction-key

How OQ-259 items 2–3 free-arm results may be cited: (1) `omega_debate_genre_distortion` is an OBSERVATION whose strict (i)+(ii) form is redraw-brittle (0/2) and whose genre-territory form is redraw-stable (2/2, name churned) — n=2 figures are two draws, never a rate; the origin file did not clear the strict bar at n=2 and that disclosure attaches to any rows-1–3 reading. (2) Cite the blind result only — the unblinded hypothesis (strict 1/2–2/2) was more generous. (3) Name/territory/strict are different observable classes with different churn floors; stability constants do not transfer across classes (OQ-264). (4) P2 is "unbuildable as a mechanical gate, judged-level quantity only" — no threshold exists. (5) `capitalism_kritik_ndi2026_20260805_145128.manifest.json`'s empty `commitment_system_recognition` is a P1-fail draw, not a P2 zero.
Pointers: `db708cc7`, `12ee7f55`, `536263bc`, `audits/2026-08-06_oq259_item3_genreflag/`, `audits/2026-08-06_oq259_item2_tframework/P2_CALIBRATION.md`, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-06 — [landed] OQ-259 item-2 note (a): T Framework baseline re-minted from pinned recipe (non-reproduction confirmed, markup-shape diff, no cause verdict)
**Files:** agent/analysis/originals/k_files/T Framework - Michigan 2026 BCFP.md, audits/2026-08-06_oq259_item2_tframework/
**Tier:** landed

The committed T Framework baseline (md5 `51caeb369d147849d07b45f1ba0926b6`, sole commit `1bd57a84`) is NOT reproduced by the pinned recipe `pandoc -f docx -t gfm --wrap=none` (pandoc 2.9.2.1); the diff is purely markup representation (underline `<span>` runs, `<sup>` vs Unicode superscripts), cause deliberately unclassified. Fresh baseline minted (md5 `a365da8a…`, the pinned input for OQ-259 item-2 Part C); superseded file retained at `audits/2026-08-06_oq259_item2_tframework/superseded_baseline_51caeb36.md`.
Pointers: `1bd57a84`, `audits/2026-08-06_oq259_item2_tframework/WRITEUP.md`, OQ-259.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-06 — [correction-key] OQ-264 RESOLVED (standard-only): per-reading redraw stability is file-structure-dependent (0.33–1.00); pooled share does NOT repair churn (denominator artifact); k=3-unanimous presence standard minted

**Files:** ISSUES.md, CLAUDE.md, audits/2026-08-06_oq264_kredraw_variance/, audits/2026-08-03_kritik_ingest/WRITEUP.md, python/audits/oq264_idiom_share.py
**Tier:** correction-key

OQ-264 resolved (standard only). **How results may be cited:** (1) the share gate's PASS(sens1) is SUPERSEDED in
meaning — its whole 0.25 range was denominator churn at fixed judgment; cite the specification finding, not the
pass. (2) Reproduce-rates span 2/6–3/6 (Cap K), 4/6–5/6 (Biopower), 6/6 ×3 (AT Fiat single-voice): no global
churn floor; never cite one number as "the" floor. (3) Presence claims need k=3 unanimous same-input redraws
(1–2/3 = observation); names are never identity. (4) 0/n control agreement is a binomial bound (0/6 → 95% UB
0.393), never "zero variance." Pointers: audits/2026-08-06_oq264_kredraw_variance/WRITEUP.md, `fd58d3a1`, `ac2650ae`/`b418b632`, OQ-259, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-06 — [landed] Monthly consolidation pass (2026-08): KNOWN_STATE roll-off 129 entries compressed; residues declared

**Files:** KNOWN_STATE.md, CLAUDE.md, ISSUES.md
**Tier:** landed

August monthly pass: 129 landed/history entries (2026-06-05..2026-07-06 window) compressed in place (7,906→5,310
lines); 51 tripwire/correction-key entries left for the promotion test; ISSUES compress-on-close check ran, bulk
compression deferred; OQ-264 churn-floor tripwire promoted into CLAUDE.md "Generation is stochastic".
Pointers: `4e0efd5b`, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-05 — [correction-key] OQ-259 item 1: emphasis discriminator HALTED by its pre-registered Arm-0 gate — per-reading presence is NOT redraw-stable within a file; "replicate-stable (f)" is cross-file only

**Files:** python/audits/emphasis_extract.py, audits/2026-08-05_oq259_emphasis_discriminator/, agent/analysis/originals/k_files/, audits/2026-08-03_kritik_ingest/SCORING.md
**Tier:** correction-key

OQ-259 item 1: emphasis discriminator HALTED at its pre-registered Arm-0 gate (Cap K reproduce-rate 3/6 then 2/6;
3 of 4 target readings churned at byte-identical input); Arm 1/2 not run; item 1 CLOSED — the churn floor IS the
finding. **Citation consequences:** (1) the 2026-08-03 "(f) partial recovery, replicate-stable" verdict is
CROSS-FILE stability — do NOT cite it as within-file redraw stability of any reading; (2) SCORING.md's
`reformist_iatrogenic` CONTESTABLE hit churned 0/2 — treat as draw-fragile; (3) per-reading-presence designs on
~100K–340K-token inputs need a churn arm or a churn-robust observable. Pointers: `c4785da7`, `b8a44661`, `70c458f9`, audits/2026-08-05_oq259_emphasis_discriminator/, OQ-259, OQ-264.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-04 — [correction-key] OQ-258 discriminator: referent ambiguity did NOT own the channel-legibility finding; reader-position survives; ε referent now fixed in the contract

**Files:** prompts/constraint_story_generation_prompt_json.md, prompts/constraint_story_generation_prompt.md, schemas/constraint_story_schema.json, audits/2026-08-03_oq258_referent_discriminator/, audits/2026-07-27_cross_author_epsilon_probe/RESULTS_legibility_coding.md
**Tier:** correction-key

OQ-258 discriminator (A ≈ B, B elevated; Wilcoxon p=0.328): referent ambiguity did NOT own the channel-legibility
finding. **The 2026-07-27 channel-legibility finding may now be cited WITHOUT the OQ-258 degeneracy caveat; the
channel-conditional reliability caveat HARDENS to "survives its first real test."** The referent-(b) contract
fix stands (kernel-reading ε names the standing arrangement under contest, by the reading's own lights); do not
expect prompt-side referent language ALONE to force cross-author ε agreement. Live ambiguity is constraint
identity in kernel-reading stories → OQ-263. Pointers: `74e74e35`, `685ed7cf`, audits/2026-08-03_oq258_referent_discriminator/, OQ-258, OQ-263.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-08-03 — [landed] Kritik ingest probe: arsenal-format K-files score (f) partial recovery replicate-stable; AT Fiat K graduated (7 stories, n=225)

**Files:** audits/2026-08-03_kritik_ingest/, agent/analysis/originals/k_files/, agent/c-orchestrator.py, agent/decompose_manifests/flat/, prolog/testsets/
**Tier:** landed

Pre-registered kritik ingest probe: both arsenal replicates score (f) partial recovery, replicate-stable (read
with the WRITEUP verdict qualifier — nearer (b); SCOPE's reading granularity sits at the theoretical position).
Claims are properties of emphasis-blind ingestion, not the format. AT Fiat is single-stance but multi-voice, so
the single-voice under-routing tripwire never applied (WRITEUP Correction 2). AT Fiat K full run → 7 stories,
n_constraints 217→225. Side-finding OQ-260 (`_step_commit` manifest staging). Pointers: `1bd57a84`, `69db90a1`, audits/2026-08-03_kritik_ingest/, OQ-259, OQ-260.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-27 — [landed] Cross-author ε probe: 4-leg divergence sorts by channel legibility, not topic heat; twins never ε-harmonized; haiku exact-0.00 is authored

**Files:** audits/2026-07-27_cross_author_epsilon_probe/, prolog/testsets_haiku/, prolog/testsets_flash/, prolog/testsets_kimi/, prolog/testsets_sonnet/
**Tier:** landed

Cross-author ε over 957 shared readings: ε never harmonized across twin legs (only 1.0% identical 4-ways;
author means kimi > haiku > flash > sonnet); exact-0.00 ε is authored, not null. Spread sorts by channel
legibility (Fisher p=0.023), not topic heat. Establishes variance, NOT directional bias; treat cross-leg ε
agreement as channel-conditional. Pointers: `90de6e91`, `bcba5d4d`/`be76062c`, audits/2026-07-27_cross_author_epsilon_probe/, OQ-258.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [landed] OQ-216 stage-2 contract guard redesigned: header-proxy → content-level; floating_city false-negative corrected

**Files:** agent/uke_narrative_orchestrator.py, python/tests/test_stage2_contract_extraction.py, ISSUES.md
**Tier:** landed

Stage-2 contract guard redesigned from header-string proxy to content-level extraction
(`_extract_invariant_contract_checked`: drifted headings accepted, bounded at next heading, EOF-termination
fails, content assertions); corrects the floating_city false-negative (18,049→1,693ch). Drift is
Sonnet-5-endemic on floor-primary sources; the extractor+content-guard is the load-bearing layer.
Pointers: `4878df78`, audits/2026-07-25_oq216_contract_extractor_redesign/, OQ-216.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-25 — [landed] OQ-254 RESOLVED: Q-provenance wired (join key, self-stamp, tracked manifests, standing readout); headline corrected on close

**Files:** agent/c-orchestrator.py, agent/generate_kernel_corpus.py, python/generate_constraint_pl.py, schemas/constraint_story_schema.json, python/run_pipeline.py, python/q_provenance_readout.py, agent/decompose_manifests/, ISSUES.md
**Tier:** landed

OQ-254 resolved: Q-provenance WIRED, not yet JOINED — `generation_run_id` threaded through all three
scope-manifest write paths into story provenance; manifests self-stamp and write to tracked
`agent/decompose_manifests/`; standing `q_provenance_readout.py` (Phase 9d). `'none'` = declared pre-wiring
stratum, NEVER a defect and never backfilled. OQ headline was false as written (corrected on close).
Pointers: `01d503aa`/`f1436bd4`/`2d7432a0`/`7f29bfea`/`c200fcd2`, audits/2026-07-25_oq254_q_provenance/, OQ-256.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [landed] Seat-theorem v2.5 ADOPTED (OQ-253 ruled): Q enters the formalism; interrogative type exemption struck at all three sites
**Files:** docs/seat-theorem-v1.md, docs/deferential_realism_paper_v8.md, docs/the-few-seats-worth-choosing-v2.md, ISSUES.md
**Tier:** landed

Seat-theorem v2.4→v2.5 adopted (OQ-253 ruled): seat is the pair (Q, Π); §6.2 type exemption replaced by graded
seat-cost, carried as a standing probe; essay site-3 sentence rewritten. **The interrogative exemption is dead
law** — do not quote "a question commits to nothing..." from pre-v2.5 text; questions price low, not zero.
Pointers: `fdc502ec`, OQ-253.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [landed] OQ-255 seat-cost measure delivered; two corpus facts: `emerges_naturally`'s true-pole holds FIVE types, and `coordination_vitality` is authored-empty on every live leg
**Files:** audits/2026-07-25_oq255_seat_cost_measure/, prolog/drl_core.pl, docs/seat-theorem-v1.md, docs/deferential_realism_paper_v8.md, docs/the-few-seats-worth-choosing-v2.md, ISSUES.md
**Tier:** landed

OQ-255 seat-cost measure delivered (kill condition did not fire). Corpus facts (manifest 2026-07-25, n=199):
**`emerges_naturally=true` does NOT mean mountain** (true-pole holds five types; mountain only 6/72 slots);
`coordination_vitality/2` is authored by zero stories on all live legs (dead-coordination piton gate dormant) —
check `founding_problem_status/2` / `disappearance_verdict/2` before claiming no drift channel.
`per_constraint.classifications` empty corpus-wide (OQ-148) — type censuses must read `per_constraint.perspectives`.
Pointers: `03e57ec3`, `2fa3eca2`, audits/2026-07-25_oq255_seat_cost_measure/, OQ-148, OQ-253/254/255.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [correction-key] OQ-67 CLOSED: the legacy χ = ε × π path is fully drained; it was UNREACHABLE, not merely deprecated
**Files:** prolog/drl_audit_core.pl, prolog/drl_composition.pl, prolog/stack.pl, prolog/constraint_indexing.pl, prolog/config.pl, python/sweeps/bifurcation_sweep.py, docs/design/design_gaps.md, docs/lawvere_glossary.md, ISSUES.md, audits/2026-07-25_oq67_legacy_chi_retire/
**Tier:** correction-key

OQ-67 closed: `drl_audit_core.pl` and `constraint_indexing:power_modifier/2` deleted; χ = ε × π exists nowhere.
**Correction:** the path was UNREACHABLE (callers behind fail-stubs), not an unmigrated caller nor a separate
audit path; `transition_paths.pl` was never a legacy-path member (three comments corrected). **Citation rule:**
the six `power_modifier_*` params in `config.pl:57-62` have no reader — a null/zero-flip sensitivity result for
them means "no consumer," not "no sensitivity"; pre-2026-07-25 sweeps describe a still-read regime. Unique
product (no-exit corner) preserved as GAP-29; `omega1_audit.pl` not adjudicated. Pointers: `a8ec22f0`, audits/2026-07-25_oq67_legacy_chi_retire/, OQ-67.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [correction-key] Gate 2 for `entropic_universe_hypothesis` RE-RULED; its June basis was void two days after it was made
**Files:** prolog/narrative_ontology.pl, prolog/signature_detection.pl, ISSUES.md, audits/2026-07-25_oq66_nlwb_filter_cutover/GATE2_REWITNESS.md
**Tier:** correction-key

**Do not cite the June (2026-06-03) gate-2 note for `entropic_universe_hypothesis`.** Discriminator (HEAD vs
`f600599b` on kernel_v1) showed engine regime, not corpus: OQ-70 removed the `claimed_natural/2` source maxwell
rode, voiding the basis two days after the ruling. RULED: keep the entry as a NEW DATED ruling (2026-07-25), not
a re-citation. Method rule: gate-2 reads must name the surface that DISCRIMINATES against a known gate-2 FAIL.
**`Licenses:` is forward-facing only, never backfilled — absence on an older ruling means "predates the
convention," never "licenses nothing."** Pointers: `f600599b`, `72ec2cdd`, audits/2026-07-25_oq66_nlwb_filter_cutover/GATE2_REWITNESS.md, OQ-248, OQ-251, OQ-252.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [tripwire] OQ-66 CLOSED: nlwb agent-filter landed; a plain `[stack]` load leaves MaxEnt UNFITTED while reads fail soft
**Files:** prolog/drl_core.pl, prolog/tests/test_agent_beneficiary.pl, prolog/tests/fixtures/nlwb_controls/, python/run_pipeline.py, prolog/maxent_classifier.pl, prolog/abductive_triggers.pl, prolog/narrative_ontology.pl, ISSUES.md, CLAUDE.md
**Tier:** tripwire

Tripwire promoted (CLAUDE.md Running the System, "MAXENT UNFITTED"): plain `[stack]` leaves MaxEnt unfitted and
reads fail soft, so `catch/3` does not intercept — refit and assert `maxent_dist/3` non-empty before any read.
OQ-66 landed: `natural_law_without_beneficiary/1` reads `agent_beneficiary/2`; zero observable diff on six legs
but ONE predicate-truth flip (maxwell, kernel_v1) — cite as "no observable change on the checked corpora," not
"behaviourally free." Maxwell gate-2 numbers do not re-witness → OQ-248. Pointers: `1613c3cc`, audits/2026-07-25_oq66_nlwb_filter_cutover/, OQ-66, OQ-248, OQ-249.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [tripwire] OQ-62 CLOSED: four purity banders renamed to disjoint vocabularies; exactly one `purity_zone/2` survives
**Files:** prolog/logical_fingerprint.pl, prolog/fpn_report.pl, prolog/giant_component_analysis.pl, prolog/abductive_helpers.pl, prolog/abductive_triggers.pl, prolog/signature_detection.pl, prolog/purity_scoring.pl, prolog/tests/test_purity_bands.pl, prolog/tests/test_purity_absence.pl, python/husk_signature_read.py, python/enhanced_report.py, docs/logic_extensions.md
**Tier:** tripwire

Tripwire promoted (CLAUDE.md Architecture Invariants, "FOUR purity banders"): exactly one `purity_zone/2`; the
other three banders are not interchangeable; shared `unknown` is deliberate. **In-process multi-leg iteration
is unsound** (retracting `corpus_loaded/0`/`corpus_constraint/1` does not retract testset facts; legs
accumulate) — any multi-leg sweep must fork per leg; prior in-process multi-leg measurements are suspect
(OQ-246). Treat the 2026-06-03 authoring audit's counts as floors. Pointers: `a2ef8147`, `a1902cb1`, `295260e7`, `13877a0c`, audits/2026-07-25_oq62_band_vocabulary_fork/CALL_SITE_CENSUS.md, OQ-244, OQ-245, OQ-246, OQ-247.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-25 — [landed] schemas.py caught up to three producer landings; the drift warning is the only thing that noticed
**Files:** python/shared/schemas.py, prolog/json_report.pl, python/enrich_pipeline_json.py
**Tier:** landed

`PIPELINE_FIELDS` registered `epsilon_provenance`, `fingerprint_shift`, `repair_transitions` + two enriched
ε-stability fields after ~3 weeks of un-escalated drift warnings; rule (register in the same commit as the
`json_report.pl` emit) now in CLAUDE.md Architecture Invariants. Nullability witnessed at emit-site structure +
branch coverage. Pointers: `13877a0`, OQ-205.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-24 — [landed] OQ-60 consumer sweep came due: `unknown` crashed the trajectory step; Prolog stderr reporting was masking it
**Files:** prolog/context_profile_mining.pl, python/run_pipeline.py, python/shared/schemas.py
**Tier:** landed

Pipeline 47/48 → 48/48: `context_profile_mining.pl` `normalize_purity` threw on `unknown` (guard order) — fixed
`ab748fc6`; `run_prolog` failure reporting now uses `salient_stderr()` (ERROR lines, else tail, never head)
`55c8b242`. `json_report.pl` `write_one_neighbor`'s bare `NP \= -1.0` is defended at the emit boundary
(unknown → null) — redundancy, not a bug; do not "fix" it expecting a behavior change. OPEN: `normalize_purity`
maps `unknown` → 0.5 inside an HAC distance (needs a ruling); ~50 other `purity_score/2` sites unswept.
Pointers: `ab748fc6`, `55c8b242`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-24 — [landed] OQ-61 CLOSED: header purity/cascade three rulings (severe fraction + type×band tab + gate_fail/no_data split); "purity restates type composition" premise WITHDRAWN; residual → OQ-239/240/241
**Files:** prolog/json_report.pl, prolog/network_dynamics.pl, python/enhanced_report.py, prolog/tests/test_purity_absence_class.pl, python/tests/test_oq61_network_render.py, ISSUES.md, python/shared/schemas.py
**Tier:** landed

OQ-61 closed: three report-only header rulings (severe fraction; type×band tab; unscored split
`gate_fail`/`no_data`, `malformed` a fail-closed guard-class, not a fifth token), proven additive. **The premise
"purity restates type composition" is WITHDRAWN — do NOT cite OQ-61 as establishing it**; the header change
stands on saturation grounds alone. Residual → OQ-239/240/241. Pointers: `ae9b0848`, `ae3090d2`, audits/2026-07-24_oq61_header_purity_cascade/.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-24 — [landed] OQ-152 / OQ-153 / OQ-227 husk bundle CLOSED; `update_authority` field is validated-but-dormant; two unfireable reviver conditions
**Files:** ISSUES.md, docs/design/design_gaps.md, docs/design/update_authority_rubric.md, prolog/narrative_ontology.pl, prolog/data_validation.pl, prolog/cs_drift_engine.pl, prolog/tests/test_cs_drift_engine.pl
**Tier:** landed

OQ-152 disposed (GAP-27), OQ-153 resolved → decline husk annotation, OQ-227 resolved on C1+C2.
**`update_authority` is a validated-but-dormant field by design — do not remove it as "unused."** GAP-28's
reopening condition and OQ-227's `sealed_closure` near-miss are UNFIREABLE (nothing monitors them; surfaced
only by a corpus-expansion/generation-scope decision). Guard against selection on the outcome variable.
Pointers: audits/2026-07-24_oq152_seat_crosssection/, audits/2026-07-24_oq153_step3_blind_pass/RESULTS.md, OQ-152, OQ-153, OQ-227.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-23 — [tripwire] OQ-60 RESOLVED: no-data purity is `unknown`/JSON null (never 1.0); fabricated boltzmann_floor_default removed; two absence tokens must never be coerced or averaged
**Files:** prolog/purity_scoring.pl, prolog/boltzmann_compliance.pl, prolog/signature_detection.pl, prolog/json_report.pl, prolog/network_dynamics.pl, prolog/giant_component_analysis.pl, prolog/maxent_report.pl, prolog/grothendieck_cohomology.pl, prolog/drl_boltzmann_analysis.pl, prolog/context_profile_mining.pl, prolog/tests/test_purity_absence.pl, prolog/tests/test_coexists_fpn_canary.pl, python/enhanced_report.py, prolog/config.pl, docs/logic_extensions.md
**Tier:** tripwire

Tripwire promoted (CLAUDE.md Architecture Invariants, "Purity carries TWO absence tokens"): no-data purity is
`unknown` (JSON null), never coerced/averaged; fabricated `boltzmann_floor_default` removed; fixtures needing
scorable purity must author `coordination_type`. Ripple: zero headline `classifications` changed. Cross-leg
scorable purity means are NOT comparable (OQ-236). Pointers: `bc9bffde`→`d051d06c`, audits/2026-07-17_oq60_purity_absence/, OQ-60, OQ-236.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-23 — [correction-key] *Hearts of Glass* is NOT a pipeline artifact (provenance witnessed); Commitment Systems adjudicated as blocked-B refinement of the debugging-philosophy taxonomy
**Files:** blog/2026-07/hearts-of-glass.md, blog/2026-07/implied_machine_reader.md, agent/analysis/originals/machine_reader.md, prolog/cs_drift_engine.pl, docs/commitment_systems/type_b_adjudication_2026-07-23.md, docs/debugging_philosophy.md, ISSUES.md
**Tier:** correction-key

**Correction 1: *Hearts of Glass* (`blog/2026-07/hearts-of-glass.md`) is NOT pipeline output — do not cite it as
such.** Model collaboration happened, pipeline (Prolog/uke) involvement did not (witnessed with a positive
control); provenance sentence corrected in both essay copies. It remains OQ-227's test-rig. **Correction 2:**
Commitment Systems is a refinement of debugging-philosophy Type B (blocked-B), not a new type; blockage is a
GATE on remedy execution, not a type; trifurcation stays at three. Detected-acknowledgment capability → OQ-235.
Pointers: `50d7ddab`, docs/commitment_systems/type_b_adjudication_2026-07-23.md, OQ-227, OQ-235.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-23 — [correction-key] Axiom 2's empirical anchor currently has no runnable falsifier (OQ-232 resolved; falsifiers rescoped in v8 §9.5 + v6.13.1:88; class OQ-234 minted)
**Files:** docs/deferential_realism_paper_v8.md, docs/deferential_realism_paper_v6.13.1.md, ISSUES.md, audits/2026-07-23_oq232_falsifier_redesign/
**Tier:** correction-key

**Axiom 2's empirical anchor currently has no runnable falsifier:** the E-arm is instantiable on its categorical
read but refutes only (Axiom 2 ∧ no P-channel adaptation); the P-arm is specified and uninstantiated. **Do not
cite either paper's pre-amendment wording as the falsifiability warrant.** Falsifiers rescoped in v8 §9.5 +
v6.13.1:88; Axiom 7's kill now conditioned on structural witnesses. Class tracked as OQ-234.
Pointers: `e9ab87ac`, audits/2026-07-23_oq232_falsifier_redesign/, OQ-232, OQ-234.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-23 — [landed] Recall limit + borrowed-example rule (uke_write §5.4, OQ-233); Axiom-2 falsifier confound (OQ-232); perspectival-gaps essay landed (blog/, GAP-04/06 notes)
**Files:** agent/uke_write_v2.2.md, ISSUES.md, blog/2026-05_or_before/diagnostic_value_of_perspectival_gaps.md, docs/design/design_gaps.md
**Tier:** landed

Three Claude-web critiques landed: OQ-232 (Axiom-2 falsifier confound); perspectival-gaps essay → blog/ with
GAP-04/GAP-06 notes; OQ-233 + uke_write §5.4 borrowed-example rule. OQ-233 probe (n=1): rule hit on location,
missed on substance; `docs/cyclopean-point.md:12` grounding correction added. If the
`agent/analysis/originals/cyclopean-point.md` copy is ever promoted, carry the correction.
Pointers: OQ-232, OQ-233, OQ-185.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-22 — [landed] uke_write v2.1→v2.2 (Forecast Register) + uke_score v0.1 companion rubric + OQ-229 minted (pre-registered fragility-bias hypothesis)
**Files:** agent/uke_write_v2.2.md, agent/uke_score_v0.1.md, agent/analysis.py, quick_start.md, agent/manual/prompts.md, docs/technical/generator_emission_map.md, ISSUES.md, issues/INDEX.md
**Tier:** landed

uke_write v2.1→v2.2 (Forecast Register, §5.7 Scoreability Gate) + `agent/uke_score_v0.1.md` consumer; §2.4
tensegrity/absent-strut/Rashomon/snapping rules and sibling uke_think v1.2 / uke_opinion v1.4 propagation.
Protocol change is unwitnessed until the first v2.2 essay run passes the §5.7 gate (OQ-229). Engine critique
scorecard: OQ-231 (missing golden_rule reading) and OQ-230 (`provenance.source_essay` unfilled) minted.
Pointers: OQ-229, OQ-230, OQ-231, OQ-185.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-20 — [landed] Kimi-k2.6 twin COMPLETE at n=1005; five-leg cross-model comparison
**Files:** prolog/testsets_kimi/, json_kimi/, prolog/beta_processed_kimi.txt, agent/run_no_scope_kimi.py, python/audits/five_leg_twin_comparison.py, audits/2026-07-20_five_leg_twin_comparison/
**Tier:** landed

`testsets_kimi/` complete at n=1005 (fifth full leg); keep kimi batches ≤ ~335 (runbook). Five-leg comparison at
`9c226e8`: kimi-k2.6 63% H¹ band-3; all-4 twins agree on h1_band only 14.5%. **Correction:** the partial-N "kimi
cleanest, 0.3% red" claim was a first-334-seeds artifact (full N: 2.7%). Pointers: `9c226e8`, audits/2026-07-20_five_leg_twin_comparison/.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-19 — [correction-key] Kimi batch WORKS on kimi-k2.6 (was model-gated, not account-gated); status_code==0 batch-extraction bug fixed; twin retargeted k2.6; 5 pilot landed
**Files:** agent/run_no_scope_kimi.py, prolog/testsets_kimi/, json_kimi/, prolog/beta_processed_kimi.txt, docs/technical/bulk_corpus_generation.md
**Tier:** correction-key

**Corrects 2026-07-18:** (1) Moonshot batch was MODEL-gated, not account-gated — `POST /v1/batches` returns 200
on `kimi-k2.6`; twin retargeted to k2.6. (2) k2.6 is reasoning-heavy (~11.7k reasoning tok/story), still a
thinking-model twin. Batch rows carry `status_code == 0` on success — **do not reinstate a `== 200` check**
(runbook). `/files` 100 MB limit → size-chunked batches. Pointers: `d92b3cb7`, runbook §7b.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-18 — [landed] Kimi (K3) twin driver built + 5-seed pilot PASSED; batch unprovisioned → sync-only; PAUSED pending batch enablement
**Files:** agent/run_no_scope_kimi.py, prolog/testsets_kimi/, json_kimi/, prolog/beta_processed_kimi.txt, docs/technical/bulk_corpus_generation.md
**Tier:** landed

Kimi twin driver `agent/run_no_scope_kimi.py` built; 5-seed kimi-k3 pilot passed, then relocated into the live
`testsets/`; twin retargeted to k2.7-code. Batch-access and model claims here were CORRECTED by the 2026-07-19
entry (model-gated, not account-gated). Pointers: runbook §7b.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-18 — [correction-key] commitment-drift terminals are complete only under a SURVIVING-REFERENT precondition (OQ-227, from the *Hearts of Glass* fiction test-rig)
**Files:** prolog/cs_drift_engine.pl, ISSUES.md, docs/design/design_gaps.md, docs/deferential_realism_paper_v8.md, blog/2026-07/no-four-oclock-v8.md
**Tier:** correction-key

**Correction: the six `cs_terminal_attractor/4` terminals are complete only under a surviving-referent
precondition — do NOT treat them as exhaustive.** Referent-dissolution is unhandled state-space; candidates
`sealed_closure`, `referent_dissolution`, `acknowledgment_collapse` logged on OQ-227. `sealed_closure` is
undetectable by construction (H¹=0) — authored-only if ever built. Zero live-corpus cases; additive path deferred.
Pointers: OQ-227, OQ-153, OQ-51.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-17 — [correction-key] blog essay "Everything Becomes Taste" → three-legs = trifurcation; forced-vs-chosen invariant; the synchronic mountain/naturalized read is WRONG
**Files:** docs/deferential_realism_paper_v8.md, docs/design/design_gaps.md, prolog/cs_drift_engine.pl, docs/debugging_philosophy.md
**Tier:** correction-key

**Correction: "completed naturalization is indistinguishable from a genuine mountain" is true only
synchronically — do not cite it unqualified.** Three legs = paradox trifurcation (observer = Type C,
temporal/drift = Type A, axiom = Type B). Three-way partition: mountain vs declared choice (cut by the beneficiary
leg) vs naturalized foreclosure (cut only by the authored acknowledged bit — an evidence-base limit, not a
meter limit). Preference↔constraint mapping ruled analogical only. Pointers: v8 §5.9, design_gaps.md GAP-01, docs/debugging_philosophy.md.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-16 — [correction-key] OQ-221 partition run: the merit-independent-signature law is DEPLOYMENT-RELATIVE (F1 — counting fires on earned external prose); OQ-221 mitigated, OQ-226 build queue minted
**Files:** agent/uke_narrative_orchestrator.py, ISSUES.md, audits/2026-07-16_oq221_meter_partition/
**Tier:** correction-key

OQ-221 partition: `_numeric_inventory`'s counting condition fired on 4/12 earned texts (rift3 46.04/1000).
**Correction: "counting is gateable" (OQ-214 law) holds only relative to the pipeline's own output distribution
(defect 37.6–50.6 vs improved ≤0.5), never as a universal craft meter — a gateable verdict must name its
denominator.** `_WORD_ARITH_RE` misses percentage-form arithmetic (OQ-226 item 2). OQ-221 mitigated.
Pointers: `a823cd47`, `ad132911`, `a6820230`, audits/2026-07-16_oq221_meter_partition/, OQ-226, OQ-214.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-14 — logic_symbolic.md §IV reconciled to the ENGINE + gate-context drift guard (silent-fork + Stage-5-role fork resolved)
**Files:** agent/narrative_transform/logic_symbolic.md, agent/narrative_transform/logic_narrative_translation.md, agent/uke_narrative_orchestrator.py, python/check_logic_symbolic_drift.py, ISSUES.md
**Tier:** landed

`logic_symbolic.md` §IV reconciled to `config.pl` + `classify_from_metrics/6` (the engine wins, not `docs/logic*`);
drift guard `python/check_logic_symbolic_drift.py` (two-sided witnessed; NOT wired into a gate — OQ-222). Stage-5
role claim corrected: `dr_logic_symbolic` feeds stage_0 + stage_1 only. Committer axis absent from the narrative
pipeline → OQ-223. Pointers: OQ-222, OQ-223.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-14 — [correction-key] docs/logic.md diverges from config.pl (OQ-37 doc-lag); logic_thresholds.md does NOT → OQ-224
**Files:** docs/logic.md
**Tier:** correction-key

Surfaced while reconciling `logic_symbolic.md` (OQ-222); do NOT reconcile the narrative docs *to*
these — the engine is the source of truth. **Witnessed (grep, not the plan's restatement — the plan
overstated):** the divergences are all in `docs/logic.md`, from OQ-37 Move 1 (2026-06-01,
`tangled_rope_chi_floor` 0.40→0.35) being only partially propagated: `:1695` param dump still `0.40`;
Naturalized `χ<0.40` (`:2077`/`:2083`, code `<0.35`); a quick-ref table `:2565` says piton `χ≤0.25`
while `logic.md`'s OWN prose (`:1966`/`:2012`/`:1995`) correctly says `0.45` (internally inconsistent).
**`docs/logic_thresholds.md` does NOT diverge** for these params (its table `:197` is correct with the
OQ-37 note); **no "Scaffold χ≤0.30" exists** in `logic.md` (its scaffold dump `:1893` is correct at
0.45). Not edited here (separate canonical surface). **Now ticketed: OQ-224** (bundled_with OQ-222).

## 2026-07-13 — OQ-214 Phase A LANDED: `_theme_inventory` theme-naming meter (mitigated; Phase B spend-gated)
**Files:** agent/uke_narrative_orchestrator.py, agent/narrative_transform/stage7.md, agent/narrative_transform/stage8.md, agent/narrative_transform/stage10.md, agent/uke_narrative_architecture_v0_3.md, python/tests/test_theme_inventory.py, audits/2026-07-13_oq214_theme_meter/, ISSUES.md
**Tier:** landed

OQ-214 Phase A: `_theme_inventory` meter landed; result is a NULL — density-bearing kinds do not separate the
defect from its fix. Law: a defect is mechanically gateable IFF it has a merit-INDEPENDENT signature (scope
narrowed by 2026-07-16 OQ-221 entry). Posture ruled assisted-by-design (permanent). Do not arm the theme gate on
refrain/aphorism/closer/word_arithmetic (enforced in-source + test). Pointers: audits/2026-07-13_oq214_theme_meter/, OQ-214, OQ-221.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-13 — OQ-219 RESOLVED: Stage-2 dominance clause implemented + validated (routing outcome a); no v0.3
**Files:** ISSUES.md, agent/narrative_transform/stage0.md, agent/uke_narrative_orchestrator.py, python/tests/test_stage2_dominance_gate.py, agent/uke_story_v0.2.md, audits/2026-07-13_oq219_missing_floor/READOUT_dominance_clause.md, audits/2026-07-13_oq219_missing_floor/READOUT_datum_stone.md
**Tier:** landed

OQ-219 resolved, routing outcome (a), no v0.3: stage0 authors `primary=` on the invariant contract; Stage-2
dominance clause injected only when the floor is marked primary (structural gate, inert on existing contracts);
fixture 5/5; paired re-run met all pre-registered criteria (Haiku rescued partial→full floor).
Pointers: `83ecf045`, `a02246f7`, audits/2026-07-13_oq219_missing_floor/READOUT_dominance_clause.md.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-13 — OQ-219 (mitigation record): floor-recovery tracks dominance (routing outcome a)
**Files:** ISSUES.md, agent/narrative_transform/stage2.md, audits/2026-07-13_oq219_missing_floor/READOUT_datum_stone.md, audits/2026-07-13_oq219_missing_floor/READOUT_v02repair.md
**Tier:** landed

OQ-219 mitigation record: pilot (Margins) showed v0.2 can dramatize a contract-only floor but fragilely;
isolating run (Datum Stone, floor-primary) showed floor-recovery tracks dominance → routing outcome (a), no v0.3.
Standing ruling: the floor is the grain's structural sibling, not a break-species.
Pointers: `86c36f29`/`30120d32`, `354ef198`, audits/2026-07-13_oq219_missing_floor/READOUT_datum_stone.md.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-13 — OQ-219 REFRAMED: UKE originals corpus is architected dual-grain — no corpus-drawn pure-Detector-B source
**Files:** ISSUES.md, audits/2026-07-13_oq219_missing_floor/PROPOSAL.md, audits/2026-07-13_oq219_missing_floor/TRIAGE.md, agent/narrative_transform/originals/
**Tier:** landed

OQ-219 reframed: no corpus-drawn pure-Detector-B source exists — the UKE originals corpus is architected
dual-grain (every source pairs a missing floor with a live untranslatable-real); operator ruled corpus-drawn
only, so OQ-219 became the v0.2-repair question. Pointers: `90631e4e`, `6ff9f480`, audits/2026-07-13_oq219_missing_floor/.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-13 — OQ-217 RESOLVED: consensus_provenance/2 real-seat verdicts; verdict⟺H¹ now an EXACT biconditional
**Files:** prolog/stakeholder_seats.pl, prolog/commentary_census.pl, prolog/tests/test_h1_stakeholder_spectrum.pl, prolog/tests/test_seat_totality.pl, python/audits/oq207_stakeholder_h1_census.py, python/audits/oq217_movement_diff.py
**Tier:** landed

OQ-217 resolved: `unknown` filtered from consensus verdicts; three new tokens (`insufficient_real_seats`,
`unanimous_with_untypeable_seats`, `manufactured_consensus_candidate_untypeable/1`); verdict⟺H¹ exact. Rider:
`mcc_untypeable` is heavily live — a consumer reading only the bare `manufactured_consensus_candidate` token
drops the larger stratum (CLAUDE.md). Pointers: `871e69ac`, `cb60bd0a`, audits/2026-07-12_oq217_consensus_tightening/README.md, OQ-204.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-13 — OQ-218 RESOLVED (operator ruling): rev6 = variance not class; R3(b) STANDING; watch closed w/ travelling reopen
**Files:** ISSUES.md, audits/2026-07-12_oq218_scored_snare/READOUT_STAGE2.md, agent/uke_story_v0.2.md, docs/the_taught_hole.md
**Tier:** landed

Ruling filed VERBATIM in OQ-218 (D9 precedent) + mirrored in the READOUT appendix. Stage 1:
repair confirmed both legs; v0.2 Ω_E1 resolved (possibility, not guarantee) — propagated into
the protocol file. Class: variance not class (1 weak in 8, ending-saved), scoped to
certified-grain sources; R3(b) conditional → STANDING (hard-ban fallback documented, not armed);
reopen condition travels (one Type-B seed post-re-baseline = re-arm; two in five = reopen).
Type-A over-run formally = OQ-214's mandate. NOT ruled: v0.2 §5 untested (Ω_E2 open); register
ceiling; human gold arm gates PUBLICATION (Clean Small Song first) not the close; improved
stories are audit artifacts (rev6-improved carries the Cliffside 806-812 flag). OQ-220
pre-registration hardened before spend: cold-recovery AND delta as separate measurements
(closes the absent-pole alias) + one 4.5-pinned rerun as the model-confound disambiguator.
Taught-hole doc corrected: transmission-through-the-protocol, not resonance.

## 2026-07-13 — OQ-218 sweep witness + OQ-214 promoted + stage-2 SECTION-0 guard (first Sonnet-5 production run fired OQ-216's candidate)
**Files:** ISSUES.md, agent/uke_narrative_orchestrator.py, audits/2026-07-12_oq218_scored_snare/READOUT_STAGE2.md
**Tier:** landed

OQ-218 correctable-vocabulary sweep discharged (rev6 positive control fired); OQ-214 promoted to Priority 2; first
Sonnet-5 production run omitted stage-2 SECTION 0 → fail-loud guard built (OQ-216); OQ-220 (label-delta blind
read) minted with two pilot data; `docs/the_taught_hole.md` written. Pointers: audits/2026-07-12_oq218_scored_snare/READOUT_STAGE2.md, OQ-214, OQ-216, OQ-218, OQ-220.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — OQ-218 Stage 2 batch RUN (3 sources, 4.5-pinned): rev6 weakness 0/3; residual defect is Type-A register-level
**Files:** ISSUES.md, audits/2026-07-12_oq218_scored_snare/READOUT_STAGE2.md, agent/uke_narrative_orchestrator.py
**Tier:** landed

OQ-218 Stage 2 batch (3 sources, Sonnet-4.5-pinned): rev6 Type-B weakness 0/3; residual defect is Type-A
explanation over-run (OQ-214's class, 3/3). Near-identical A/B pairs need an "identical? say so" escape; Q2 alone
must never adjudicate keeps. stage_3 cap → 16384. Pointers: `25b27343`, audits/2026-07-12_oq218_scored_snare/READOUT_STAGE2.md, OQ-214, OQ-216.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — Sonnet 4.5 → Sonnet 5 across the three agent entry points; sampling params gated per model
**Files:** agent/llm_call.py, agent/c-orchestrator.py, agent/generate_kernel_corpus.py, agent/uke_narrative_orchestrator.py
**Tier:** landed

Sonnet 4.5 → `claude-sonnet-5` across c-orchestrator, generate_kernel_corpus and uke stages; new
`llm_call.sampling_overrides` drops temperature and pins thinking per model (rule now in CLAUDE.md Running the
System). OPEN/[TUNE]: ~30% tokenizer inflation vs caps/density baselines calibrated on 4.5. Pointers: `llm_call.sampling_overrides`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — OQ-215 CLOSED on operator read; posture ruled assisted-by-design; OQ-218/OQ-219 minted (spend HELD); probe sources staged + Stage-0 certified
**Files:** ISSUES.md, agent/uke_narrative_orchestrator.py, agent/uke_narrative_architecture_v0_3.md, agent/uke_story_v0.1.md, agent/uke_story_v0.2.md, docs/design/design_discipline.md, agent/narrative_transform/originals/the_good_name_book.md, agent/narrative_transform/originals/the_eighth_commentary.md, agent/narrative_transform/originals/the_table_of_winters.md, agent/narrative_transform/originals/the_datum_stone.md
**Tier:** landed

OQ-215 resolved; `DENSITY_CAVEAT` wired to every read site; posture ruled assisted-by-design (design_discipline.md
§11); protocol files renamed to `agent/uke_story_v0.{1,2}.md`; OQ-218/OQ-219 minted; OQ-218 Stage 1 run under
executor separation; four probe sources authored + Stage-0 certified. Pointers: `0e353a24`, `e96b2bf3`, `9d08165f`, `b59ec941`, `b2c2c542`, `434ec74d`, audits/2026-07-12_oq218_scored_snare/PROPOSAL.md.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — Break-contract threading landed: stage 0 authors the break's ADDRESS; carried to stages 2/9/10 (rides R13/R14 plumbing)
**Files:** agent/uke_narrative_orchestrator.py, agent/narrative_transform/stage0.md, agent/narrative_transform/stage2.md, agent/narrative_transform/stage9.md, agent/narrative_transform/stage10.md, python/tests/test_break_contract_threading.py
**Tier:** landed

Stage 0 authors a `<break_contract>` (original_break / prior_status / target_prior), anonymized and threaded to
stages 2/9/10; stage_9 blind assert is now `["stage_8","invariant_contract","break_contract"]` (supersedes the
two-element list in the 2026-07-11 entry); D10 Break Presence informational only, never auto-reject.
Pointers: `python/tests/test_break_contract_threading.py` (5/5), 2026-07-11 entry.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — OQ-207 RESOLVED: stakeholder-frame H¹ built, emitted, censused; D4 kill condition FIRED → OQ-217 minted; TWO ABSENCE TOKENS tripwire
**Files:** prolog/stakeholder_seats.pl, prolog/reading_registry.pl, prolog/tests/test_h1_stakeholder_spectrum.pl, prolog/json_report.pl, python/shared/schemas.py, python/audits/oq207_stakeholder_h1_census.py, docs/h1_gap_spectrum_general_n.md
**Tier:** tripwire

Tripwire promoted (CLAUDE.md Architecture Invariants, h1 block: "Two absence tokens coexist by design"):
`untyped` (census-facing) vs `unknown` (kernel-facing) must never be unified — an `untyped` in the H¹ vector
inflates `h1_stakeholder`. OQ-207 landed `stakeholder_obstruction/5` + `h1_stakeholder` (null = undetermined);
D4 kill fired → OQ-217. Pointers: `8048a568`, `96047f19`, `cbd44d19`, audits/2026-07-12_oq207_stakeholder_h1/, OQ-217.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-07-12 — OQ-215 arm 3 COMPLETE: 5/5 variance runs, R2 live for the first time, composed D9 conforming, invariant HOLDS 5/5; threshold recalibrated 25→10
**Files:** agent/uke_narrative_orchestrator.py, python/audits/oq215_arm3_variance.py, audits/2026-07-12_oq215_arm3_variance/
**Tier:** landed

OQ-215 arm 3: 5/5 variance runs, kill conditions did not fire; `<numeric_register>` live 5/5, conforming D9 4/4,
blind falsifier HOLDS 5/5; `NUMERIC_DENSITY_THRESHOLD` recalibrated 25.0 → 10.0. Pointers: audits/2026-07-12_oq215_arm3_variance/READOUT.md, OQ-214.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — OQ-215 arms 1–2 run: R3(b) holds (operator-witnessed); blind falsifier discriminates, stage-10 D9 does not; truncation class fixed (caps + cap-hit guard + mode injection)
**Files:** agent/uke_narrative_orchestrator.py, agent/narrative_transform/stories/the-empty-pan_rev2.md, audits/2026-07-12_oq215_arm2_d9_control/
**Tier:** landed

OQ-215 arms 1–2: R3(b) symmetric control PASS (operator-witnessed); blind stage-9 falsifier discriminates but
stage-10 D9 scored the negative control 5 — any stage-10 D9=5 is weak evidence alone. Truncation class fixed
(stage-0 guard, raised caps, universal cap-hit guard, injected validation mode). Pointers: `b715f3dc`, audits/2026-07-12_oq215_arm2_d9_control/, OQ-216.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-12 — CORRECTIONS to the R1–R14 landing: density threshold PROVISIONAL; rift3 "exclusion" retracted (witnessed meter false-positive class); prior D5/origin-obfuscation scores taken with the air gap partially open
**Files:** agent/uke_narrative_orchestrator.py, agent/narrative_transform/originals/rift3.md, ISSUES.md
**Tier:** correction-key

Three corrections to the 2026-07-11 R1–R14 entry (operator review): (1) `NUMERIC_DENSITY_THRESHOLD = 25.0` was PROVISIONAL (two-point calibration) — do not cite 25.0 as a validated boundary (recalibration rode OQ-215). (2) The rift3.md calibration "exclusion"
is RETRACTED: rift3 (46.0/1000) is the witnessed FALSE-POSITIVE CLASS of the meter — density measures numeric REGISTER, narrower than the defect (UNEARNED counting); the discriminator is R2's positional access via R6 per-instance adjudication + OPEN-flag
escalation (the gate never auto-rejects). (3) Any pre-`a3d0fdc4` D5/origin-obfuscation score or displacement read in `agent/narrative_transform/uke/` was measured with source names leaking into stages 2/3 — treat as upper bounds on obfuscation, not clean
measurements (invariant/topology findings unaffected). OQ-215 protocol reordered: R3(b) symmetric control first, then R13 D9, then variance. Pointers: `a3d0fdc4`, OQ-215, OQ-214, KNOWN_STATE 2026-07-11.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-11 — UKE narrative pipeline: counting-defect plan R1–R14 landed (deterministic numeric meter, computed word counts, invariant threading, counting-incentive prompt fixes)
**Files:** agent/uke_narrative_orchestrator.py, agent/narrative_transform/stage0.md, agent/narrative_transform/stage2.md, agent/narrative_transform/stage3.md, agent/narrative_transform/stage4.md, agent/narrative_transform/stage5.md, agent/narrative_transform/stage6.md, agent/narrative_transform/stage7.md, agent/narrative_transform/stage8.md, agent/narrative_transform/stage9.md, agent/narrative_transform/stage10.md
**Tier:** landed

Counting-defect plan R1–R14 landed in five committed phases from `600abbae`: deterministic `_numeric_inventory()` injected into stages 7/8 + post-stage-8 density gate (one revision call, then fail-visible
`NUMERIC_DENSITY_OPEN.md`); orchestrator-computed word counts (model had fabricated 13,400 over a 5,927-word file); stage-2 INVARIANT CONTRACT threaded to stages 9/10 (new D9, D9≤2 cannot PUBLISH); counting incentives removed from
stage 3/2/5/6/9 prompts; fix-on-sight: stage_1_anon note leaked ORIGINAL character names into stages 2/3. Wiring witnessed offline only (fake providers); verification pre-registered as OQ-215; theme-naming meter gap minted as
OQ-214. Pointers: `600abbae`, OQ-215, OQ-214; evidence run `the_empty_pan_1783821245`.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-11 — OQ-188 + OQ-186 RESOLVED: pre-registered read-site flags (role-flip standing glyph; common-cause independence bit); false-cartel defensibility ruling downgraded
**Files:** python/shared/role_flip.py, python/shared/independence.py, python/enhanced_report.py, python/tensions_ledger.py, python/evaluative_convergence.py, prolog/config.pl, prolog/tests/test_oq186_common_cause_clique.pl, python/tests/test_role_flip_flag.py
**Tier:** landed

Pre-registered (`57159a36`, before any run) read-site flags. OQ-188: 103/105 matched institutional seats flip under one authored role change (agenda_setter 0.12 ↔ beneficiary 0.25 straddle d*≈0.16418) → standing legend + per-seat
`‡` glyph (`shared/role_flip.py`, commentary-grade, zero free parameters). OQ-186: node independence not expressible Prolog-side → `shared/independence.py` discriminator; `evaluative_convergence.py` no longer rules "coordinated
rather than independent operation" on knife-edge/common-cause-clique sets (caveated instead; two-sided witness). Fix-on-sight: `tensions_ledger.py` neighbor keys are `constraint_id`/`edge_strength` (old lookups rendered every edge
`?`). Pointers: `57159a36`, `audits/2026-07-11_oq186_oq188_readsite/`, OQ-188, OQ-186, OQ-103.
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-07-06 — OQ-213(a): `twin_comparison.py` graduated to N-general (Sonnet now a full paired leg); 3-leg run at HEAD, intersection 957
**Files:** python/audits/twin_comparison.py, outputs/pipeline_output.haiku.json, outputs/pipeline_output.flash.json, outputs/pipeline_output.sonnet.json, ISSUES.md, AGENTS.md
**Tier:** landed

OQ-213(a) RESOLVED: `twin_comparison.py` graduated to N-general (all-pairs guards, per-pair salted RNG, `analyse_agreement_nway` with missingness carried); all three legs re-classified in ONE serialized batch at HEAD `1169170` (legs had straddled `bbf5c92`/`ea8ed72`); 3-leg intersection n=957 — the 3 missing ids are exactly the treaty/legal seeds (residual (b)), not a behavior change.
Witnesses V1–V4 (split behavior-preservation, partition closure, delta-trace, ingestion): `audits/2026-07-06_oq213a_twin_sonnet_leg/`. Leg JSONs are at HEAD and regenerable — cite BOTH corpus and commit. (b) stays open kill-conditioned; interpretation rides OQ-123/124.

## 2026-07-05 — THIRD model-twin leg built: `testsets_sonnet/` (claude-sonnet-5, 1001 stories) — matched triple 957/960; unblocks the 3-model divergence OQs
**Files:** agent/run_no_scope_sonnet.py, prolog/testsets_sonnet/, json_sonnet/, prolog/beta_processed_sonnet.txt, prolog/testsets/, json/, python/audits/twin_comparison.py, ISSUES.md
**Tier:** landed

Third matched twin built over the SAME 1005-seed pool (`prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json`): `testsets_sonnet/` = 1001 claude-sonnet-5 stories via `agent/run_no_scope_sonnet.py` (byte-identical prompt, thinking DISABLED, twin recipe `bulk_corpus_generation.md` §6); matched triple sonnet∩haiku∩flash = 957/960; `outputs/pipeline_output.sonnet.json` passed all four classify_corpus refusals; ~$48 spend.
5 genuinely-new extras merged into `testsets/` (130→135); the 39 collisions are the twins' own extras, NOT overwritten. 4 persistent Sonnet-specific schema-fail treaty/legal seeds + the marginals-only wiring gap → OQ-213; unblocks the 3-model divergence OQs (OQ-123/124/149/211/212).

## 2026-07-04 — OQ-88 MITIGATED: false-mountain detector sweep (positive WITNESSED N=2; D′ discriminator SATURATES; Ω_P auto-route ruling handed to operator)
**Files:** python/audits/oq88_false_mountain_detector.py, ISSUES.md, audits/2026-07-04_oq88_false_mountain_detector/
**Tier:** landed

OQ-88 MITIGATED: detector D (flat-routed ∧ engine-false-mountain) positive WITNESSED N=2 (cell 1); the pre-registered D′ regime-omega discriminator SATURATES (D′≡D; replicates 69/69 corpus-family-wide) → verdict per the pre-registered cells: gate-signal CANDIDATE, not a witnessed gate. Ω_P RULED (operator): review-prompt light seat, NO auto-route.
kernel_v1 fresh classify at `e438723b`; twins at `8a529c73` — D fires on ZERO twin stories by construction (100% kernel-linked); new instrument: in-file `cs_kernel_id` is a second Layer-A routing source the manifest walk misses; positive control = N=1 per engine regime (`411db0e`/`23b7faa`); pre-router archive stories are D-INAPPLICABLE, not D-negative.
Full record + TWINS_ADDENDUM.md + KERNEL_V1_ADDENDUM.md + FINDINGS.md post-review amendments: `audits/2026-07-04_oq88_false_mountain_detector/`.

## 2026-07-04 — OQ-125 RESOLVED (value-invariance beyond H1) + OQ-123 MITIGATED ((a) refuted; (b)-or-(c2) live): conditioned twin re-analyses
**Files:** python/audits/twin_comparison.py, ISSUES.md, audits/2026-07-04_twin_conditioned/
**Tier:** correction-key

Pre-registered conditioned re-analyses on the `bbf5c92` twin pair (prereg `bc04d809` before any
run; results `1314fecf`). OQ-125: the below-band |Δχ| tail survives same-side conditioning at all
4 typed χ seats — real value-invariance beyond H1; cite as "value-invariance confirmed (4 typed
seats)", never unqualified. OQ-123: imputation-drag (a) REFUTED; live remainder (b)-or-(c2), B4
not armed. Correction-keys: the "imputed ⇒ d==0.90" tell is FALSE (never classify imputation from
d); the 2026-06-13 twin tables are `8126231`-regime — `bbf5c92` unconditioned tables live in
`audits/2026-07-04_twin_conditioned/unconditioned_bbf5c92/`; an (a)-style drag claim needs the
comparative clause, not band-clearing alone.

---

## 2026-07-04 — OQ-140 RESOLVED: `author_engine_divergence` characterized (confound re-ranks kinds; one kind — Ω_E stratum reproduces on both twins, Ω_C reading 3/3 twin-confirmed)
**Files:** ISSUES.md, prolog/routing_sink.pl, python/audits/oq140_divergence_extract.py, audits/2026-07-04_oq140_divergence_characterization/
**Tier:** landed

OQ-140 RESOLVED (no engine edits; commits `e90bf3db` Phase 0/1, `9d7baf07` Phase 2): partialling the mechanical confound BEFORE decomposing re-ranks the population (confound-free 56/277 = 20.2%; pre-confound lead `tangled_rope→snare` dissolves; surviving lead `rope→scaffold`). One operator-ruled kind — `naturalization-over-claim (rope→scaffold correction)` [Ω_E] — reproduces on BOTH twins; Ω_C reading 3/3 twin-confirmed; one UNRESOLVED Ω_P prose-signal parked in OQ-211(d).
Scope pin: kind name + counts valid only at `route_address/5` HEAD `7762b2c0` (OQ-211 carries it, bundled_with OQ-138). Controls: emit-independence byte-agreement 277/277, D-ladder 49, mountain 0-count w/ positive control. Residuals → OQ-211. Evidence: `audits/2026-07-04_oq140_divergence_characterization/`.

---

## 2026-07-04 — Drone-report audit (Claude-web critique): d-header fixed, signature wording softened, OQ-209/210 minted, regulatory_lag H¹ fracture witnessed ROBUST
**Files:** python/enhanced_report.py, prolog/signature_detection.pl, ISSUES.md
**Tier:** landed

Drone-report critique triaged: FIXED the factually-false d-comparability header (`enhanced_report.py:356` — the common d path is AUTHORED via `derive_directionality/3` precedence, `constraint_indexing.pl:408`; only the fallback is a config lookup, so same-seat cross-constraint d is NOT apples-to-apples); FIXED `coupling_invariant_rope` overclaim (`signature_detection.pl:769,772`, display-only; = OQ-210 resolved); OQ-209 minted (single-constraint reports render corpus-scope metrics as success-shaped defaults; Pattern-6, bundled_with OQ-97).
Falsifier run: regulatory_lag H¹=4 is ROBUST — the 2+2 powerless≡institutional ≠ moderate≡analytical structure survives ε∈[0.50,0.90] and d_offset∈[−0.15,+0.20]. Caveats: ε/d authored (OQ-102a), Fisher/persistence STALE (OQ-29); probe scripts scratchpad-only.

---

## 2026-07-04 — OQ-193 report-surface build: giant_comp provenance split (pooled + cross-kernel stratum)
**Files:** prolog/giant_component_analysis.pl, python/run_pipeline.py, python/enhanced_report.py
**Tier:** landed

OQ-193 report-surface build (RULED (c)) landed at ZERO engine-behavior change (`per_constraint` sha256-identical): giant_comp `## Provenance split (OQ-193)` md section + same-run `giant_component_analysis.raw.json` co-product + manifest sidecar stamped ONLY on status==ok, and enhanced_report per-constraint NETWORK POSITION section with same-run guard. Strip method = retract-recompute, dead-last, never restored.
Witnessed (testsets): 68 sibling edges stripped; pooled giant 12/72 → stratum 9/95; `same_kernel_edges_surviving=0` (cross_kernel label HONEST); node set = 119 extractiveness-bearing subset of the 128-corpus. Tripwire: giant_comp intermittently hits the 900s Phase-2 timeout (OQ-182-class co-residency, not a regression) and degrades cleanly — check that before suspecting the code. Frozen probe (not edited): `audits/2026-07-02_oq193_giant_comp_ruling/probe_giant_ripple.pl`.

---

## 2026-07-04 — OQ-75(b) grain precursor probe: throw LARGE, cell-count non-monotone under coarsening (statistic-spec inputs)
**Files:** python/audits/oq75b_grain_probe.py, prolog/axiom_concept_registry.pl
**Tier:** landed

Pre-registered grain arms over the tranche-1 registry (10 kernels, 42 pairs, both legs; `audits/2026-07-04_oq75b_grain_probe/`): one refinement step throws LARGE (cells 47→21, contradiction-pair co-slotting 3/3→0/3); coarsen-max grows alignment mass but the raw cell count FELL 47→42 — a cell/vantage-count invariance statistic reads coarsening with the WRONG SIGN; verdicts grain-labile both directions (key_fragile 26→38→12).
Constraints recorded in OQ-75's ruled sub-item (grain normalization load-bearing; no raw-count statistic; contradiction-pair reads refinement-brittle). Controls fired (overlay-took-effect, known-changer, A0==OQ-72 sweep 47==47); canonical registry never edited. Stage 1 proper NOT discharged — statistic unbuilt.

## 2026-07-04 — OQ-72 consumer wiring: axiom concept alignment section in tensions_ledger (three-valued coverage); baker emits tranche-kernel facts
**Files:** python/tensions_ledger.py, python/axiom_concept_bake.py, prolog/axiom_concept_registry.pl
**Tier:** landed

Operator-directed post-close wiring: `tensions_ledger.py` appends a kernel-level "Axiom concept alignment" section (fresh swipl compute each run; a disparity cell = a tension by construction) with THREE-VALUED per-kernel coverage never collapsed (RATIFIED / NOT-YET-RATIFIED — blind BY DESIGN, GAP-24 / single-reading named); fails LOUD on swipl error; in-run TWO-SIDED join control closes the CLEAN-EMPTY hole (halt(3); both arms witnessed; the control's own falsifier caught a format/2-vs-format/3 bug in its first version).
Baker also emits `axiom_diff:axiom_concept_tranche_kernel/1` (coverage provenance travels in the registry; regen byte-identical + C6 refusal re-run). Mixed-scope and full-128 runs pasted in-session 2026-07-04; new tension surfaced immediately (moral_causation_locus disparity [deontological]|[instrumental]).

## 2026-07-04 — OQ-72 resolved: ratified concept key for the axiom axis (pilot); axiom_concept_registry born; westphalia tests re-frozen
**Files:** prolog/axiom_concept_registry.pl, python/axiom_concept_bake.py, prolog/stack.pl, prolog/tests/test_axiom_diff.pl, prolog/axiom_diff.pl, ISSUES.md, docs/the_perturbation_principle.md, docs/design/design_gaps.md
**Tier:** landed

OQ-72 closed at the scoped altitude "mechanism demonstrated" (mixed 10-kernel pilot; `audits/2026-07-03_oq72_concept_key_pilot/` WRITEUP.md has the control table): `prolog/axiom_concept_registry.pl` is the NEW CANONICAL populator of `axiom_diff:axiom_concept/2` (71 ratified facts, tranche 1), loaded from stack.pl; regenerate ONLY via `python/axiom_concept_bake.py` (fail-closed on unratified rows). All six pre-registered controls passed; false-merge 0/71.
Standing cautions: the registry is NAME-keyed (applies on ANY leg); `cs_axiom_contradiction` is not universally same-subject; the key makes the axiom axis RATIFIED-legible, not discovered (§7.1 amendment, `docs/the_perturbation_principle.md`). Also fixed en route: westphalia tests in `tests/test_axiom_diff.pl` were silently unrunnable-green since the 2026-06-20 regime swap (now fixture-local), and their blanket retractall would have wiped the baked registry (now scoped; post-run 71 witnessed). SCOPE-time slot emission = GAP-24; scale-up = separate spend-go (recipe in the OQ-72 resolution).

## 2026-07-03 — OQ-03 RESOLVED: operator declared DR's own seat (extraction-seeking skepticism); 03b mooted; self-application run snapshotted
**Files:** ISSUES.md, audits/2026-07-03_oq03_self_application/
**Tier:** landed

OQ-03 RESOLVED by operator ruling: 03b MOOTED — where DR sits is the declared seat itself, not a redraw-measurable fact. Declaration (operative text in ISSUES.md OQ-03): DR is a variety of philosophical skepticism seated to look for extraction everywhere — a lens, not the truth (`docs/seat-theorem-v1.md`, `docs/commitment_systems/*`, `docs/debugging_philosophy.md`; known limit `essays/2026-06/the_same_paper.md`).
Datum: operator ran `docs/deferential_realism_paper_v8.md` through c-orchestrator same day (5 stories, commit `72ab7663`, manifest n=128) — seat-indexed plurality, kernel siblings diverged; single LLM draw, illustrative seated datum only, never "DR is X". Ledger + reports snapshotted: `audits/2026-07-03_oq03_self_application/`.

---

## 2026-07-03 — OQ-205 RESOLVED: ε declaration discipline BUILT (11 units, Controls P/S green through the recurring gate)
**Files:** prolog/constraint_indexing.pl, prolog/boltzmann_compliance.pl, prolog/narrative_ontology.pl, prolog/data_validation.pl, prolog/json_report.pl, prolog/reading_registry.pl, prolog/tests/test_epsilon_declaration.pl, prolog/tests/fixtures/eps_controls/, python/generate_constraint_pl.py, python/run_pipeline.py, python/enrich_pipeline_json.py, python/enhanced_report.py, python/sweeps/epsilon_stability.py, python/epsilon_authorship_readout.py, docs/design/epsilon_declaration_discipline.md, docs/deferential_realism_paper_v8.md, ISSUES.md, audits/2026-07-03_oq205_build/
**Tier:** landed

Build U1–U11 landed same-day as the spec (commits `e9041905`…close; unit→commit map + transcripts: `audits/2026-07-03_oq205_build/README.md`); all five §9 graduation criteria met, OQ-205 resolved. Both §3 fabrication fallbacks DEAD (fail-closed; the first U2 cut emitting computed-looking `scope_violations: 0` was REJECTED as Pattern 6); no-backfill ruling recorded (pre-build corpus = declared loud-null stratum, `"none_authored"`); new recurring gates `_prolog_epsilon_declaration_gate` + ε-stability sweep, deliberate-break controls witnessed for both.
Sweep tripwire: `drl_core:base_extractiveness/2` is multifile STATIC — took-effect guards must `once/1` the read (an unpinned guard "passed" under the shadow). Corpus finding: `unstable_off_grid` is the largest flag class on every leg (43/110 live, 452/1106 kernel_v1) — ε-sensitivity is mostly NOT threshold proximity; routed to OQ-78/OQ-48; standing readout `python/epsilon_authorship_readout.py` (pipeline Phase 9c) reproduces the census exactly.

---

## 2026-07-03 — OQ-205 spec landed: ε declaration discipline (provenance + stability), read-only census with control PASS
**Files:** docs/design/epsilon_declaration_discipline.md, docs/design/design_discipline.md, ISSUES.md, audits/2026-07-03_oq205_epsilon_census/
**Tier:** landed

Spec-only session: `docs/design/epsilon_declaration_discipline.md` authored (disambiguation vs DP-001/OQ-26 — never title anything "ε invariance"; `epsilon_provenance/5` R2; read-site table anchored `6c59615e`; stability protocol r=0.02 R3 with two kill conditions; R4 commentary-grade); OQ-205 → partial; design_discipline §7 cross-pointer same-commit.
Census (`audits/2026-07-03_oq205_epsilon_census/`, 4 legs, planted control PASS): flash authors ε exactly ON thresholds 218/960; the (0.45,0.46) interval is EMPTY on all legs; OQ-78 re-baseline 41.8% (46/110), last-digit rail model-specific. Recon corrections: threshold set includes `mountain_extractiveness_max` 0.25; SECOND fabrication fallback found at `boltzmann_compliance.pl:248–252` (BaseEps=0.5) beside `constraint_indexing.pl:902–903`; every story authors ε TWICE (silent-fork surface — spec §3 requires equality-check or declared canonical).
Same-day ratification: R2–R4 RATIFIED with the three-site equality check + two-class stability flag (`on_threshold_grid` vs `near_threshold`) amendments; R4 gained its promotion trigger; audit-dir tracking witnessed (8 files in `a2a87dc5`).

---

## 2026-07-03 — OQ-138 FNL sub-part BUILT: RECLASSIFY→ROUTE landed (d248a6b1 + 82aa372e), consumers keyed on the lever, census type-inert was default-context-scoped
**Files:** prolog/signature_detection.pl, prolog/config.pl, prolog/config_schema.pl, prolog/abductive_helpers.pl, prolog/maxent_classifier.pl, ISSUES.md, audits/2026-07-02_oq138_fnl_evidence/
**Tier:** landed
The OQ-138 FNL CONVERT ruling's owed build, in two commits with the twin-diff hard gate between them (operator approved with one condition, folded in). U1 (`d248a6b1`, output-changing): `:925` overwrite → route behind NEW `false_natural_law_override_enabled` (0=route default, 1=legacy; schema spec added — config_schema.pl gate fails loud on a spec-less param); `fnl_routed/1` outcome-keyed (dr_type/3 non-circularity TRACED at HEAD: 152-pred closure, 3 positive controls); victim-discriminated severity (vic>0→moderate). U2 (`82aa372e`, wiring): seat_overrides + maxent boost keyed on the LEVER, a deliberate departure from the plan's `\+ fnl_routed` shape.
- **Tripwire-grade finding: `fnl_routed/1` (and `fcr_routed/1`-style seat predicates generally) are DEFAULT-CONTEXT-keyed while `resolve_modal_signature_conflict` overwrites are ORBIT-wide.** Witnessed: `organization_floor_c0` ("type-inert" in the census) routes tangled_rope→scaffold at the INSTITUTIONAL position while default-context unknown — the census's type-inert column was default-context-scoped only. Consumers that would lie under default-keying (probe_signature via seat_overrides; the PER-CONTEXT maxent boost — apply_signature_override fires at all 4 Wasserstein contexts) were therefore keyed on the lever: at lever=0 NO seat overwrites (typed seats route, unknown seats abstain), so override-liveness IS the lever state, orbit-safe. FCR reconciliation: FCR's non-routed seats keep their boost because `fcr_override_enabled` defaults 1 (override still LIVE there) — one rule, "boost mirrors live overwrite," two outcomes. **Re-open condition (the SPECIFIC kill, not the general fact):** default-keying is FINE for the grade/severity consumers (`converted_at_seat` → SigGrade/severity are default-headlined by architecture, like verdict_join itself); what trips this is a FUTURE consumer that reads `fnl_routed`/`*_routed` for ORBIT-SENSITIVE override-liveness (anything evaluated per-context or aggregated over the orbit — a maxent-style per-context injector, an orbit-walking exporter). Such a consumer must key on the lever (or a per-context predicate), never on the default-keyed seat predicate.
- **Twin diff (THE behavior witness, `FNL_CONVERSION_DIFF.md`):** 8/14 routed seats render RED (census predicted green→yellow — prediction vs measurement, the FSM lesson again): type_1_false_summit informational→severe on routed snare + **h1 0→3 / sheaf→manifest** — the overwrite applied at every context and flattened the whole orbit into a manufactured global section (pasted orbit: competence_occupation OLD tangled_rope×4 → NEW {snare,snare,scaffold,snare}). Determinism control NEW-vs-NEW2 0/960; OLD arm byte-identical to the pre-conversion canonical baseline; twin spillover (8+31 seats) all maxent/ensemble refit, zero signature/type/grade changes; live leg 0 verdict changes (89 records move in wasserstein/arakelov/signature_pressure only — one seat's orbit change re-centers corpus-relative ensembles).
- **Gates:** 5-corpus sweep routed 0/6/8/0/0 with routed∩piton=0 retained as positive control; per-context consumer probe (org_floor_c0@institutional = scaffold + no_boost + agrees, BOOST-CONTROL fires on every leg); two-sided ablation (lever=1 restores legacy at every context, incl. the legacy computed-but-unrendered override_mismatch at org_floor_c0 — proving route-mode's `agrees` is an improvement, not a hidden artifact); gate.sh GREEN.
- **Correction-key (pre-existing failures, attributed NOT-mine by identical failure at HEAD-files+lever=1):** validation_suite has 119 PASS + 1 FAIL (`lycurgan_laws__demographic_trap_reading` BCE interval 480>330). Two-axis dating of that fail: the interval fact is byte-identical since pilot_05 (`f4c7b13d`, 2026-06-13) and the file WAS in the 2026-06-21 suite that read 92/0/0 — so the interval-validity check entered the regenerated suite AFTER 06-21; the plan-era "92/0/0" denominator is the 06-21 corpus size (suite is auto-generated 1 unit/file; corpus grew 92→119 via topic runs). Open corpus-content question flagged, not fixed (needs a BCE-encoding ruling, other BCE stories may share it): should BCE intervals be authored as negative years? `test_agent_beneficiary` fails 35/94 (per-testset threshold/profile validation units on the current corpus — the "green" expectation in the plan was stale); `test_contradiction_signatures` same 5-name set as its known baseline. Cite these as baselines, not regressions.

---

## 2026-07-03 — OQ-87 twins characterization DONE (zero-spend): committer axis byte-stable, magnitude convention model-idiosyncratic, existence proof re-scoped to de-baited rate; OQ-208 minted (CA-2 split)
**Files:** ISSUES.md, audits/2026-07-03_oq87_twins_ca3/, prompts/constraint_story_generation_prompt_DRIFTNEUTRAL.md
**Tier:** landed
Pre-registered read-only run (PLAN.md committed before any arm; four serialized swipl runs: kernel_v1 906-pool / testsets 89 / haiku 960 / flash 960; seven controls all discharged incl. two kill conditions). Full record: `audits/2026-07-03_oq87_twins_ca3/FINDINGS.md`; commits `8ac24afc`→`e99ccaf5` + this landing.
- **Committer axis byte-stable across 26 days of observer-engine evolution:** banked (2026-06-07) vs HEAD `dfe10734` on the 906 pool = **0 committer-verdict flips vs 42 observer-bucket changes** (same differ read both columns — internal positive control). Anchor diverge-A 74→82 wholly observer-side (11 gained / 3 lost, all stayed `dead`; OQ-51 null-exclusion = 0). Theorem-7-consistent characterization, NOT a proof (bait-bearing substrate).
- **fired = grep-candidate exactly on all four corpora** (16/16, 129/129, 136/136, 18/18): the `cs_axiom_foreclosed` conjunction is file-locally decidable at HEAD — grep-candidate counts may be cited as fired counts *at this code state*.
- **Magnitude convention is model-idiosyncratic:** substantial-rate haiku 0.870 vs flash 0.505 (|Δ|=0.365). Foreclosure-shaped authoring (`axiom_overriding`+non-minor+unack) clusters ≈0.21 on the three Anthropic-era corpora (0.213/0.206/0.211) and collapses on the Gemini twin (0.027). Flash fired-core 18 < pre-registered floor 20 → flash-side and shared-core rates are DESCRIPTIVE-ONLY (flash-rate 1,067-story and shared-rate 2,133-pair sizing figures may NOT license a spend; only the haiku-rate 141 is citable). Conditioned direction agreement 0.734 vs chance 0.687 — near-chance cross-model content under bait.
- **Rulings (operator):** (1) FOLD-IN — OQ-87's proof limb `blocked_on OQ-75`, with the edge tracking the MEASUREMENT (a de-baited fired-core rate), not the rebuild artifact; **DRIFTNEUTRAL pin currently ABSENT repo-wide** (controlled grep; only banked audit scripts reference the prompt) — pin note added to OQ-75; ~150-story pilot recorded as the sooner-option, trigger = a named downstream forcing function. (2) CA-2 SPLIT → **OQ-208** (Priority 3, `splits_from OQ-87`), Deps authored with BOTH exit branches: construct a framing-sensitive positive control OR prove none can exist (negative-by-construction close admitted; code-level branch (b) first, near-zero spend).
- **Tripwire (probe adaptation, carried in the audit dir):** the banked ca3 probes bucket `H0==1 else incoherent` — post-OQ-51 that silently misbuckets `H0=null` as incoherent (77/91 stories per twin are undetermined). Any reuse of pre-2026-06-25 H0-consuming probes needs the 3-way bucket.

---

## 2026-07-02 — Four blocked_on_human rulings landed: OQ-138 (CI-rope KEEP+close, FNL CONVERT), OQ-193 (giant_comp additive-split), OQ-75 (Stage-2 scoped-go)
**Files:** ISSUES.md, audits/2026-06-21_oq138_fsm_route_conversion/CIROPE_RED_ADJUDICATION.md, audits/2026-07-02_oq138_fnl_evidence/, audits/2026-07-02_oq193_giant_comp_ruling/, audits/2026-07-02_oq75_stage2_preflight/
**Tier:** landed
Witness-gathering + rulings for four blocked items (probes read-only w.r.t. engine substrate — reversible corpus overlays via `retractall+assertz`, verified restore, per-probe positive controls). No engine behavior changed; two CONVERT/build obligations recorded in ISSUES.md, not started.
- **OQ-138 CI-rope route-purity — RULED KEEP-as-written, limb CLOSED.** 5 rope-consumers re-witnessed at HEAD. Inherited neutron_star RED sub-item RESOLVED MOOT: at HEAD neither neutron_star nor superheavy is RED (OQ-128 discriminated severity + FCR-9 conversion each independently removed the cap). superheavy is a DOCUMENTED FCR-inert seat (CONSTRUCTED3_FINDINGS.md:21; 0-hit in FCR9_live_diff), verdict-absent because unknown-surfaced — absence discriminated by neutron_star's present verdict in the same dump. Kill condition stays live. Witness: `CIROPE_RED_ADJUDICATION.md`.
- **OQ-138 false_natural_law — WITNESSED + RULED CONVERT (build OWED, not started).** 4-leg census (testsets 1 inert / haiku 13, 6 changed / flash 8, 8 changed / kernel_v1 0). The 14 type-changers repeat the FSM/FCR shape (scaffold/snare→tangled_rope, green→yellow unmask, correction grade, claim+vic discriminant). ALL 22 firings source-1 explicit_mountain_claim, ZERO source-2 (OQ-70 fix holds). kernel_v1=0 is measured-empty (41 claims × 973 non-compliant, intersection 0). Both census + diff positive controls passed. Build owed: conversion + 5-corpus sweep + abductive_helpers/maxent consumer fixes. Near-free on the live leg. Witness: `audits/2026-07-02_oq138_fnl_evidence/FNL_EVIDENCE.md`.
- **OQ-193 giant_comp — RULED (c) additive provenance split (topology ruling, report-build OWED).** 3-leg ripple confirmed at HEAD (giant 12→9 / 549→47 / 334→70). Per-consumer price: FPN NO-DIFF (OQ-23 guard already zeroes sibling contamination — two-sided controlled: planted cross-kernel strip DOES move purity on testsets; haiku vacuous-but-consistent); json_report/network_dynamics/severity DO change (15/282 hub flips). Headline has zero downstream consumers. (c) = siblings stay in topology for all 5 consumers + giant_comp reports both pooled & cross-kernel counts. NOT zero-cost — it rules siblings intended topology. Witness: `audits/2026-07-02_oq193_giant_comp_ruling/RULING_EVIDENCE.md`.
- **OQ-75 Stage-2 — RULED SCOPED GO (a).** Part (a) diff-distribution authorized; part (b) cross-axis correlation (the OQ's headline staked falsifier) stays UNTESTED (standalone build; OQ-15 resolved 2026-06-24 so NOT gated on a mediator layer). Construction-pair stratum N/A this cohort (twins carry 0 flat_control facts vs testsets' 10; recorded in OQ-76). Preconditions before citable numbers: build the prevalence counter (harness-reuse extension of `oq49_override_remeasure.py` — confirm it counts prevalence not override-firing) + clean-tree twin reclassify (both twin manifests code_dirty). Witness: `audits/2026-07-02_oq75_stage2_preflight/PREFLIGHT.md`.
- **Correction-key:** two exploration-record errors corrected in the OQ-75 preflight — OQ-15 is RESOLVED (2026-06-24, `279d7c24`) not open; and a `false_*`/`dr_claim_mismatch` prevalence counter does NOT exist from scratch but CAN be built as an extension of `oq49_override_remeasure.py` (which counts override firing, not prevalence — confirm before citing the cost as cheap).

## 2026-07-02 — OQ-126 RESOLVED: drift terminal carries its authored-ack provenance (witness-not-verdict); external-anchoring tier ladder promoted to design_discipline.md §10
**Files:** prolog/json_report.pl, prolog/cs_drift_engine.pl, prolog/tests/test_cs_drift_engine.pl, python/shared/schemas.py, python/enhanced_report.py, docs/design/design_discipline.md, ISSUES.md
**Tier:** landed

OQ-126 RESOLVED (`ee51cdff`): the drift terminal now carries its authored-ack provenance as witness-not-verdict — new fields at every terminal surface incl. the no-CS-UID default branch (missed on the first edited run, 30/119; test w3 pins it): `cs_drift_terminal_basis` + `cs_drift_ack_witness`, with `confrontation_path: "none_exists"` a NO-PATH sentinel (OQ-107 `future`), NOT "checked, none found"; enhanced_report renders the terminal conditional (decoration kill-condition control).
RED control witnessed both ways (24/24 restored; test_cs_trifurcation 19/19, OQ-55 twin untouched); clean-vs-edited diff n=119 additive-only; twins n=960×2, 0 missing/unfaithful. Item (c): external-anchoring tier ladder promoted into `design_discipline.md` §10. Ω_P core (honor/reabsorb seated, never engine-certifiable) closed DECLARED, not solved; stale OQ-74 cross-ref corrected (resolved 2026-06-14).

## 2026-07-02 — OQ-195 RESOLVED: general-n H¹ gap spectrum proven at every cardinality; stakeholder frame makes it the live law; OQ-207 minted
**Files:** docs/h1_gap_spectrum_general_n.md, python/audits/oq195_h1_spectrum_check.py, prolog/tests/test_h1_spectrum.pl, prolog/grothendieck_cohomology.pl, docs/deferential_realism_paper_v8.md, docs/deferential_realism_paper_v7.md, docs/deferential_realism_paper_v6.13.1.md, ISSUES.md, audits/2026-07-02_oq195_general_n_gap/
**Tier:** landed

OQ-195 RESOLVED: new proof doc `docs/h1_gap_spectrum_general_n.md` (commit `5d052990` + close) — min nonzero H¹ = n−1 at every cardinality, exact band decomposition, unconditional band-floor lemma, inter-band gap iff n ≥ j+3+C(j+1,2), type-token bound T=7; LIVE via the stakeholder frame (3–12 seats/story on the live legs). Verified under pre-registered BLOCKING criteria n≤40 with PER-BAND bookkeeping (a union-only check cannot discriminate — the unconstrained classifier ran as control, bands mismatch 38/39); engine witness `test_h1_spectrum.pl` 23/23.
Propagated: v8 §3.4/§9.6/Appendix, v7 dated amendment, v6.13.1 changelog, `grothendieck_cohomology.pl` comments (behavior-preserving). Line-drift correction-key: cite the stale-range flag by predicate header, never `grothendieck_cohomology.pl:158`. OQ-207 minted (stakeholder-frame H¹ build; `consensus_provenance/2` its H¹=0 special case). Evidence: `audits/2026-07-02_oq195_general_n_gap/`.

---

## 2026-07-02 — OQ-70 premise-rot correction: canon said "until ruled" for 27 days after the ruling; v8/README inherited it on authoring day
**Files:** CLAUDE.md, README.md, docs/deferential_realism_paper_v8.md, ISSUES.md
**Tier:** correction-key

OQ-70 was RESOLVED 2026-06-05 (`72ec2cdd`) but CLAUDE.md kept the pre-ruling "until ruled" framing
for 27 days, and v8 §9.4/§9.6/Appendix + README inherited it on authoring day. All surfaces
corrected; the surviving canon (regime-bound archives / claims-statistic-only / double statistics
reset, discount per `audits/2026-06-11_oq109_phase_b/EXAMPLE_INHERITED_SIGNATURES.md`) now lives
in CLAUDE.md Critical Distinctions. Downstream unblock: OQ-138's false_natural_law member was
stale-deferred "pending OQ-70" — gate-expiry annotated; v8 open-lists → {OQ-195, OQ-205}. Probe
note: stale-phrase greps need wrap-proof patterns (the v8 instances line-wrapped; the control
caught it).

---

## 2026-07-02 — OQ-135 RESOLVED: v8 adopted (seat/gauge/orientation); v8 paper authored; README/CLAUDE.md refreshed; vocabulary migration wave
**Files:** docs/deferential_realism_paper_v8.md, README.md, CLAUDE.md, AGENTS.md, ISSUES.md, docs/seat-theorem-v1.md, docs/one_seat_audited.md, docs/design/design_discipline.md, docs/metrics_as_routing.md, docs/technical/paper_versioning.md, docs/v8/foundations/README.md, docs/logic.md, docs/logic_thresholds.md
**Tier:** landed

OQ-135 RESOLVED: v8 adopted wholesale (operator ruling) in four phased commits — `4ea2c2d5` (v8 paper: entry point, canonical seat/gauge/orientation vocabulary, §5.4 bridge table), `16143c15` (review-response Appendix, Perplexity point only), `7c4cca6f` (README rewrite, claims re-witnessed), `64a44514` (CLAUDE.md refresh); Phase-4 close incl. dead-hash note (`fd1ee561` does not resolve) and fresh-agent self-containedness control 7/7.
Near-fork DECLARED, not resolved (Pattern 2): `docs/v8/foundations/` is source material; `docs/` + `config.pl` stay canonical (8 byte-identical copies, 4 STALE snapshots, which-v6.9 unresolved; the seven-category framing incl. "Naturalized" is historical — live taxonomy is six types + naturalized as cascade outcome, v8 §3.3; contradiction noted at core_v4.3.md:46,117).
Mojibake REPAIRED (operator-ruled): `docs/logic.md` 1,791 + `docs/logic_thresholds.md` 172 sequences — the Feb-2026 repair was PARTIAL and persisted continuously (per-revision counts flat since ≥2026-02-15; NOT a recent regression); method = per-run cp1252 round-trip + 5 hand mappings, 5 positive controls (scratchpad `moji_fix.py`); residual audit zero. The `⤠` (U+2920) rope-gate bypass symbol flagged as likely ancient corruption of `⊤` — cosmetic, not decided.

---

## 2026-07-02 — OQ-137 RESOLVED (reading registry + totality suite + pipeline gate + sweep fixes); OQ-136 evidence in (haiku/contradictions authoring artifact vs genuine mcc)
**Files:** prolog/reading_registry.pl, prolog/tests/test_reading_totality.pl, prolog/commentary_census.pl, prolog/signature_detection.pl, prolog/report_generator.pl, prolog/cs_drift_engine.pl, prolog/cs_axiom_engine.pl, prolog/tests/test_cs_drift_engine.pl, python/run_pipeline.py, python/audits/oq136_bucket_provenance.py, audits/2026-07-02_oq136_census_bucket_provenance/, audits/2026-07-02_oq137_reading_totality/
**Tier:** landed

OQ-137 RESOLVED (slice `a81d4c83`/`2453b922`; close `486756fe`/`ed851eb7`+gate): `reading_registry.pl` (`aggregatable_reading/3` + `census_source_backing/2`) + registry-driven `test_reading_totality.pl` now open `run_pipeline._phase_prolog` as a sequential fail-fast gate (wiring control: planted broken entry → red, clean → green, per_constraint byte-identical). Defects fixed: explain_signature missing `unknown` clause (silent report truncation; planted witness 0/110→111/111), cs_terminal_attractor overlapping rows, cs_has_axioms/+C→+UID doc keys; test_cs_drift_engine rebuilt (RED since the reset), 11/11.
Tripwires: `[C]-m:g(...)` / `V^m:g(...)` templates parse WRONG (`:` is priority 600) — parenthesize `(m:g(...))`; the first sweep passed VACUOUSLY until planted controls caught it. Register any new aggregate-consumable reading predicate in `reading_registry.pl` same-change (opt-in).
OQ-136 evidence in (PROPOSAL frozen `0ba48b4c` before the join; execution `2b66dedc`): q6_unmeasured + no_agent_seats cluster = ONE haiku/contradictions generation-path artifact (p_holm=8e-4); mcc hand-read 8/9 genuine. Rulings executed → OQ-202/OQ-203/OQ-204 minted; R3 one-legged caveat kept; `no_agent_seats` out-of-domain RATIFIED; OQ-136 resolved. Evidence: `audits/2026-07-02_oq136_census_bucket_provenance/` + `audits/2026-07-02_oq137_reading_totality/`.

## 2026-07-02 — Cross-leg check: OQ-52 replicates member-level; OQ-45's phenomenon recurs via DISJOINT members (draw-variance); live-leg hidden-winner exists
**Files:** audits/2026-07-01_oq45_oq52_hidden_winners/, prolog/testsets_haiku/temple_sacrifice_commitment__performance_only.pl
**Tier:** landed

Cross-leg check of the 2026-07-01 closes (B5 of `audits/2026-07-01_oq45_oq52_hidden_winners/`): OQ-52's authored-channel finding replicates member-level 100% on every live leg (haiku 113/113, flash 83/83, live 8/8); OQ-45's phenomenon RECURS via DISJOINT members — expected draw-variance (OQ-26), no member-level replication claimed; one hidden-winner on a LIVE leg (`prolog/testsets_haiku/temple_sacrifice_commitment__performance_only.pl`). kernel_v1 NL population 26 matches the 2026-06-10 matrix (aggregate control PASS); all dispatch controls PASS.
CITATION AMBIGUITY WITNESSED: "HEAD yields strict=235" was the HEAD engine on kernel_v1, not a canonical-corpus count — when citing counts across classify_corpus runs, name BOTH corpus and code state (rule promoted to CLAUDE.md Running the System).


## 2026-07-01 — OQ-45 RESOLVED (YES: hidden winners in the 404) + OQ-52 RESOLVED (W1 leg delivered; population counts are engine-regime-relative)
**Files:** python/w1_sheaf_join.py, prolog/signature_detection.pl, audits/2026-07-01_oq45_oq52_hidden_winners/
**Tier:** correction-key

Both closed as the presents-as-natural / hidden-winner pair (OQ-52 beneficiary-authored, OQ-45
beneficiary-silent; answer YES per-story only — chimera corpus, OQ-70/OQ-25, no prevalence
claims); `w1_sheaf_join.py` rows gained incomparable_mass + material (freezes OQ-51's "~0.05" as a
LABEL; stale prose retired `e8189d10`). Citation corrections: the OQ-52 "16 of 98" count is
engine-regime-relative (HEAD yields strict=235/loose=58 of 944, matching the OQ-197 controls
`34ff919f`) — save member LISTS, not counts; "both authored channels" is now 289/293; a naive NL
sweep on HEAD returns 0 (`8b5a34b8`/OQ-113) — the 404 population is recoverable only via the
overlay recipe in `b1_nl404_probe.pl`. Bucket-(ii) design note → GAP-08 §7; method note: pre-
flight a content rubric on known positives (v1 failed 0/3, v2 3/3). Full record:
`audits/2026-07-01_oq45_oq52_hidden_winners/WRITEUP.md`; branch `oq45-oq52-hidden-winners`.

## 2026-07-01 — OQ-41 RESOLVED (row-26 five-site expansion) + OQ-40 RESOLVED (doc lift) + OQ-201 minted (row-22 spin-out)
**Files:** ISSUES.md, docs/design/two_axis_architecture_v7.md, audits/2026-07-01_oq41_row26_expansion/, prolog/signature_detection.pl, prolog/drl_fpn.pl, prolog/covering_analysis.pl, prolog/gap_diagnostic.pl, prolog/omega1_audit.pl
**Tier:** landed
Row-26 five-site expansion at HEAD `27afde7a` (behavior-preserving; gate GREEN, validation 0 errors): `drl_fpn:197` is a sentinel pass-through CARVED OUT of row-26 (prior entry conflated it with `:206`); `covering:490`'s 0.5 is a presence guard (the off-grid trigger-class had zero members); `covering:490`/`gap:120`/`omega1:102` = DORMANT/LOCKED (OQ-44 once-for-class); `drl_fpn:206 Immunity=0.5` = NEUTRAL-by-corpus (0 natural fires on testsets(119)+kernel_v1(1106), positive control fires; sink diagnostic-only).
OQ-40 RESOLVED: rows 19–20 split RULED-INTENDED, lifted into `two_axis_architecture_v7.md` §"Representation grounding". Row-22 → OQ-201 minted: `compute_temporal_stability` reads the scalar store, not `measurement/5`; 107/110 and 934/1106 reach-the-gate constraints author an ignored temporal series; >1 scalar level = 0 on both corpora → variance path dead, gate is a degenerate presence-check (positive control catches a known series). Evidence: `audits/2026-07-01_oq41_row26_expansion/`.

## 2026-07-01 — R4 RULED → OQ-200: detector_calibration carried as corpus-level OQ, NOT wired; module now TRACKED-but-unwired
**Files:** ISSUES.md, docs/design/detector_calibration_omega_proposal.md, prolog/detector_calibration.pl, audits/2026-07-01_oq197_r4_recompute/
**Tier:** tripwire

R4 RULED after the recompute retracted the ~3× inflation (net-new 39/41 determinable): the net-new
is low-KIND-entropy — false-summit `mountain→tangled_rope` (the OQ-70/FNL axis) + a
`tangled_rope→rope` author-over-claims-contestation residual — so it is carried as corpus-level
OQ-200, NOT wired per-constraint; reporting condition (same as OQ-199): "directional disagreement,
calibration open (Ω_E), FP-rate unset (Ω_P)", never "miscalibration detected". TRIPWIRE (now
covered at the edit site — the full do-not-wire-without-reopening-R4 warning is in
`prolog/detector_calibration.pl`'s header, and OQ-200 carries it): the module is TRACKED-but-
unwired reference, loaded by nothing. Evidence: `audits/2026-07-01_oq197_r4_recompute/`.

---

## 2026-07-01 — gate check added: human gap surfaces must distinguish no_gap from undetermined (Pattern-6 guard)
**Files:** scripts/gate.sh, python/check_gap_status_surfaces.py, python/query.py
**Tier:** tripwire

Covered at the edit site 2026-08-10: the add-here obligation (a NEW human-facing gap/omega
renderer is unguarded until added to the surface list) now lives in
`check_gap_status_surfaces.py`'s own docstring. Verdict: gate check `gap surfaces` asserts the
three renderers (`tensions_ledger.build_block`, `enhanced_report.build_omega_section`,
`query.format_gaps_block`) distinguish no_gap from undetermined; positive-controlled (goes RED
on a collapsing renderer). `query.py` gap block extracted to `format_gaps_block/1`.

---

## 2026-07-01 — OQ-197 ruling (a) bound to OQ-199 reporting-condition; R4 recompute retracts the ~3× inflation
**Files:** ISSUES.md, audits/2026-07-01_oq197_r4_recompute/, prolog/detector_calibration.pl
**Tier:** correction-key

Ruling (a) (keep the stakeholder source) finalized as non-redundancy-established / reliability-
UNRESOLVED — bound to OQ-199 as a BINDING reporting condition ("authored-stakeholder
disagreement", never "validated cover-story detection"). R4 recomputed READ-ONLY: net-new = 39/41
determinable; genuine undetermined-inflation only 4/12 — the "~3× inflation" is RETRACTED (it
mislabeled the no_gap bucket as artifact, the same conflation OQ-197 fixed). Do not cite the old
14/12 or 3× forward. Evidence: `audits/2026-07-01_oq197_r4_recompute/`.

---

## 2026-07-01 — OQ-197 acceptance controls PASS (kernel_v1 944 + twins 29/41 reproduced from substrate); case-(ii) refinement
**Files:** audits/2026-07-01_oq197_acceptance_controls/, prolog/report_generator.pl
**Tier:** landed

Graduation witness for the OQ-197 chain — counts reproduced from substrate, not the doc: kernel_v1 canonical-varying = 944 exactly (stakeholder_facts=0); twin detector_calibration net-new = 43/53 and net-new ∩ stakeholders-present ∩ detect_gap_pattern-fails = 29/41 exactly. Case (i): the 944 read undetermined(no_seats) under source (a), never silent 0. Case (ii) REFINEMENT: the 29/41 split three-valued (haiku 4 undetermined + 25 no_gap; flash 12 + 29) — the doc's "uniformly insufficient" premise was imprecise; none silent 0. Negative controls same-run both cases.
OQ-197 fix witnessed end-to-end; only (5) R4 recompute remained (held on the detector_calibration proposal ruling). Evidence: `audits/2026-07-01_oq197_acceptance_controls/`.

---

## 2026-07-01 — OQ-197 consumer wiring landed (4 live sites, labeled); detector_calibration.pl is UNTRACKED/unwired WIP
**Files:** prolog/json_report.pl, python/shared/schemas.py, python/query.py, python/tensions_ledger.py, prolog/detector_calibration.pl
**Tier:** tripwire

Commit `fffca9d1`: the OQ-197 three-valued `gap_status` wired through every live read site with
the human-readable LABEL (json_report fields + corpus counts; `query.py --detail` incl. a latent
`len(None)` crash fix; tensions_ledger line; enhanced_report `build_omega_section` — a 5th site
first cleared WRONG by a proxy grep, caught by the operator's question). Witnessed at the JSON
boundary (exit 0, mtime advanced; behavior preserved 57/57; 0 consistency violations). The
detector_calibration.pl UNTRACKED tripwire here is SUPERSEDED by the 2026-07-01 R4-ruling entry
(tracked-but-unwired; warning in the module header).

---

## 2026-07-01 — OQ-197 (a)/(b) cross-tab: canonical (b) ≡ h1_band, stakeholder (a) distinct; canonical-source bug fixed
**Files:** prolog/report_generator.pl, audits/2026-07-01_oq197_source_h1_crosstab/
**Tier:** correction-key

Commit `6bda83ec`: `gap_status`/`detect_gap_pattern` made source-explicit. Canonical (b) is
EXACTLY coextensive with `h1_band>0` (0 off-diagonal on the both-determinate testsets+twins n=1197
— definitional duplicate); stakeholder (a) distinct on 36/1197. Twins are correlated (one
independent corpus + one pair): non-redundancy ONLY; reliability = OQ-199. RULING (a): keep the
stakeholder source (no code change). Correction to `b616e625`: its canonical seat clause used
`constraint_classification/3` with an UNBOUND context → 0 seats, a dead unwitnessed branch — fixed
to `drl_core:dr_type/3` via `standard_context_for_power/2`; a branch dead under the default config
still needs its own witness. Evidence: `audits/2026-07-01_oq197_source_h1_crosstab/`.

---

## 2026-07-01 — OQ-197 three-valued gap operability CONTRACT landed (branch, behavior-preserving); 6th consumer found
**Files:** prolog/report_generator.pl, prolog/tests/test_gap_operability.pl, python/tensions_ledger.py, python/json_report.pl, prolog/detector_calibration.pl
**Tier:** landed

Branch `oq197-three-valued-gap-operability`, commit `b616e625`: `report_generator:gap_status/2` → gap | no_gap | undetermined(no_seats|single_seat|single_power_position), closing the Pattern-6 collapse in the gap detector; source-parameterized (`gap_seat_source/1`, default stakeholder) so the (a)/(b) ruling is a one-line change; `detect_gap_pattern/2` firing UNCHANGED (57=57 diff-empty); gap_status total/deterministic 119/119 (gap=57 no_gap=32 undetermined=30); 9 two-sided plunit controls pass; 0 new corpus-suite failures.
Finding: `tensions_ledger.py:131` is a SIXTH consumer with its own bug — it computes index-mismatch from `perspectives` and counts `unknown` as a diverging value (needs repointing to gap_status or an unknown filter). Full 6-site consumer map + sequencing: ISSUES.md OQ-197 (Progress 2026-07-01).

---

## 2026-06-30 — detector self-assessment: Slice A (author×engine cross-tab) LANDED; Slice B (calibration omega) proposal awaiting ruling
**Files:** prolog/routing_sink.pl, docs/design/detector_calibration_omega_proposal.md, outputs/routing_sink.json
**Tier:** landed

From the Elias-Thorne report review, the "is the detector calibrated" question split three ways. Slice A LANDED (`routing_sink.pl`, commit `f6921ac1`): `author_engine_crosstab(_summary)` added to `routing_sink.json` — (authored_type × engine_type) confusion cross-tab over per-seat `seat_diff`; hard label SEAT-AGREEMENT, NOT calibration (divergence_rate 0.77 is a two-seat disagreement rate, never a detector FP rate); positive control reconciled (diagonal 91==no_route; 396+36+44=476=119×4; an unbound-key Pattern-5 vacuous guard caught pre-ship, nonvar/2 added).
Slice B PROPOSAL awaiting ruling (`docs/design/detector_calibration_omega_proposal.md`, commit `c4864999`): a `detector_calibration` omega the engine MINTS OPEN but never closes, typed as an Ω_E + Ω_P PAIR; R1–R4 are the operator's seat, NOT wired/fired. (C) auto-closing the verdict = category error (no ground truth; seat theorem).

## 2026-06-30 — perspective_chi d/f_d fork fixed (resolved-context derivation); report frame added
**Files:** prolog/constraint_indexing.pl, prolog/json_report.pl, python/enhanced_report.py
**Tier:** landed

Fixed the d/f_d fork (`6d1df7d1`): `write_one_perspective_chi` derived d/f_d on the UNRESOLVED canonical power atom while chi coalition-resolves internally — 40/119 live constraints had a `powerless` row where chi ≠ ε·f_d·σ (surfaced by web-Claude; both its hypotheses falsified — d is observer-position-keyed, `constraint_indexing.pl:478-487 power_role_heuristic/4`). Fix: factored `constraint_indexing:agent_resolved_directionality/4`, used by BOTH the chi path and the JSON writer; behavior-preserving (0 type/chi changes; forked rows 40→0/440).
Also `5e5830df`: "HOW TO READ THIS REPORT" frame prepended to `enhanced_report.build_header` (seats surface; divergence is the finding; RED = authored direction, OQ-187). Tripwire: any NEW consumer reporting d/f(d) beside chi must derive via `agent_resolved_directionality/4`, never `derive_directionality/3` on the raw canonical context — else the fork reopens silently.

## 2026-06-30 — OQ-38 RESOLVED: reproducible orphan-xref tool built; four calibration orphans stripped; OQ-196 minted
**Files:** prolog/orphan_xref.pl, python/audits/oq38_orphan_sweep.py, prolog/drl_composition.pl, prolog/utils.pl, ISSUES.md, AGENTS.md, audits/2026-06-30_oq38_orphan_xref/
**Tier:** landed

OQ-38 RESOLVED: reproducible tool-native funnel replaced the discredited 2026-05-31 grep sweep — `prolog/orphan_xref.pl` (library(prolog_xref); diagnostic, NOT a pipeline gate; conservative caller matching) + driver `python/audits/oq38_orphan_sweep.py` (self-exclusion gotcha witnessed + fixed). Funnel over 121 sources: 614 exports (grep undercounted by 86), 201 STATIC_ORPHAN, 29 dynamic-masked, M=170 real-orphan upper bound. Stage-1 hard gate: `cs_reference_frame/2` LIVE (the OQ-35 adversarial case); `non_monotonic_trajectory/2` LIVE in `metric_drift_report.pl` (stale `drift_report.pl:164` cite corrected in ISSUES.md).
Four calibration orphans stripped (commits `736783e4`, `6a3acf1d`; tool `c9be12ca`) — behavior-preserving (load gate exit 0; validation suite byte-identical; per_constraint sha256 `d9c85bec…` unchanged, mtime advanced). Cascade: `safe_get_category/3` newly orphaned → OQ-196 minted (value-adjudicate the M=170), NOT stripped. Writeup: `audits/2026-06-30_oq38_orphan_xref/WRITEUP.md`.

## 2026-06-30 — OQ-37 RESOLVED (read-but-unauthored metric census re-dispositioned); GAP-23 minted
**Files:** ISSUES.md, docs/design/design_gaps.md, prolog/data_validation.pl, python/generate_constraint_pl.py
**Tier:** landed

OQ-37 RESOLVED at its root: all six read-but-unauthored `constraint_metric` names trace to the fixed compiler emit set (`generate_constraint_pl.py:608-635`); authoritative cross-corpus census — all 6 are 0 facts on testsets/haiku/flash/kernel_v1 = 3,142 stories, controls fire on every leg (`audits/2026-06-30_oq37_census_redispose/`). Dispositions routed (OQ-93 grids; χ-partition closed `3ab3ace4`; helpers → OQ-38; supp/ε-floor → OQ-48); the two genuine deferred capability livens (`sunset_time`, `internalization_depth` + never-loaded `psych_bridge`) → GAP-23 (priced, operator-seat).
One behavior-preserving edit (`5b7a8b95`): dropped never-authored `resistance_to_change` from the `data_validation.pl` extreme-value monitor (provably byte-identical, validation-channel only). Correction-key (OQ-64 instance): `resistance` ≠ `resistance_to_change` — distinct referents (`grid_first_contact_gate.py:48`); the proposed `metric_drift_events.pl:174,247` repoint was DECLINED (`safe_metric/3` fails silently, repoint buys zero behavior while baking a wrong-metric identification) — liven both detector inputs together (GAP-23) or leave dark; never repoint by name-stem.

## 2026-06-30 — OQ-27 RESOLVED (signature-resolved H¹ disclosure); OQ-195 minted (general-n gap)
**Files:** prolog/grothendieck_cohomology.pl, docs/deferential_realism_paper_v6.13.1.md, ISSUES.md, issues/INDEX.*, CLAUDE.md, KNOWN_STATE.md
**Tier:** correction-key

Ruling: disclosure, not redefinition — the engine already computes H¹ over the SIGNATURE-RESOLVED
`dr_type` orbit; precision landed in v6.13.1 + a `grothendieck_cohomology.pl` comment (append-
versioning; v7 Thm 7 already carried it). Witnesses (manifest 2026-06-30T00:08:22Z, n=116): 65/86
four-real-seat at H¹>0; 116/116 orbit-reproduction control. The rule is PROMOTED to CLAUDE.md
Architecture Invariants. Discovery: Theorem 2's gap was proven only at |real seats|=4
(n=3→{0,2,3}, n=2→{0,1}; the four h1_band=2 constraints are 3-real-seat under the OQ-51 N/A rule,
not counterexamples) → OQ-195 minted (general-n law; resolved 2026-07-02). Cite the stale-range
flag by predicate header, never `grothendieck_cohomology.pl:158`.

## 2026-06-30 — OQ-194 RESOLVED: embedded mountain/nl "failures" are correct commentary; one rotted phantom fixture fixed
**Files:** ISSUES.md, prolog/tests/test_phantom_neighbor_filter.pl, python/generate_constraint_pl.py, prolog/testsets/*.pl (16 claim=mountain files), KNOWN_STATE.md
**Tier:** correction-key

The 21 corpus-suite fails were two unrelated things: 20 embedded mountain_threshold/nl_profile
validation units CORRECTLY commenting that claim=mountain stories lack true-mountain metrics
(claim ≠ actual — not regressions; the red-as-signal reading is conditional on these staying NON-
GATING, cf. OQ-116's linter analog), and 1 genuine fixture-rot defect: the phantom-filter
positive-control names rotted out at the 2026-06-05 reset, so the OQ-95 guard passed VACUOUSLY —
fixed by self-selecting targets + throwing `insufficient_real_targets` on under-supply (silent rot
now unreachable). Generator now emits the explanatory comment (backfilled into all 16
claim=mountain testsets; header signpost in `test_phantom_neighbor_filter.pl`); hardcoded bars →
OQ-48. OQ-194 closed (two commits).

## 2026-06-29 — OQ-23/OQ-24 RESOLVED (narrow same-kernel contamination guard); OQ-193 deferred
**Files:** prolog/drl_purity_network.pl, prolog/tests/test_coexists_fpn_canary.pl, prolog/giant_component_analysis.pl, ISSUES.md, audits/2026-06-29_oq23_coexists_fpn_canary/
**Tier:** landed

OQ-23/OQ-24 RESOLVED: the positive-controlled canary (`prolog/tests/test_coexists_fpn_canary.pl`) FALSIFIED the premise it was built to backstop — the `coexists_with` "zero contamination by definition" exclusion was ALREADY VIOLATED on every populated leg (testsets/ 2, haiku 178, flash 361, kernel_v1 662) via the authored `affects_constraint` side channel (the DP-001 ε-linkage instruction; forecloses leaked likewise); only FPN `effective_purity` and the coupling baseline reach a shipped product.
FIX: same-kernel-donor guard as first clause of `compute_edge_contamination/7` — contamination-LOCAL by design, giant_comp topology deliberately untouched so OQ-193 (sibling-strip collapses the giant 334→70 on kernel_v1 — unsettled Ω_C ruling) can be ruled on its own evidence; coupling-baseline ship noted in HOLD_FINDINGS. Witnessed: leaked 2→0 live (forecloses 1→0), cross-leg post-fix leaked=0, connectivity zero-change control, plunit regression gate GREEN. Tripwires file-local in `drl_purity_network.pl` (do NOT extend the guard into `constraint_neighbors_existing/2` without OQ-193). Evidence: `audits/2026-06-29_oq23_coexists_fpn_canary/`.

## 2026-06-27 — OQ-124/OQ-149 committer-axis convention control: A=SIGNAL, B=CONVENTION, C=OPEN
**Files:** ISSUES.md, prolog/signature_detection.pl, python/story_repair.py, agent/run_no_scope_gemini.py
**Tier:** landed

Ran the OQ-70-style bait-confound control on the three cross-model-divergent fields, per-field pre-registered (`audits/2026-06-27_oq124_oq149_committer_convention_control/`); twins re-classified at one commit `bbf5c92` (on-disk outputs had straddled 20fab78/8126231); positive controls held. Verdicts: Field A (CHE↔FCR signature fork) = SIGNAL — ~13:1 asymmetric, dominant lean a continuous extraction-magnitude difference (ext Spearman 0.86, flash systematically lower; two-sided `with_retracted` control discharged) → signature lean carries a model index (v8 §3/OQ-72). Field B (`cs_reading_relation`) = CONVENTION — fails to covary with settled substrate on disagreeing slots → needs a provenance bucket (precedent `becd0f87`). Field C (`overridden` 51-vs-4) = OPEN-pending-instrumentation.
Enrichment: `overridden` is coercion-invariant (missing `cs_axiom_status` KeyErrors generation, `generate_constraint_pl.py:672` — NOT silently defaulted; the `contested/foreclosed→holdable` remap `story_repair.py:89-90` IS silent — needs raw pre-repair capture via `story_repair._normalize_axiom_status` cid logging). Third-model spend warranted (A=signal), operator-gated.
## 2026-06-27 — TRIPWIRE: a `stable`/`match` cell in a per-field comparison table has three meanings, two hollow (OQ-118 re-probe)
**Files:** python/cohort_stability.py, python/cohort_sigma_seat_eval.py
**Tier:** tripwire

(Header restored 2026-08-23 — the consolidation residue (b) of the 2026-08-10 pass; the block had
been sitting under the OQ-124/OQ-149 `landed` header above, so its `tripwire` tier was never
routed to an editor of either file.)

A `stable`/`match` verdict in a per-field comparison table can mean three things, two hollow:
content reproduced, presence-only matched, or constant field — aggregating without splitting
silently inflates "stable" and can INVERT a partition statistic (worked instance, the OQ-118 re-
probe: removing presence-hollow fields dropped consistency 47.9%→39.7%; the degeneracy sweep
caught four constant "stable" fields). Rule: witness what each comparator actually compares (read
the extractor, not the column name) + run a between-item variance check. The per-comparator face
of Build Discipline Patterns 5/6 — always-loaded form exists, deliberately NOT promoted. Witness +
re-runnable probe: `audits/2026-06-27_oq118_reprobe/` (commit `fc57e833`); ruling `82c0693c`.

---

## 2026-06-27 — OQ-182 family product SHIPPED: trajectory serialized + trajectory_enabled 0→1
**Files:** python/run_pipeline.py, prolog/config.pl, CLAUDE.md, AGENTS.md, ISSUES.md
**Tier:** landed

Flipped `config.pl:571 trajectory_enabled` 0→1. Root cause of the intermittent flag=1 stall: concurrency memory pressure — the O(N²) `trajectory` (HAC) stage co-resident with O(N²) `giant_comp` in the 4-worker Phase-2 pool (NOT a giant_comp bug; OQ-77). Fix (surgical, Python-only): `run_pipeline._phase_prolog` pulls `trajectory` out of the parallel tasks and runs it sequentially after `_run_parallel`; the 11 remaining real stages stay parallel; order correctness-irrelevant (C0: `context_profile_report.md` has no downstream consumer).
Witnessed (`audits/2026-06-27_oq182_trajectory_serialization/`): ps/RSS sampler captures PRE-FIX co-residency vs CURED disjoint windows; N=10 liveness battery 10/10 GREEN; freshness positive control PASS; C0 zero classification diff; 300s timeout held (≥175× margin); `validate_config` PASS at flag=1. Tripwire promoted to CLAUDE.md (Running the System): never re-fold trajectory into the parallel tasks list.

---

## 2026-06-26 — OQ-91 resolved: commentary-grade repair-transition detector + report surface
**Files:** prolog/transition_paths.pl, prolog/json_report.pl, python/enhanced_report.py, docs/repair_dynamics.md, ISSUES.md
**Tier:** landed

OQ-91 resolved: new `repair_transition/4` in `transition_paths.pl` — the upward dual of the 8 decay heads (transitive closure of decay edges read backwards, `unknown` excluded; reuses `degradation_chain/3`), 4th arg a named op (maintain/splice/replace rope line-ops; scaffold_struck). COMMENTARY-GRADE — must never feed `classify_from_metrics/6`, the signature layer, or `verdict_join`. Serialized as the `repair_transitions` per-constraint field (`json_report.pl`, hermetic globals wrapper), rendered by `enhanced_report.build_repair_section` (silent on decay-only = honest absence). Doc: `docs/repair_dynamics.md`.
Witnessed (`audits/2026-06-26_oq91_repair/`): B1-scan non-empty (testsets/ 2, kernel_v1 30, incl. multi-step homoousios/versailles); B4 invariant PASS (classification fields byte-identical). Bug found+fixed: `repair_op` clause selection must key on from/to/pre, not a bound 4th arg. No promotion (wiring repair into classification would fail LOUD).

## 2026-06-26 — OQ-182 C-gen: family product is generation-EXPRESSIVE (A4 flip still operator-gated)
**Files:** prolog/config.pl, prolog/context_profile_mining.pl, ISSUES.md, audits/2026-06-25_oq182_trajectory_revive/
**Tier:** correction-key

A1/C0 PASS (flag flip changes only the config echo; classification byte-identical, positive-
controlled); A3 C-prov PASS on kernel_v1 (1106). A2 C-gen FAILED its locked bar (haiku↔flash
family ARI=0.117 < 0.50); operator ruled option-2 re-specify (no laundering): the granularity-
insensitive substrate read gives TRACK=162/162 — every inter-leg family split is backed by a real
fingerprint_shift difference, zero cut-height artifact. Dual finding stands: the global partition
does NOT recover across generation AND that failure is generation-EXPRESSIVE, not clustering
noise. A4 stayed operator-gated here — SUPERSEDED by the 2026-06-27 ship entry (trajectory_enabled
0→1 with the serialization fix). Evidence: `audits/2026-06-25_oq182_trajectory_revive/`.

## 2026-06-26 — OQ-104 resolved (scoped): gate.sh gains a 7th check (audit-citation frozen-evidence)
**Files:** scripts/gate.sh, python/audit_citation_status.py, audits/2026-06-18_oq104_citation_checker/controls.py, audits/2026-06-18_oq104_citation_checker/controls_run.sh, ISSUES.md
**Tier:** landed

Operator ruled: gate the OQ-104 danger class by REGENERABILITY. `audit_citation_status.py:classify()` splits untracked cited paths into `untracked-frozen-evidence` (non-`outputs/`; GATING intrinsic ERROR) vs `untracked-regenerable` (top-level `outputs/`; non-gating WARN); `scripts/gate.sh` gains the 7th check `audit cites` (`--check` exits 1 iff frozen-evidence non-empty or parse problems). Controls 23/23 → 25/25 incl. a matched-pair isolating the prefix as the deciding variable; witnessed RED-on-frozen / GREEN-on-removal; full gate 7/7 GREEN (all 39 untracked paths under `outputs/`).
Scope (do not over-read "resolved"): one of two origin routes mechanized; two residuals stay non-gating with kill conditions in ISSUES.md OQ-104 (a typo'd path lands `missing-pending-M`; a frozen artifact parked under `outputs/` reads regenerable). Controls: `audits/2026-06-18_oq104_citation_checker/controls.py` + `controls_run.sh`.

## 2026-06-26 — GAP-04/OQ-53 increment: cross-kernel reading-stance transpose (fingerprint_shift spine)
**Files:** prolog/cs_kernel_registry.pl, prolog/json_report.pl, python/cross_kernel_stance_report.py, prolog/tests/test_cs_kernel_registry.pl, docs/design/design_gaps.md, ISSUES.md
**Tier:** landed

Built the reading-stance transpose GAP-04 named absent (OQ-53's close had deferred it): `cs_kernel_registry.pl` gains `declared_stance/2` (THE SEAT — hand-declared cohort table), `reading_stance/2` (declared-only authority; morphology never a fallback), `stance_cohort/2`, `cross_kernel_stance_profile/2` (per-position majority consensus, convergent/divergent partition, verdict WITH cohort provenance) + report/JSON export; `json_report.pl` now serializes `fingerprint_shift` per per_constraint entry (0 pre-change → 104 post-run); consumer `python/cross_kernel_stance_report.py` → `outputs/cross_kernel_stance.{json,md}`.
Cohort DECLARED, not derived (Seat-Theorem Cor 2b): morphology unreliable both ways on the 7-member abolition cohort (exact-stem 4/7; substring over-admits a *rejection* of abolitionism). Witnessed both twins: abolition convergent 5/7 on BOTH (draw-stable); deterrence flips across twins (seat-expressive); read the split as a σ/seat partition. Pinned by 5 corpus-free `transpose_*` tests in `test_cs_kernel_registry.pl`; the pre-existing `divergence_silent_at_observed_agreement_context` failure is documented archive-draw fragility, not this change. Provenance: ISSUES.md OQ-53 addendum, GAP-04 status.

## 2026-06-26 — OQ-21(b) CLOSED as a recorded design absence: the single-instance barrier is the module-collision, not DP-001
**Files:** ISSUES.md, prolog/corpus_loader.pl, prolog/config_validation.pl, prolog/json_report.pl
**Tier:** correction-key

Corrects two prior OQ-21(b) framings by RUNNING it (two real abolition_reading draws co-loaded
from `archives/datasets/kernel_test/`): the operative single-instance barrier is the per-story `:-
module(constraint_<name>,[])` collision — the second file is silently dropped at exit 0 and DP-001
never fires; DP-001 is the complementary observer-axis one-ε seal (fires exit 1 on a renamed-
module chimera load, OQ-25 message witnessed). (b) CLOSED as a declared design absence: A12's
trigger set (one name → N UIDs, ONE ε) has no demonstrated populator — stochastic generation gives
each draw a different ε (OQ-26/Axiom 2), exactly the chimera DP-001 rejects. Reopen condition: a
generation mode that canonicalizes ε per reading. Shipped test:
`prolog/tests/test_a12_multi_instance_render.pl`; no code change.

## 2026-06-25 — OQ-21(a) RESOLVED: A12 multi-instance selector — dead recency clause fixed, @< pinned
**Files:** prolog/json_report.pl, prolog/tests/test_a12_multi_instance_render.pl, ISSUES.md
**Tier:** landed

OQ-21(a) RESOLVED (`cfb5fa03`): the documented pick-latest-by-`cs_created_at` path in `write_per_constraint_entry/4` was DEAD — `aggregate_all(max(T-U),…)` evaluates `T-U` arithmetically, throws on atom UIDs, swallowed by `catch/…fail`, so selection was always the `@<` msort/last fallback for the branch's whole life. Operator RULED `@<` canonical (instances are parallel draws, not versions — no canonical-latest; sole live consumer `orbit_operator.py` needs determinism, not timestamps); dead clause removed; test pins `@<` + bundle coherence, positive control witnessed RED under reintroduced recency.
Reusable tripwire: the `aggregate_all(max(Key-Val))` argmax idiom evaluates Key-Val arithmetically and throws on non-numeric keys — a surrounding catch silently degrades to the fallback; witness BOTH arms. (b) left open gated on a future multi-instance load (OQ-17 pointer stale — disposed); `[GATE]` GREEN.

---

## 2026-06-25 — OQ-19 RESOLVED: drift-trajectory trigger thresholds made durable + fail-loud
**Files:** python/enhanced_report.py, python/tests/test_drift_trajectory_granularity.py, ISSUES.md
**Tier:** landed

OQ-19 RESOLVED (single-file, behavior-preserving): the 6 `build_drift_trajectory_section` thresholds hoisted into a named `_DRIFT_*` block keyed to `_DRIFT_MEASUREMENT_GRANULARITY = 0.01` (Trigger A derived, IEEE-754 byte-identical to the literal — witnessed); `_series_granularity` guard prepends `[CALIBRATION WARNING]` on finer-than-floor series (positive-control test `python/tests/test_drift_trajectory_granularity.py`).
Premise correction worth a cold read: "live data is 2-decimal" was FALSE — 4 constraints already author 3-decimal values, so the feared finer-granularity regime is partly present (guard currently inert: 29 rendered sections, 0 warnings). Witnesses (float kill-condition, grep 7→0, per-trigger A/B/C diff, positive control) in the ISSUES.md OQ-19 resolution block. History-only; no promotion.

---

## 2026-06-25 — OQ-182 C-null PASS: HAC structural families validated as MEANING-bearing (testsets/ leg)
**Files:** audits/2026-06-25_oq182_trajectory_revive/c_null_harness.pl, audits/2026-06-25_oq182_trajectory_revive/c_null_results.log, audits/2026-06-25_oq182_trajectory_revive/c_null_distribution.json, audits/2026-06-25_oq182_trajectory_revive/c_null_protocol_FROZEN.md, audits/2026-06-25_oq182_trajectory_revive/c2_domain_finding.md, ISSUES.md
**Tier:** landed

C-null PASS — HAC structural families validated MEANING-bearing on the testsets/ leg (no engine edits; `trajectory_enabled` stays 0; plan `~/.claude/plans/bright-jumping-cocke.md`): RealSil 0.161119 (97 constraints, 11 families) > P95(null) −0.026436 over 200 per-component-independent shuffle draws; 0/200 null draws reach real; TEETH PASS (+5.01σ); null centers 15 families vs real 11 (conservative direction); reproducible under seed `20260625`. All controls pasted BEFORE the verdict (INTERNAL-CHECK, GROUPING-FIDELITY, FIDELITY, JOINT-TOOTHLESS — demonstrating the false-PASS the per-component design avoids — TIE-BREAK).
MECHANISM CORRECTION (frozen quantities unchanged): the frozen "Chimera surgery map" was mechanically wrong — `group_by_shift/2` keys on constraint identity, ignoring `trajectory_cached`, so the harness builds shift-groups itself; erratum recorded in `c_null_protocol_FROZEN.md`. Scope: twins remain OPEN (near-vacuous cross-domain gate; deferred to rebuild); remaining legs C0/C-gen/kernel_v1 then the gate flip. Evidence: `audits/2026-06-25_oq182_trajectory_revive/` (c_null_harness.pl, c_null_results.log, c2_domain_finding.md).

---

## 2026-06-25 — OQ-182 minted: revive + validate the dormant HAC trajectory-mining subsystem (cheap tier)
**Files:** prolog/context_profile_mining.pl, prolog/config.pl, prolog/isomorphism_engine.pl, prolog/constraint_bridge.pl, prolog/report_generator.pl, ISSUES.md, audits/2026-06-25_oq182_trajectory_revive/
**Tier:** landed

OQ-182 minted — cheap tier of the trajectory-revive plan (`~/.claude/plans/fancy-splashing-pancake.md`; the plan's "OQ-180" label was already taken by the OQ-51 build, commit `cef5dc6e`). C-prov PASS on testsets/ (witnessed, `c_prov_runtime.log`): `trajectory_run/2` (97 trajectories → 11 families, 448 twins) leaves both `classify_at_time_*` globals UNSET — no imputed BaseX coupling; positive control sensitive, but note the OQ-178 trap hit live: the control only proves sensitivity when fed a Time ON the constraint's authored grid. C-prov re-runs on kernel_v1 in the spend tier.
Fork verdict: `context_profile_mining:cross_domain_twins/3` is canonical; `isomorphism_engine.pl` is a loaded-but-non-executing Pattern-2 fork (all callers dead; positive-controlled grep) — NOT deleted, see `design_gaps.md` GAP-20. Spend tier (C0/C1/C2/C3/C-null, gate flip) operator-gated. Audit: `audits/2026-06-25_oq182_trajectory_revive/`.

## 2026-06-25 — OQ-51 main build: `unknown` is N/A on the canonical sheaf/H1 path (commits `f8ae0c9c` + `15cca7ed`)
**Files:** prolog/grothendieck_cohomology.pl, prolog/sheaf_analysis.pl, prolog/json_report.pl, prolog/product_site_export.pl, python/shared/schemas.py, python/shared/loader.py, python/w1_sheaf_join.py, python/enhanced_report.py, python/orbit_characterization.py, python/run_drift_mismatch.py, python/sweeps/epsilon_sensitivity.py, python/sweeps/range_sweep.py, python/sweeps/product_site_delta_sweep.py
**Tier:** tripwire

OQ-51 main build (commits `f8ae0c9c` + `15cca7ed`; the cs_kernel_comparison site was `f456896b`):
`unknown` is N/A — `h1_band` NULLABLE (null = undetermined, <2 real seats), `sheaf_status` gains
`undetermined` via two routes (`sheaf_undetermined_reason`); partition manifest⟺h1>0,
genuine/fragile⟹h1==0, undetermined⟹h1∈{null,0}. All standing tripwires PROMOTED to CLAUDE.md
Architecture Invariants (OQ-51 block); the maxent/arakelov route-2 ordering hazard is carried by
`docs/technical/sheaf_status_maxent_ordering.md` + `tests/test_sheaf_na.pl` + w1_sheaf_join
Control 2b. Witness: test_sheaf_na 10/10; live route-1=15, route-2 dormant; 0 partition violations
on haiku(960)/flash(960)/kernel_v1(1106); branch `oq51-sheaf-na-canonical`. Residuals: OQ-180,
OQ-181.

---

## 2026-06-25 — fix: OQ-57-class wrong-qualifier in the dormant trajectory-mining path (commit `fc9b4688`)
**Files:** prolog/context_profile_mining.pl, prolog/check_stack.pl
**Tier:** landed

Fixed the OQ-57-class rotted qualifier in the dormant trajectory-mining path (commit `fc9b4688`, surfaced during the OQ-16 rename, rename-independent): `standard_contexts/1` called `dirac_classification:standard_context/1`, deleted 2026-06-02 (`dirac_classification.pl:115`) — re-qualified to `drl_core:standard_context/1` (identical 4-context generator, verified). Witness: the report generator on run_pipeline's exact load chain now exits 0 producing a 135-line report (was crash → empty); production unchanged (`trajectory_enabled=0`).
Why unnoticed: `context_profile_mining.pl` is NOT loaded by `[stack]`, so `check_stack.pl` never saw it. Gap closed (commit `a82d7ed0`): check_stack now loads the trajectory chain faithfully — positive-controlled, baseline unchanged (same 5 known undefineds); honest boundary recorded in-file (other standalone report chains remain uncovered). Validating/reviving the subsystem became the OQ-182 arc.

---

## 2026-06-25 — OQ-16 RESOLVED: temporal vocabulary rename pass (name-only, 5 renames, 3 commits)
**Files:** prolog/metric_drift_events.pl, prolog/metric_drift_report.pl, prolog/context_profile_mining.pl, prolog/context_profile_report.pl, prolog/network_dynamics.pl, prolog/stack.pl, prolog/drl_lifecycle.pl, prolog/transition_paths.pl, prolog/cs_pattern_detection.pl, prolog/cache_registry.pl, python/run_pipeline.py, scripts/pipeline_dashboard.sh, ISSUES.md
**Tier:** landed

OQ-16 RESOLVED: name-only rename pass (no logic/threshold moved), 5 renames in 3 commits — `0a204af1` (`detect_network_drift/3` → `detect_network_contamination/3`), `1d861cee` (file+module renames drift_events→metric_drift_events, drift_report→metric_drift_report, trajectory_mining→context_profile_mining, trajectory_report→context_profile_report + output path `context_profile_report.md`), `1bcc07c5` (doc code-pointer tokens); doc-scope refinement `76eae0c1` (4 dated recon/essay docs keep bodies as dated records + per-doc end-notes); close-out `fb45c0e3`. Operator ruling: `metric_*` over `dr_*`.
Deliberately out of scope (logged): JSON output field `drift_events`, internal `run_trajectory_report`, doc filenames. Final-grep exclusion list recorded (full entry in git history): remaining old-token hits in the drift_events JSON surface, the 4 historical docs, and verbatim review transcripts are intentional-preserved, not missed renames. Witness: `[stack]` loads, check_stack clean, full run_pipeline exit 0 writing the renamed path. Side-finding (fixed separately, `fc9b4688`/`a82d7ed0`): the dangling `dirac_classification:standard_context/1` call — see the entry above + `swipl_load_path_and_probe_gotchas.md` §1. Pass interleaved with concurrent instances on main; outcomes converged (multi-writer hazard per CLAUDE.md).

---

## 2026-06-25 — OQ-39 RESOLVED: scaffold rising-suppression gets a COMMENTARY verdict (rows 14–18 disposed)
**Files:** prolog/cs_pattern_detection.pl, prolog/tests/test_oq39_scaffold_escalation.pl, ISSUES.md
**Tier:** tripwire

OQ-39 row 14 resolved by COMMENTARY, not gate-vs-drop (operator ruling): new `cs_verdict(C,
scaffold_suppression_escalating)` (commentary-grade, annotate-only) fires on a scaffold
certification + rising authored suppression series — 14 live firings witnessed (independent probe
agrees); cross-leg rising:falling ≈ 5–6:1, i.e. the generation prompt's own suppression-declines
rule is systematically not honored (strengthens the commentary case). Rows 15–18 closed (no
validator / enforcer exists via `coordination_dead/1` / diagnostic-only / linter surface). The
clause placement/cut gotcha (an orthogonally-gated cs_verdict clause MUST be FIRST + `once/1`, no
trailing `!`) is covered in-code at `cs_pattern_detection.pl` (~:200) + the cut-regression control
in `tests/test_oq39_scaffold_escalation.pl`; `metric_trend/3` is time-independent, moot to OQ-178.

## 2026-06-25 — OQ-178/179 SUPERSEDED/RESOLVED: cs_kernel_divergence reverts to static `dr_type/3` (time-neutral)
**Files:** prolog/cs_kernel_registry.pl, prolog/json_report.pl, ISSUES.md
**Tier:** tripwire

`cs_kernel_divergence/4` + the `compare_kernel_readings/3` JOIN reverted to static `dr_type/3`
(commit `5b069ae1`, reverting the interim OQ-178 probe-fix `9fde36c9`): a `cs_*` cross-reading
comparator's moving axis is reading, NOT time — never wire it to `measurement/5`/
`classify_at_time` (latest-snapshot reads a collapsing constraint at its terminus;
unknown==unknown masks real divergence). NOT promoted — the warning is covered at the edit site in
the `cs_kernel_registry.pl` header. Witness: live divergence 16→18 genuine pairs; twins
corroborate (haiku 861→893, flash 813→846); zero unknown-pairings (the OQ-37 artifact did not
occur). OQ-179 closed mis-premised, its DR-axis observation re-homed to the DR temporal subsystem
(OQ-110 family); the OQ-105 BC-encoding fold is moot for this path.

---

## 2026-06-25 — OQ-51 build-extension RESOLVED: `unknown` is N/A in cs_kernel_comparison (trichotomy + divergence enumeration)
**Files:** prolog/cs_kernel_registry.pl, prolog/json_report.pl, python/enhanced_report.py, prolog/tests/test_cs_kernel_registry.pl
**Tier:** landed

Applied OQ-51's N/A rule (`unknown` = not-agree, not-diverge) to `cs_kernel_comparison` — the site the original build never enumerated (OQ-178 audit: all-unknown contexts scored `agree(unknown)`, inflating robustness). Verdict trichotomy `ctx_reading_verdict/2` agree/diverge/undetermined each carrying NUnk; LENIENT operator ruling (≥2 real readings ⇒ verdict over the reals); `cs_kernel_divergence/4` + `pair_reading_agreement/7` require BOTH types real via shared `is_real_type/1` — load-bearing for the join invariant Σ DivergeN == #cs_kernel_divergence, never refactor back to bare `\=`; Jaccard = null when no both-real context; JSON gains divergent/undetermined/abstaining_context_count + `divergence_patterns`; report renders the enumeration.
Witnessed: unit suite 20/20 (6 synthetic N/A controls + join invariant), partition invariant 9/9, `cs_kernel_divergence_count` 20→16 (actinide's only "divergence" was unknown-vs-real). Two silent footguns fixed (`~6f` threw on null Jaccard aborting the whole JSON write; `agree(_)` arity fail-match → RobustN=0).
Do not misread a no-op diff: the OQ-178 all-unknown inflation case fires on 0 serialized kernels (witnessed by the synthetic control + 13 non-serialized singletons excluded by the `L>=2` filter, `json_report.pl:1734`); the live serialized effect is the abstention-tolerant RISE (performance_legitimacy robust 21→147 — the ruling applied). Join invariant holds 9/9 live (the plan's 42/42 was the haiku twin). Scope: this surface only; the original OQ-51 `count_disagreeing_pairs`/`sheaf_status`/H1 sites stayed OQ-51's separate item. Console/OQ-119 count drops expected.

## 2026-06-24 — OQ-37..41 census Pass 1: 2 strips landed; OQ-41 BaseX=0.5 is off-grid, not absence; OQ-178 minted
**Files:** prolog/data_validation.pl, prolog/drl_composition.pl, prolog/cs_kernel_registry.pl, ISSUES.md, CLAUDE.md, audits/2026-06-24_oq41_basex_t0/
**Tier:** correction-key

Census Pass 1 (behavior-preserving strips, commit `1eacd2fc`): vacuous
`resistance_to_change`-keyed piton sub-check (OQ-90 supersession) + `predict_transformation/3`
stripped (orphaned helpers → OQ-38 candidates). Correction-key: the temporal path is LIVE, not
dormant — `classify_at_time` is consumed at Time=0 by cs_kernel_registry (+
temporal_residual/boltzmann_compliance/drl_core), and the OQ-41 BaseX=0.5 site is OFF-GRID
PROBING, not absence: fail-closing (the OQ-44 reflex, attempted then reverted) erased a real
snare-vs-scaffold divergence. Fixed via OQ-178 (`9fde36c9`, per-reading latest authored time;
divergence 17→20, invariant 42/42); trajectory successor OQ-179; OQ-39 row 14 reopened; the OQ-51
build-extension logged. The false-identical pipeline-diff tripwire (gate aborts before rewrite) is
PROMOTED to CLAUDE.md Running the System. Audit: `audits/2026-06-24_oq41_basex_t0/`.

---

## 2026-06-23 — OQ-15 RESOLVED (core): cross-axis taint guard LANDED, Phase 2 ruled policed-in-place
**Files:** prolog/check_axis_boundary.pl, prolog/axis_boundary_allowlist.txt, python/check_axis_boundary.py, python/run_pipeline.py, prolog/tests/axis_boundary_ctl_run1.pl, prolog/tests/axis_boundary_ctl_run2.pl, prolog/tests/axis_boundary_ctl_payload_widen.pl, prolog/tests/axis_boundary_ctl_nonbridge_seam.pl, scripts/gate.sh, ISSUES.md, docs/design/design_gaps.md
**Tier:** landed

OQ-15 core RESOLVED (closes GAP-12; v8 §8 item 1 / OQ-135 priority-1): static cross-axis reachability
guard (`check_axis_boundary.pl` + `axis_boundary_allowlist.txt`) wired into `scripts/gate.sh` + `run_pipeline.py`;
8 boundary edges censused, exactly one committer→observer `influences` bridge confirmed; Phase 2 RULED
policed-in-place, v7 synthesis PRESERVED (trigger: a SECOND bridge fires the guard RED). Commits `c6fe7edb`
(Phase 0a/0b) + `fd1ee561` (guard); witnesses `audits/2026-06-23_oq15_crossaxis_witnesses/` (incl.
`bc_rewitness.txt`). Bundled OQ-15 ↔ OQ-135.

---

## 2026-06-23 — OQ-06 RESOLVED: off-case fixtures witnessed for cs_drift_unacknowledged / cs_axiom_foreclosed
**Files:** prolog/cs_pattern_detection.pl, prolog/cs_axiom_engine.pl, prolog/narrative_ontology.pl, ISSUES.md
**Tier:** correction-key

All four off-case conjuncts witnessed in BOTH directions (two-sided planted controls per corpus +
a transient matched-pair matrix; evidence `audits/2026-06-23_oq06_offcase_fixtures/`). Carried:
the real definitions are `cs_pattern_detection.pl:412–416` and `cs_axiom_engine.pl:137–141`
(ISSUES stale-Files fixed in place); `cs_axiom/3` is multifile-but-STATIC (a probe assert needs a
dynamic declaration — fails LOUD, stays history); drift-C3 is a structural absence (no synthetic
fixture belongs in testsets/); sequential multi-corpus scans must be one-corpus-per-process.
Promotion test applied in-entry: nothing promoted (loud/local).

## 2026-06-23 — OQ-10 RESOLVED: reading-robustness as first-class report output (+ OQ-176 spawned)
**Files:** prolog/cs_kernel_registry.pl, prolog/json_report.pl, python/enhanced_report.py, prolog/tests/test_cs_kernel_registry.pl, ISSUES.md
**Tier:** landed

OQ-10 RESOLVED: `compare_kernel_readings/3` + `reading_robustness` object in `pipeline_output.json` +
`enhanced_report` kernel-reading section; witnessed on twin `end_of_life_decision_authority` (156 ctx → 73
robust / 83 specific, Jaccard 0.63/0.53/0.31; two-sided control passed). Commit `d2cb9bb7`. Verdict tokens
and field names SUPERSEDED 2026-06-25 by the OQ-51 trichotomy (see that entry). OQ-176 spawned
(`cohomological_obstruction/3` returns H1=0 for an ABSENT constraint — Pattern-5, logged not patched).

---

## 2026-06-23 — OQ-112 RESOLVED (close-out): arc is latent-hardening, structurally latent across all three live legs
**Files:** ISSUES.md, audits/2026-06-23_oq112_closeout/
**Tier:** landed

OQ-112 RESOLVED (close-out, no engine edits): only item 1 touched live output (13/92 abductive
`agrees`→`unavailable`, headline-neutral); items 2/4/7 latent-hardened; items 3/5/6/8 declared-not-landed
(fix-shapes recorded). Masking is STRUCTURAL — 0 live bites on all three legs (testsets/haiku/flash);
archives not swept (declared boundary, OQ-89 pattern). Two reusable tripwires (guard-count over-reports a
Pattern-6 firing; latent-on-92 ≠ latent engine-wide) in `audits/2026-06-23_oq112_closeout/`.

---

## 2026-06-23 — OQ-112 item 4 RESOLVED (Round 3, Commit 1 alone): maxent-local accessors fail-closed; Commits 2/3 falsified
**Files:** prolog/maxent_classifier.pl, docs/design/design_gaps.md, ISSUES.md, audits/2026-06-23_oq112_round3/
**Tier:** landed

OQ-112 item 4 RESOLVED (Commit 1 alone): the four maxent-local accessors return `unknown` on metric absence
instead of fabricated `0.0` (+ `number/1` guard in `maxent_threshold_proximity/4`); blast radius contained to
`maxent_classifier.pl`; LATENT on 92 (0 sentinels live — not a live catch). Round 0 falsified Commit 2 (loud
throw; item-2 gate already floors it) and Commit 3 (dissolved into 1; `maxent_boundary_analysis` → GAP-19 in
`design_gaps.md`). Evidence: `audits/2026-06-23_oq112_round3/`; Round-4 gate installed in the ISSUES OQ-112 entry.

---

## 2026-06-23 — OQ-112 item 7 RESOLVED → ROUND 2 COMPLETE: wasserstein incomparable-mass provenance tokens
**Files:** prolog/json_report.pl, python/shared/schemas.py, ISSUES.md, audits/2026-06-22_oq112_round2/
**Tier:** landed

OQ-112 item 7 RESOLVED → ROUND 2 COMPLETE: `json_report.pl:438–442` three-states-into-`0.0` collapse replaced
by `wm_token/3`/`wm_emit/3` (float | `null` | `"errored"`, + unbound-M fourth-state guard); output-identical on
the live 92 (344/344 cells genuine float; absent/errored arms 0-firing) — contract widening forced-witnessed,
live-UNEXERCISED; `schemas.py:228` widened in-comment only; out-of-repo float readers unwitnessed. Witnesses:
`audits/2026-06-22_oq112_round2/` (4-state controls; item-7-isolated diff at HEAD `a5593f7`; schema validation 0 errors).

---

## 2026-06-23 — OQ-112 item 2 RESOLVED: completion-witness-or-fail-closed gate (maxent stages)
**Files:** prolog/diagnostic_summary.pl, prolog/json_report.pl, prolog/maxent_classifier.pl, AGENTS.md, ISSUES.md, audits/2026-06-22_oq112_round2/
**Tier:** landed

OQ-112 item 2 RESOLVED: completion-witness-or-fail-closed gate for maxent stages — distinct
`maxent_indexed_run_info/3` completion fact, `maxent_attempted/1` + `maxent_void_alerts/1` fail-closed in
`verdict_join` (yellow/moderate, operator ruling), absorbers widened so a stage FAILURE continues the run.
Commits `d69d5d39`/`4ee4ce08`/`0ef5bf6d`; matrix + witnesses `audits/2026-06-22_oq112_round2/` (GATE.md).
Forced-witnessed, live-UNEXERCISED (0/92 voided) — do not cite as "verified live on 92"; two falsifiers named.
Invariant promoted to AGENTS.md ("completion-witness-or-fail-closed").

## 2026-06-22 — OQ-112 item-1 (C4a) RESOLVED: diagnostic_summary data-absence else-branches fail closed
**Files:** prolog/diagnostic_summary.pl, ISSUES.md, audits/2026-06-22_oq112_round1/
**Tier:** landed

OQ-112 item-1 (C4a) RESOLVED: the 13 `; Signal = agrees` else-branches in `diagnostic_summary.pl` sorted 10
sound / 3 defects; `:198`/`:212`/`:163` `agrees`→`unavailable` (commit `4e6cf6e9`). Only `:198`
(probe_abductive) is LIVE — 13/92 constraints with no `abd_triggers` fact no longer count as agreement;
output-changing at the agreements list, HEADLINE-NEUTRAL (witness `probe_before.tsv`/`probe_after.tsv`,
`audits/2026-06-22_oq112_round1/`). Tripwire kept: a missing `abductive_data.json` used to read as universal
agreement (Python side already split absence at `enrich_pipeline_json.py:164–169`). Items 2–8 staged in ISSUES.md.

## 2026-06-22 — OQ-20 + OQ-174 RESOLVED: DR baseline code/data diff (PERTURBED, stable core)
**Files:** ISSUES.md, prolog/json_report.pl, prolog/drl_purity_network.pl, python/audits/oq20_strip_cs.py, python/audits/oq20_dr_diff.py, python/audits/oq20_make_rekey.py, python/audits/oq20_analyze.py, audits/2026-06-22_oq20_dr_baseline_diff/
**Tier:** correction-key

Corpus-fixed / code-varied diff, tag `v3-dev-baseline` (`3e75f90b`) vs HEAD via run_json_report
only (method + controls: `audits/2026-06-22_oq20_dr_baseline_diff/WRITEUP.md`). OQ-20 = PERTURBED,
replicated: the priority-cascade classification is BYTE-STABLE; MaxEnt `maxent_top_type` is NOT
(29%/73% flips, concentrated `tangled_rope→snare` → OQ-175); `gaps` list→null is the OQ-109 B3
coverage bit, not a regression; noise floor positive-controlled empty. Cite-keys: the original
checkout-and-byte-diff mechanism is CONFOUNDED (the tag swaps the corpus); the id relabeling is
commit `801390a5`, not the UUID migration; the filename≠in-file-id null-DR-output tripwire is
PROMOTED to CLAUDE.md Critical Distinctions. OQ-174 RESOLVED benign carve-out:
`contamination_network` reads the AUTHORED `cs_reading_relation` fact — shared-input dependency,
not detection-dependence; Theorem 7 intact.

---

## 2026-06-21 — OQ-35 RESOLVED: wiring-gap census rows 1–6 adjudicated (cruft-vs-wire)
**Files:** ISSUES.md, docs/design/design_gaps.md, prolog/probe_oq35_field_counterfactual.pl, python/audits/oq35_field_counterfactual.py, prolog/narrative_ontology.pl, audits/2026-06-21_oq35_field_counterfactual/
**Tier:** correction-key

Six authored-field wiring gaps adjudicated
(`audits/2026-06-21_oq35_field_counterfactual/writeup.md`). Rows 2–3
`accessibility_collapse`/`resistance`: RETAIN, load-bearing — the 2026-05-31 "cosmetic" census
REVERSED (post-OQ-128/OQ-138 routing they move the signature/verdict/alerts/grade observable, not
`dr_type`; never cite "cosmetic" for these). Row 1 `is_mandatrophy_resolved/1`: dead facts
STRIPPED diff-proven; its dangling consumer surface → `design_gaps.md` GAP-18. Row 4
`cs_reference_frame/2`: RETAIN on the OQ-133 bet (GAP-17; corrects OQ-38's stale "confirmed dead"
— `json_report.pl:590` is a real read site). Rows 5–6 by-design. No engine behavior changed.

## 2026-06-21 — OQ-173 RESOLVED: MaxEnt signature-override boost made seat-aware (OQ-138 maxent residual)
**Files:** prolog/maxent_classifier.pl, prolog/load_warning_allowlist.txt, ISSUES.md, docs/design/design_gaps.md, docs/technical/signature_detection_wiring.md, audits/2026-06-21_maxent_seat_aware/FINDINGS.md
**Tier:** landed

OQ-173 RESOLVED: `apply_override_for_sig/3→/4` (maxent_classifier.pl:318) made seat-aware — routed seats
(`fcr_routed/1`, `constructed_routed/1`) skip the MaxEnt boost. Witness (`audits/2026-06-21_maxent_seat_aware/`
diff_witness.out + FINDINGS.md): exactly the 12 routed seats revert to raw, 0 non-routed move, 1 categorical
flip (`shinbutsu`), 0 `verdict_join` changes; 21-corpus sweep `routed_STILL_boosted=0` (original_v5 PARTIAL,
pre-existing failure). Premise refined: the ×3 boost never flips a CLASSICAL top — manufacturing was
classical-mass + the indexed top. Future-conversion recipe: `signature_detection_wiring.md` §4.

## 2026-06-21 — OQ-138 constructed-3 sub-part RESOLVED: claim-discriminant conversion (keeps #2's floor)
**Files:** prolog/signature_detection.pl, prolog/abductive_helpers.pl, ISSUES.md, AGENTS.md, audits/2026-06-21_oq138_fsm_route_conversion/CONSTRUCTED3_FINDINGS.md
**Tier:** landed

OQ-138 constructed-3 RESOLVED: the 3 live `constructed_high_extraction` unknown→snare seats routed to honest
`unknown`; NEW claim discriminant (mountain claim→severe, else→informational) keeps #2's RED floor — kill
condition MET (institutional_trust_erosion byte-identical RED; 47 inert + non-constructed byte-identical;
5-corpus mountain-routed→severe holds). `constructed_routed`/`fcr_routed` keyed on the UNBOUND cascade winner
(caught `superheavy_decay`). Maxent residual (`maxent_classifier:341` boost flips #1/#3 maxent_top) benign,
tracked as shared GAP. validation_suite 92/0/0. Full: `audits/2026-06-21_oq138_fsm_route_conversion/CONSTRUCTED3_FINDINGS.md`.

## 2026-06-21 — OQ-138 FCR-9 sub-part RESOLVED: false_ci_rope SEAT-AWARE conversion (template didn't transfer)
**Files:** prolog/signature_detection.pl, prolog/abductive_helpers.pl, prolog/diagnostic_summary.pl, ISSUES.md, AGENTS.md, audits/2026-06-21_oq138_fsm_route_conversion/FCR9_FINDINGS.md
**Tier:** landed

OQ-138 FCR-9 RESOLVED: `false_ci_rope` is SEAT-SPLIT (9 routed / 3 piton / 13 inert) so the FSM signature-level
template did NOT transfer — built seat-aware: `fcr_routed/1` keyed on dispatch gates + the dr_type OUTCOME
(the metric proxy diverged on 2 haiku + 4 flash seats, caught by the 5-corpus sweep); `seat_overrides/2`
threaded through diagnostic_summary. 9 seats route tangled_rope→scaffold/snare (6 verdicts change); piton-3 +
13 inert + non-FCR byte-identical; statutory_debt yellow→red via the maxent ensemble (Position-A, OQ-90 not
relitigated). Residual: maxent FCR boost (maxent_classifier:331) signature-level, logged. Full:
`audits/2026-06-21_oq138_fsm_route_conversion/FCR9_FINDINGS.md`.

## 2026-06-21 — OQ-138 FSM sub-part RESOLVED: false_summit_mountain converted RECLASSIFY→ROUTE; routed false-summits read RED
**Files:** prolog/signature_detection.pl, prolog/abductive_helpers.pl, prolog/config.pl, ISSUES.md, AGENTS.md, docs/technical/signature_detection_wiring.md, audits/2026-06-21_oq138_fsm_route_conversion/
**Tier:** landed

OQ-138 FSM RESOLVED: `false_summit_mountain` no longer overwrites `dr_type` (config
`false_summit_override_target`; victim-discriminant severity via `converted_signature/1` +
`signature_diagnostic_severity/3`; FSM removed from `known_override_signature/1`/`override_target/2`).
Full-pipeline diff: only the 3 live FSM seats change, 89 byte-identical (`PIPELINE_OLD.txt`/`PIPELINE_NEW.txt`);
verdict goes yellow→RED, ruled Position A (red is honest — 82 FSM seats across 5 corpora all carry the unmasked
dirac/cohomology tensions); protein_anabolic_resistance keeps `correction` via the discriminant. OQ-138 stays
partial (FCR/constructed/CI-rope OPEN; FNL deferred OQ-70). Full: `audits/2026-06-21_oq138_fsm_route_conversion/FINDINGS.md`.

## 2026-06-21 — OQ-119 RESOLVED: feeding moves the verdict layer, committer invariant (Theorem-7); + the cs_-facts generator tripwire
**Files:** ISSUES.md, agent/cohort_replicate_batch.py, agent/generate_kernel_corpus.py, python/audits/oq119_spend_driver.py, python/audits/oq119_analyze.py, prolog/export_oq119_corpus_join.pl, audits/2026-06-21_oq119/, audits/2026-06-21_oq119_gate0/
**Tier:** tripwire

Tripwire (carried in ISSUES OQ-119's resolution + `bulk_corpus_generation.md`): the single-story
generation path (`cohort_replicate_batch.py`/`build_prompt_parts`) authors NO `cs_` facts
(witnessed `audits/2026-06-13_oq117_within_arm_proxy/fed_arm/`); the committer/CS axis exists only
on the kernel-generation path — a fed/withheld or perturbation experiment needing it MUST use
kernel-regen, else it silently measures ≤2.5 axes; GEN_MODEL Haiku intermittently drops
`stakeholders[]` (the OQ-149 gate fires loud) — override to Sonnet for precision spends. Result
(`audits/2026-06-21_oq119/WRITEUP.md` + `audits/2026-06-21_oq119_gate0/`): feeding moves the
DIAGNOSTIC VERDICT layer (4/5 kernels, FNL commentary→correction) and leaves the COMMITTER
obstruction/divergence INVARIANT 0/5 (Theorem-7 measured, not assumed); committer generation-noise
routed to OQ-149. Correction-key: the schema's mountain no-parties `stakeholders` exemption
(`allOf[0]`, `becd0f87`, OQ-83) is DELIBERATE — never tighten it to rescue a weak generator.

## 2026-06-20 — OQ-71 depth-lineage: Phase A closes the design question (mitigated, no spend)
**Files:** ISSUES.md, docs/design/a_hypothesis_about_corpus_size.md, python/audits/oq71_a2_richness_alldims.py, audits/2026-06-04_oq71_depth_lineage/, python/build_lineage_seeds.py, agent/generate_kernel_corpus.py
**Tier:** correction-key

Phase A (zero-spend, read-only) closed the design question → OQ-71 MITIGATED: the kernel-nesting
relationship never reaches the Haiku generator (deliberate fork in `build_lineage_seeds.py`; the
breadth-arm reading-(a) is a provable no-op, so branch 1 was never in the experiment). Claim
widths: the 1.5× excess is the authorship-BUNDLE (Opus identity and/or lineage-structured
authoring, undistinguished), not generator-visible parent-nesting; `sibling_reading_ids` co-
channel bounded; "156>118" is color. A2 closed all 5 dims (joint excess +38.7, positive-
controlled; `audits/2026-06-04_oq71_depth_lineage/a2_richness_alldims_results.json`). Watch-out:
`outputs/completion_seeds/never_generated_seeds.json` DRIFTED 2026-06-13 —
`control_membership.json` is the durable authority. Graduation (flat Opus seeds) deferred;
construct-validity gap → OQ-171 (the SCOPE path is untested — do not read mitigated as "§3
tested").

## 2026-06-20 — OQ-69 research-frontier ledger DRAINED → OQ-154–170; OQ-69 closed
**Files:** ISSUES.md, issues/INDEX.md, issues/INDEX.json, CLAUDE.md, audits/2026-06-20_oq69_ledger_drain/
**Tier:** landed

OQ-69 (a backlog ledger, Ω_P) DRAINED into 17 new OQs (OQ-154–170; OQ-170 `blocked_on` OQ-160; prior
check_stack item already → OQ-142–145) and closed resolved with a provenance map; no engine code changed.
Two operator rulings (cluster F/G split; distinct-within-band priorities, all 17 provisional). Corrections:
priority parser accepts 1–99 (omega_resolver.py:69); δ (OQ-162) is live-but-zeroed, not unwired; close-vs-keep
ruled from `omega_resolver.py:244–258`. Witnesses (issues_status 170/0, omega check + selftest 10/10, menu
arrival/departure incl. control OQ-63, gate GREEN) + δ probe: `audits/2026-06-20_oq69_ledger_drain/`.

## 2026-06-20 — OQ-58 cross-corpus census, non-gating linter wired, three-leg/beta corpus ruling
**Files:** python/run_pipeline.py, python/audits/reading_reference_linter.py, agent/generate_kernel_corpus.py, ISSUES.md, docs/design/design_gaps.md, CLAUDE.md, audits/2026-06-20_oq58_cross_corpus_incompleteness/
**Tier:** tripwire

OQ-58 re-measured post-reset; referential-integrity linter wired as a non-gating `reading_linter`
step in run_pipeline (commits `1c5c97a7` code, `9532ffe4` docs). Census
(`audits/2026-06-20_oq58_cross_corpus_incompleteness/`): live 93.5% dangling is a SPARSITY
artifact (singleton working set); twins 3.7%/2.3%, kernel_v1 4.8%; GAP-07 split answer (rate
bounded ~2–5%; defensible id≥2 ~40 within-lineage, NOT tri-lineage). Regime swap witnessed in git:
`0ccc03cf` moved the 960-file rebuild OUT to the twins — the clobber fear is falsified. The three-
leg/beta-posture ruling is PROMOTED to CLAUDE.md Critical Distinctions (now the FIVE LIVE LEGS
block). OQ-58 partial→mitigated, Priority 1→3; quarantine JSON is a per-run artifact, not the
backlog.

---

## 2026-06-20 — grid-diet display: one-informative-line-when-absent + stale "unauthorable" fixed (OQ-93)
**Files:** prolog/report_generator.pl, prolog/data_repair.pl
**Tier:** landed

Two OQ-93 grid-display fixes: fully-absent grids (0/32) now print ONE plain informative line (supersedes the
same-day `[CONDITIONAL]`-token form, commit `5c23830e`; OQ-98 ruling 1 preserved for PARTIAL grids), and the
stale `data_repair.pl:356`/`:291` "unauthorable" message reworded (grid is opt-in by story focus). Hinge
witnessed: `grid_provenance` reaches `pipeline_output.json` (86/92), so display trimming cannot drop
provenance. STILL OPEN: `assemble_report` embeds ~12 grid-absent DEV-preamble lines in the model-facing .md —
decluttering pending operator go (sibling: `intent_engine.pl:75`).

---

## 2026-06-20 — OQ-56 + OQ-53 closed: canonical cross-kernel reading-stance vocabulary ruled
**Files:** python/orbit_operator.py, docs/design/design_discipline.md, ISSUES.md
**Tier:** landed

OQ-56 RESOLVED (Ω_P ruling): canonical cross-kernel vocabulary = the two Tier-1 draw-robust keys
`observer_signature` (0.722) + `obstruction_class` (0.734), made a checked fact (`CANONICAL_VOCABULARY` +
per-record `canonical` flag in `orbit_operator.py`); kill condition recorded NOT armed (manual reopen check);
seat owned in `design_discipline.md` §0.1. Headline Ω_E: the semantic-stance transpose is
foreclosed-as-draw-robust (`seat_role_vector` 0.245, model-relative). OQ-53 transpose leg resolved
(a-restricted): `constructed_high_extraction` spans 25 multi-reading kernels, `false_ci_rope` 11. Consumer
wired: the report `Signature:` line carries the canonical/twin-agreement tag via `orbit_operator.KEY_META`
(`enhanced_report.py:_signature_robustness_tag`).

---

## 2026-06-20 — orbit regeneration wired into the pipeline (was a manual pre-step; OQ-29 follow-up)
**Files:** python/run_pipeline.py, python/sweeps/regenerate_orbits.py
**Tier:** landed

`regenerate_orbits.py` wired into `run_pipeline.py` as sequential Phase 1b (operator ruling 2026-06-20:
regen every run — ~1.3s beats the recurring stale-orbits error); `manifest_inject`'s corpus_hash check kept as
the fail-closed backstop (OQ-29 Thread-C guard unchanged). Subprocess (the script `sys.exit()`s); sequential
to avoid racing the parallel Phase-2 analyses. Witness: pipeline 0 errors (was 1), `regenerate_orbits ok
[1.3s]`. Caveat: always exports the DEFAULT `testsets/` corpus.

## 2026-06-20 — within-kernel trifurcation router built + wired (OQ-55 resolved; OQ-53 within-kernel leg closed)
**Files:** prolog/cs_trifurcation.pl, prolog/json_report.pl, prolog/tests/test_cs_trifurcation.pl, prolog/stack.pl, ISSUES.md
**Tier:** landed

OQ-55 RESOLVED / OQ-53 within-kernel leg closed: new `cs_trifurcation.pl` (`cs_reading_trifurcation/3`)
routes within-kernel reading disagreement into the `debugging_philosophy.md` §6 trifurcation (Type A/B/C;
`unknown` fail-closed; singleton no-verdict); commentary-grade, serialized as `reading_trifurcation` in
`cs_kernel_comparison` and rendered by `enhanced_report.py`. Witnesses: `test_cs_trifurcation.pl` 8/8 (incl.
single-bit drift-ack discriminator + cross-kernel-leak control); live corpus all 9 multi-reading kernels
non-null (type_a×5, type_b×1, type_c×2, unknown×1). Re-scope ruling: the OQ-56 edge dropped (input-boundary
trace is the witness); transpose leg stays `blocked_on OQ-56`. Pre-existing `manifest_inject` staleness error
orthogonal (OQ-29).

## 2026-06-20 — kernel/reading orbit operator built + wired (OQ-150/OQ-53 Phase 3)
**Files:** python/orbit_operator.py, prolog/kernel_orbit_export.pl, python/run_pipeline.py, outputs/reading_orbits.json, outputs/kernel_orbits.json
**Tier:** landed

Cross-kernel orbit operator built + wired (commit `0c488468`): `orbit_operator.py` joins
`pipeline_output.json` (6 keys) + `kernel_obstruction.json` (from `kernel_orbit_export.pl`) →
`outputs/{reading,kernel}_orbits.json`; wired into `run_pipeline.py` dependency-ordered, non-critical, with a
same-run fail-closed n_constraints guard (positive-controlled). Two tripwires: live output is sparse BY DESIGN
(~3 multi-reading kernels — use `--twin haiku` for real orbit populations); only Tier-1 keys
(observer-signature 0.722, obstruction-class 0.734) are draw-robust — never cite a Tier-2 orbit membership as
a stable finding.

## 2026-06-20 — orbit-key declarability: judge against the extraction baseline, NOT the permutation null
**Files:** audits/2026-06-20_kernel_reading_orbits/, ISSUES.md
**Tier:** correction-key

OQ-150 cross-twin orbit measurement (8 keys, haiku/flash n=960; controls pass incl. `claimed_type`
0.7208 and K1 reproducing the 2026-06-18 M3 0.134). Citation correction: clearing the permutation
`band95` means beats-random-labels, NOT declarable-as-vocabulary — judge against the extraction
baseline (~0.72, the substrate's own reproducibility); only `kernel-obstruction-class` (0.734) and
`observer-signature` (0.722) reproduce there; the other 6 are membership-fragile (0.13–0.57). Ω_E
findings: the committer axis is fragile FINE but reproducible COARSE (granularity governs
declarability); the apparatus orbit is gradient-orthogonal to observer (MI 0.063, Theorem 7).
OQ-56/OQ-53 operator picks were reserved (ruled in the 2026-06-20 OQ-56 entry). Commits
`b07e84f1`, `17dba90e`, `0fdc9d7a`; evidence `audits/2026-06-20_kernel_reading_orbits/`.

## 2026-06-19 — the orbits-staleness warning is EXPECTED after every c-orchestrator run (not a bug)
**Files:** python/run_pipeline.py, python/sweeps/regenerate_orbits.py, agent/c-orchestrator.py
**Tier:** history

The `manifest_inject` `check_orbits_corpus_hash` staleness error (`run_pipeline.py:1133`) is EXPECTED after
every c-orchestrator run — non-critical (42/43 steps OK), live classification unaffected (runs on
`orbit_data.json`). Run `python3 python/sweeps/regenerate_orbits.py` before any sweep needing
`product_site_orbits.json`. Operator ruling 2026-06-19: orbits DECOUPLED, regen on demand. Lineage: OQ-29.
(Superseded 2026-06-20: regeneration was wired into the pipeline as Phase 1b — see that entry.)

## 2026-06-19 — the engine's "H1" is a disagreement tally, not a cohomology rank (citation correction)
**Files:** prolog/grothendieck_cohomology.pl, ISSUES.md
**Tier:** correction-key

`cohomological_obstruction`'s H1 = `count_disagreeing_pairs`, by its own comment a "Cech 1-cocycle
proxy" — the count of disagreeing context-pairs over the 4-point site (range 0..6), NOT dim H¹ / a
Betti number (witness: [naturalized,snare,snare,snare] tallies 3; the Betti number of that star
graph is 0). H⁰ (global section) is legitimate; do not cite `H1`/`contextuality_fraction`
(=H1/6)/`sheaf_status` as cohomology results without the tally caveat (the code's own comment
carries it; a real Čech H¹ needs an overlapping cover — reading_diff's vantage alignment is the
candidate). Lineage: OQ-151, OQ-51.

## 2026-06-19 — schema: conditional stakeholder-coverage gate (the false-negative root cause)
**Files:** schemas/constraint_story_schema.json, prompts/constraint_story_generation_prompt_json.md
**Tier:** landed

OQ-149 root cause fixed: 423/466 haiku no-stakeholder stories had authored parties — the schema omitted
`stakeholders` from `required` and its description called it optional, contradicting the prompt prose
(diagnosis: `audits/2026-06-18_oq56_*`). Fix (commit `becd0f87`): CONDITIONAL `allOf` gate — non-empty
beneficiaries/victims ⇒ require `stakeholders` (minItems 1); a true no-party mountain stays EXEMPT.
Forward-only (existing corpus untouched); witnessed under Draft7 (example passes, example−stakeholders caught,
gravity exempt). Prompt-prose reinforcement is the operator's edit; the schema is the binding gate.

---

## 2026-06-19 — reading_diff un-stranded onto the live stakeholder-seat schema + stale test corpus
**Files:** prolog/reading_diff.pl, prolog/tests/test_reading_diff.pl, ISSUES.md
**Tier:** landed

reading_diff un-stranded (commit `01cff6a7`): `reading_cells/2` now UNIONS authored
`constraint_classification/3` (archives) with the live stakeholder-seat path (`stakeholder_context/3` +
`dr_type_for_stakeholder/3`) — haiku census went 0/0/954 vacuous → 136 binocular / 111 fragile / 707 MEASURED
coverage gaps; non-regressive on kernel_v1 (suite 10/10 with archive overlaid). Twin both-stakeholder pair
coverage 26% haiku / 61% flash → folds into OQ-149. Tripwire: `tests/test_reading_diff.pl` fixtures are
pre-reset westphalia — 7/10 FAIL on the default corpus; overlay `archives/datasets/kernel_v1` → 10/10
(stale-fixture repoint unfiled, candidate OQ). Filed under OQ-56 D1.

---

## 2026-06-18 — OQ-147 crash floor + OQ-148: classifications regression (corpus-wide producer break)
**Files:** python/audits/sheaf_audit.py, python/audits/tests/test_sheaf_audit.py, ISSUES.md
**Tier:** landed

OQ-147 RESOLVED (loud): `sheaf_audit.py:515` ZeroDivisionError on an empty working set fixed with one
`insufficient` predicate reused on three surfaces (JSON null rates + `verdict: insufficient_data`; the naive
0.0 fallback rejected as Pattern 5/6); fixture `python/audits/tests/test_sheaf_audit.py` 4/4 PASS; witnesses
pre-fix crash / post-fix exit 0. OQ-148 OPEN (the real bug): `pipeline_output.json` carries
`classifications: []` for all 80 constraints vs populated 2026-06-11 snapshots — a producer regression; the
quiet-consumer blast radius (~40 python files read the field) is OQ-148's spine and a candidate
Critical-Distinctions tripwire. Pointer: ISSUES.md OQ-147/OQ-148.

## 2026-06-18 — OQ-146: orbits metadata-key landmine — single-source `load_orbits_constraints`
**Files:** python/shared/loader.py, python/oracle_gap_analysis.py, python/game_theory_nash.py, python/sweeps/product_site_delta_sweep.py, python/sweeps/structural_config_sensitivity.py, python/tests/alt_power_transform_test.py, python/tests/alt_power_transform_test_3k.py, ISSUES.md
**Tier:** landed

OQ-146 RESOLVED: the OQ-29 top-level `corpus_hash` stamp crashed every consumer iterating
`product_site_orbits.json` keys as constraints (census with positive control → 6 exposed consumers). Fix: one
fail-loud `shared.loader.load_orbits_constraints` (partition-and-assert; `_ORBITS_METADATA_KEYS`; raises on any
unclassifiable top-level key); all 6 repointed (incl. the inline `7b5801f0` oracle_gap filter). Crash-over-drop
safe by producer construction (`product_site_export.pl:80–96` emits `contexts` unconditionally). Rule: never
raw `json.load`+`.items()` on orbits files; bump the metadata set AND the loader's hardcoded literal together.
Witnesses in ISSUES.md OQ-146; `sheaf_audit.py:515` out of scope (different class).

## 2026-06-18 — OQ-104: audit_citation_status.py built (standing checker, ungated)
**Files:** python/audit_citation_status.py, ISSUES.md, audits/2026-06-18_oq104_citation_checker/
**Tier:** landed

Built `python/audit_citation_status.py` (sibling of `issues_status.py`/`known_state_status.py`; NOT in
`scripts/gate.sh` until FP rate ruled): verifies audit-cited paths exist-and-tracked or allowlisted-ephemeral;
three WARN sublabels with distinct promote flags; a gitignored in-repo path is never allowlisted (it IS the
OQ-104 signature). Census: 1224 citations / 85 dirs; untracked-pending=35 (all `outputs/*`, operator ruled
leave-flagged non-gating); missing-pending-M=66, no live broken citation. Controls 23/23 + idempotence/
rot-sensitivity. Evidence: `audits/2026-06-18_oq104_citation_checker/FINDINGS.md`. OQ-104 stays open.

## 2026-06-18 — OQ-29 RESOLVED: corpus_hash single-sourced; 14 producers stamp; consumers fail-closed
**Files:** python/corpus_hash.py, python/run_pipeline.py, python/enhanced_report.py, python/sweeps/perturb.py, python/sweeps/census_sweep.py, python/sweeps/persistence_sweep.py, python/axiom_reachability.py, python/sweeps/epsilon_sensitivity.py, python/audits/metric_audit.py, python/audits/sheaf_audit.py, AGENTS.md, ISSUES.md
**Tier:** landed

OQ-29 RESOLVED: four silent-fork `_compute_corpus_hash` copies (Pattern 2) consolidated into
`python/corpus_hash.py` (identity witness: every path `d2b3ec9429f1`); 14 producers stamp (incl.
`persistence_sweep` + its `parents[2]`→`parents[1]` fix, and the 4 formerly scoped-out audit scripts);
consumers fail-closed (orbits presence→match upgrade; persistence/Fisher STALE surfacing, four-sided witness).
Commits `b6aefb5a`/`4ab980ff`/`7b016978`. Thread-D set-probe corrected the plan twice (only 2 clean deletes;
2 live write-only test producers kept). Convention promoted to AGENTS.md. Two pre-existing bugs surfaced, not
fixed here: `sheaf_audit.py:515`, `oracle_gap_analysis.py:143`.

## 2026-06-18 — OQ-115 RESOLVED: abductive_helpers phantom under [stack] fixed; check_stack back to 4-finding baseline
**Files:** prolog/stack.pl, prolog/signature_detection.pl, prolog/check_stack.pl, ISSUES.md (OQ-115, OQ-142/143/144/145)
**Tier:** landed

OQ-115 RESOLVED: the `abductive_helpers` phantom under bare `[stack]` (existence_error from
`signature_detection.pl:1624`) fixed by `:- use_module(abductive_helpers, []).` in `stack.pl`; Option 1
rejected by evidence (tighter import cycle than the in-file comment claimed; comment corrected). Class sweep
partitioned the remaining baseline findings (phantom × guarded × reachable) → OQ-142 parent +
OQ-143/144/145. OQ-145 RESOLVED same session: `drift_events.pl:175` wrong qualifier
`narrative_ontology:`→`domain_priors:` (witnessed THREW→SUCCEEDED_CLEAN, control-backed reachability).
check_stack baseline now 3 (was 4); OQ-143/144 remain annotate-only.

## 2026-06-18 — OQ-111 RESOLVED: dead data_repair omega bridge retired (zero-diff removal)
**Files:** prolog/data_repair.pl, ISSUES.md (OQ-111), docs/design/design_gaps.md (GAP-13)
**Tier:** landed

OQ-111 RESOLVED: `bridge_omega_variables_pure/3` keyed on the bare interval id vs `constraint_<id>` modules —
always imported zero omegas (Pattern 6; OQ-99's wrong-module twin). RETIRED, not fixed (operator ruled
archives out of scope; live corpus 100% paired, omegas render via `report_generator.pl:709`/`:776-794`);
also removed `bridge_v34_data/2` call, the dead persist clause, and the /5 fabricated-`empirical` defect.
Deferred capability → GAP-13 with re-introduction recipe. Witness: pre-removal no-op probe + ZERO DIFF on
three omega-authoring reports; dynamic suite 80/0/0; [GATE] GREEN.

## 2026-06-18 — OQ-48 recalibration-readiness audit: 0 thresholds recalibratable against the twins (all MODEL-CONFOUNDED)
**Files:** ISSUES.md (OQ-48), audits/2026-06-18_oq48_recalibration/, python/audits/oq48_threshold_distributions.py, python/audits/oq48_analyze.py, python/audits/oq48_triangulate_kernel_v1.py
**Tier:** landed

Read-only distribution-break audit of the 7 in-scope χ/ε/suppression cuts against the twins (960 each),
pre-registered verdict rule: **all 7 → MODEL-CONFOUNDED, 0 proposed values, no `config.pl` edit** (flash
antimodes fail bandwidth-robustness while tracking haiku's). Haiku alone corroborates `snare_chi_floor`
(0.66≈0.666) + `snare_epsilon_floor` (0.46≈0.484; the latter also cross-regime via the kernel_v1 arm).
Controls pass (LOADCOUNT 960/960/1106, byte-identical re-run, planted-gap 0.4506). OQ-48 stays open pending
a same-regime third corpus or the ~700-story live rebuild. Evidence: `audits/2026-06-18_oq48_recalibration/`;
twin TSV sha256 haiku `7039d37b…` / flash `3c24b1d2…`, metric-code commit `0a629077`.

---

## 2026-06-18 — OQ-122 CLOSED: physics-RED fixed by OQ-128; FSM victim-gate DROPPED, discriminant handed to OQ-138
**Files:** ISSUES.md, prolog/drl_core.pl (witness only, no edit), outputs/pipeline_output.json (witness)
**Tier:** landed

OQ-122 CLOSED: the physics false-RED is FIXED by OQ-128's type_1 discrimination — live witness at commit
`2172d55`: both physics controls read `verdict_join.verdict=yellow`, `cap_applied:none`, type_1 informational
at every seat. The held FSM victim-gate branch (`oq122-fsm-victim-gate`, `ab1e9b26`) DROPPED — superseded by
engine-ROUTES-never-RECLASSIFIES (OQ-128); its insight (vic=0→informational / vic>0→moderate) handed to
OQ-138 with the pre-witnessed discriminant
(`audits/2026-06-13_oq122_retype_discriminator/breadth_sweep_results.txt`). neutron_star/FCR stays under OQ-70.

---

## 2026-06-17 — OQ-128 type_1 cap RULED + BUILT: discriminated severity (withhold high-ε snare, route low-ε artifact)
**Files:** prolog/drl_core.pl, ISSUES.md (OQ-128)
**Tier:** landed

OQ-128 type_1 cap RULED + BUILT: the overloaded `severe` split in `drl_core.pl` — degrade→snare = `severe`
(RED floor, withhold), degrade→other = `informational` (routes via the sink); rests on a witnessed clean ε gap
(mountain-claimed snare-at-seat ε≥0.50 vs rope ε≤0.25, KILL=0 across six corpora ~7000). Acceptance: RED
389→102, all 10 v5 mountain-claimed snares STAY RED, `dr_type` byte-identical; type_3/type_5 `severe`
untouched. Tripwire: do NOT re-collapse to a single `severe` (re-launders genuine math/physics mountains into
RED). KILL: a mountain-claimed snare-at-analytical at 0.25<ε<0.50 → re-run the χ-decomposition.

## 2026-06-17 — OQ-128 routing sink BUILT (engine ROUTES the author↔engine diff, never reclassifies)
**Files:** prolog/routing_sink.pl, prolog/signature_detection.pl, python/run_pipeline.py, python/enhanced_report.py, ISSUES.md (OQ-128), audits/2026-06-17_mountain_authoring_sweep/ROUTING_SINK_DESIGN.md
**Tier:** landed

OQ-128 routing sink BUILT (`audits/2026-06-17_mountain_authoring_sweep/ROUTING_SINK_DESIGN.md`): (1)
`signature_detection.pl:867` natural_law→mountain overwrite RETIRED, detector left intact as a socketed router
input (behavior-neutral: `dr_type` + `dr_claim_mismatch` byte-identical); (2) `routing_sink.pl` per-SEAT
`seat_diff/7` router with seven typed MECE addresses → `outputs/routing_sink.json`; (3) wired into
`run_pipeline.py` Phase 2, rendered by `enhanced_report.py`. Tripwire: the leaf is per-SEAT — any collapse of
seats to one constraint verdict is the KILL (§9b.4). Controls reproduced the arc's witness files (thermo →
`engine_exit_table_review`; topological → `generation_gap` + `author_engine_divergence` + `authoring_review`).

## 2026-06-16 — Typed-absence corollary added to design canon + OQ-137 (reading-layer census)
**Files:** docs/design/design_discipline.md, ISSUES.md (OQ-137)
**Tier:** landed

Promoted the OQ-121 typed-absence convention to design canon: `design_discipline.md` §5 "Typed absence — a
reading's silence is itself a declaration" (aggregate-consumable readings return a typed token, never fail
silently; NOT "every predicate is total"). Templates: `constraint_signature/2`, `q6_cell/2`. OQ-137 minted to
census the whole reading layer against the convention (scope discriminator + positive-control requirement in the OQ).

## 2026-06-16 — `census_sweep.py`: commentary census as a perturb measurement surface + denominator caveat
**Files:** python/sweeps/census_sweep.py, ISSUES.md (OQ-136)
**Tier:** correction-key

New tool pairing the perturb overlay method with the commentary census as measurement surface
(built-in null-perturbation positive control; commentary-grade, pure observation; `--corpus` to
overlay a twin). CORRECTION-KEY: a census RATE can move purely by domain-shrink (witnessed:
prevalence +12% while `extraction_blindspot_fired` held at 3 — a denominator artifact) — report
raw `fired` + `n_in_domain` beside any rate, or hold the domain fixed; the OQ-136 clustering test
must use raw counts. Also: q6 coverage decomposes into config-INVARIANT (authoring) vs config-
VARIANT (computational) parts; the two census surfaces have orthogonal config-sensitivity;
`config_validation` bounds the reachable sweep surface. Witnesses:
`audits/2026-06-16_census_sweep/`.

## 2026-06-16 — Partial-silent commentary predicates totalized (`consensus_provenance/2`, `seat_perceived_vs_real/4`) + OQ-136 minted
**Files:** prolog/stakeholder_seats.pl, prolog/tests/test_seat_totality.pl, ISSUES.md
**Tier:** landed

OQ-121 follow-up: the two remaining partial-silent R3 commentary predicates totalized (zero blast radius — no
external consumers). `consensus_provenance/2` gains `no_agent_seats`/`seats_untyped`; live plural 37 /
no_agent_seats 21 / manufactured 8 / unanimous 6 (Σ=72). `seat_perceived_vs_real/4` returns
`Computed = untyped` (0 live triggers, 370 seats total). Regression `test_seat_totality.pl` 8/8;
commentary_census 40/40; oq86 14/14. OQ-136 minted (interpret the honest absence buckets; pre-registered
provenance-clustering test). Witnesses: `audits/2026-06-16_partial_silent_totalization/`.

## 2026-06-16 — OQ-121 RESOLVED: totalize the commentary family + domain-relative census coverage
**Files:** prolog/stakeholder_seats.pl, prolog/commentary_census.pl, prolog/tests/test_commentary_census.pl, python/run_pipeline.py, outputs/commentary_census.json
**Tier:** tripwire

OQ-121 RESOLVED: the R3 commentary family totalized on the engine's existing never-fail discipline
— new TOTAL `stakeholder_seats:extraction_state/2` (out_of_domain / extraction_clear /
extraction_unnameable / extraction_fired; the new unnameable bucket surfaced 5 live constraints
the silent failure had hidden); census `coverage` made DOMAIN-relative with `prevalence` a
distinct number. The new-census-source tripwire (total hook, declared out-of-domain buckets,
coverage ≠ prevalence ≠ corpus-fraction, `commentary_coverage_decidable/1`) is covered at the edit
site — full convention in `commentary_census.pl`'s header. Witnesses:
`audits/2026-06-16_oq121_totalization/`; plunit 40/40; resolution in ISSUES OQ-121.

## 2026-06-16 — OQ-134 RESOLVED: generic commentary-grade corpus census (`commentary_census.pl` + pipeline wire)
**Files:** prolog/commentary_census.pl, prolog/tests/test_commentary_census.pl, python/run_pipeline.py, outputs/commentary_census.json, outputs/commentary_census.md
**Tier:** landed

OQ-134 RESOLVED: generic commentary-grade census — `commentary_census.pl` (multifile `commentary_cell/3` hook,
`commentary_absence_bucket/2`, `commentary_coverage_decidable/1`; sources q6 + extraction_reading) wired into
`run_pipeline.py` → `outputs/commentary_census.{json,md}` with a corpus-identity manifest. Design facts: the
sum invariant (Σ buckets == n_corpus ∧ n>0) is the contract enforcer; coverage = both-sides-MEASURED;
extraction coverage shipped null [SUPERSEDED same day by OQ-121 totalization → 1.0 over its 50-constraint
domain, prevalence 0.06]; absence buckets fail-closed (archives 100% `q6_unmeasured`). Extension = one
`commentary_cell/3` clause. Witnesses: `audits/2026-06-16_oq134_commentary_census/`; resolution in ISSUES.md OQ-134.

## 2026-06-16 — OQ-86 RESOLVED: `extraction_reading/2` R3 commentary (no-authored-victim blindspot)
**Files:** prolog/stakeholder_seats.pl, prolog/report_generator.pl, python/enhanced_report.py, prolog/tests/test_oq86_extraction_commentary.pl, prolog/data_repair.pl
**Tier:** tripwire

OQ-86 shipped: `stakeholder_seats:extraction_reading/2` R3 commentary (NEVER a classifier input)
firing on the blindspot shape — snare/tangled_rope ∧ no AUTHORED victim ∧ ≥1 beneficiary-side
seat; 24/24 plunit. TRIPWIRE (now covered in-code at the `stakeholder_seats.pl`
`authored_victim/1` comment): `data_repair.pl:153` FABRICATES `constraint_victim(C,
inferred_subject)` on the exact blindspot metric profile, so a naive `\+ constraint_victim(C,_)`
guard is INERT on every real report — any "story authored no victim" predicate must exclude the
`inferred_subject` sentinel (P5/P6). Census: fires 3 live / 10 haiku / 34 flash, ALL tangled_rope;
0 across the pre-stakeholder archives (guard C fail-closes, correct). Sets the table for OQ-134.

## 2026-06-16 — Seat/orientation invariant audit + v8 "seat/gauge/orientation" design spec (engine votes one-seat)
**Files:** docs/design/v8_seat_gauge_orientation_design_spec.md, audits/2026-06-16_seat_invariant_vs_prolog/, docs/seat-theorem-v1.md, docs/deferential_realism_paper_v7.md
**Tier:** landed

Read-only seat/orientation audit (`audits/2026-06-16_seat_invariant_vs_prolog/`, merges `c58611a8`/`864c961d`;
R3 probe merge `77e33bca`): `cs_pattern`/`cs_classify` is a pure function of authored presentation, audited
one-directionally → the engine votes ONE seat; the committer/CS axis is the orientation (showing) face, not a
second content-seat (R3 declaration = operator's seat). v8 design spec drafted rev3
(`docs/design/v8_seat_gauge_orientation_design_spec.md`, merges `403375e4`/`f6c22b81`/`1e81bc0f`):
seat/gauge/orientation + the transitive cross-axis taint invariant; DRAFT pre-implementation, adoption blocked
on operator. Tripwire (hard on v8 adoption): v7 "seat" = v8 "gauge" — use the spec's §4 bridge table. Operator
docs untracked: `docs/one_seat_audited.md`; `docs/provenance_is_not_proof.md` (NOT for commit).

## 2026-06-16 — Orientation is a deferred Ω_E, NOT Ω_P (OQ-133 relabel) + verification-depth discipline
**Files:** ISSUES.md, docs/technical/build_discipline.md, CLAUDE.md
**Tier:** correction-key

OQ-133 relabeled: orientation (a concealment's enclosure vs survival vs defense) is a DEFERRED Ω_E
— a fact about the actor's stance, resolved by world-observation (the longitudinal Cor-3
confrontation-response signature) — NEVER Ω_P, because Ω_P-routing licenses the encloser to self-
certify as defender by fiat; under strategic gaming it falls outside the framework entirely. Do
not collapse with `contested_open` (a genuine Ω_P/Ω_C — same surface OPEN, opposite
type/operation). Both the relabel and the stop-verifying discipline are PROMOTED (CLAUDE.md
synthesis item (5) + `build_discipline.md` → When to stop verifying); provenance was the
`q6_crosscheck` review arc.

---

## 2026-06-16 — R5 Q6 synchronic crosscheck completed: `q6_crosscheck/3` replaces `zombie_piton_crosscheck/2`
**Files:** prolog/stakeholder_seats.pl, prolog/report_generator.pl, prolog/narrative_ontology.pl, python/generate_constraint_pl.py, python/linter.py, ISSUES.md
**Tier:** landed

`zombie_piton_crosscheck/2` GONE — replaced by `q6_crosscheck(C, Cell, Daylight)`, the full status×signature
matrix; commentary-grade (sole caller `report_generator.pl`; classification byte-identical by construction);
four non-verdict buckets kept distinct; `q6_cell` is a mode-robust if-then-else (an unguarded catch-all had
spuriously matched all 71 — caught by its own positive control). `q6_unclassified` witnessed 0 live, reachable
on twins (haiku=1, flash=5). Daylight axis (`founding_problem_corroboration_class/2`) SHIPS INERT pending a
bounded R5 backfill (OPEN graduation step). Audit: `audits/2026-06-16_q6_crosscheck_completion/`; tracking
OQ-83; deferred diachronic tier → OQ-133.

---

## 2026-06-16 — `python/paths.py` is the canonical path source (depth-agnostic); 3 absolute-path bugs fixed
**Files:** python/paths.py, python/domain_priors_expander.py, python/sweeps/range_sweep.py, python/tests/diff_cut_proof.py, AGENTS.md, ISSUES.md
**Tier:** tripwire

New code imports filesystem roots from `python/paths.py` (walks up to the `pyproject.toml` marker
— depth-agnostic, worktree/CI-safe); nested scripts use the byte-identical bootstrap in AGENTS.md
§3; never `Path(__file__).parents[N]` or hardcoded `/home/...`. The 3 hardcoding files fixed
(domain_priors_expander, sweeps/range_sweep, tests/diff_cut_proof); witnessed: paths.py resolves
== old values, bootstrap finds the root from 6 depths. Convention covered in AGENTS.md. ~69
scripts still re-derive inline — bulk migration held on OQ-132 (do not bulk-migrate before the
A-vs-B packaging ruling).

## 2026-06-15 — OQ-131 Q1 (Ω_E) measured: 6-vs-4 observer site is consonant-suppressing, NOT a combinatorial artifact
**Files:** prolog/constraint_indexing.pl, prolog/config.pl, prolog/config_schema.pl, prolog/config_validation.pl, python/audits/oq131_six_observer_probe.py, audits/2026-06-15_oq131_six_observer/, ISSUES.md
**Tier:** landed

Three ADDITIVE observer site modes added to `site_contexts_for_mode/2` (`canonical_6`/`power_only_4`/
`power_only_6`, commit `a06b5c7f`; canonical/product byte-identical; canonical-first ordering is LOAD-BEARING
for the `(H¹₆−H¹₄)/9` conditioning — don't reorder). Finding (pre-registered,
`audits/2026-06-15_oq131_six_observer/`): the observed delta falls BELOW the permutation band on live/haiku/
flash → the new seats are consonant-suppressing; the combinatorial artifact is FALSIFIED; power-atom-driven,
bundle-robust. Config gotcha: every param needs a `config_schema.pl` spec or `[stack]` halts at load
(3 witnessed). OQ-131 stays `future` (Q2/Ω_C corpus-adoption deferred); scope walls: H⁰/H¹ only, seat-bundle-dependent.

---

## 2026-06-15 — OQ-108 resolved: per-position witness coverage shipped; OQ-107 closed `future`; new `future` status token
**Files:** prolog/stakeholder_seats.pl, prolog/json_report.pl, python/tensions_ledger.py, python/issues_status.py, ISSUES.md
**Tier:** landed

OQ-108 RESOLVED: per-position witness coverage over the 6-atom power vocabulary
(`power_witness_count/3`/`power_witness_map/2`, reusing `canonical_d_for_power/2` as enumerator; serialized as
`perspective_witness` 64/64; rendered in the tensions ledger — a 0 = inference-only, Pattern-6 zeros SHOWN;
witness: `geopolitical_settlement_competition`). Tensions ledger now suppresses the grid line when fully
absent (report .md generators deliberately unchanged). New status token `future` (operator ruling 2026-06-15)
added to `issues_status.py` + the ISSUES.md footer grammar; OQ-107 closed `future` and its wrong
`blocked_on` dep on OQ-108 dropped.

## 2026-06-14 — corpus omega soundness POC (OQ-130 scale arm): authored omegas 80% sound, NOT §8-class; identity is three orthogonal axes
**Files:** audits/2026-06-14_corpus_omega_soundness_poc/, ISSUES.md, docs/design/design_gaps.md, prolog/testsets_haiku/
**Tier:** correction-key

§C soundness POC under a two-party independence protocol (sealed adjudicator key `acc27d22` BEFORE
the blind executor; read-only over testsets_haiku): soundness 24/30 = 80% — identity-
overstatement, not fabrication; OQ-130's blocking precondition discharged (the authored omegas are
NOT §8-class). Identity measured as three orthogonal axes (KIND ⊥ topic at ARI≈0; frontier ⊥
topic); the unsound class = the kernel-contest family → GAP-11 (frontier-identity organ missing;
embeddings the real instrument). CITATION RULE: "80% sound on a 30-omega sample", never "the
corpus is 80% sound" — and the external adjudication
(`audits/2026-06-14_corpus_omega_soundness_poc/adjudication_external.md`) corrects id-20 → ≈77%
(23/30), notes probe-3 independence was within-instance and probe 1b≡1a (one KIND surface); the
family's noise-vs-legitimate-committer-Ω_P-frontier reading stays CONTESTED/OPEN (Seat Theorem Cor
2b).

## 2026-06-14 — omega-resolver pilot validated on ISSUES.md (OQ-130 minted); §8 landed into OQ-129 OPEN-A
**Files:** python/omega_resolver.py, ISSUES.md, audits/2026-06-14_omega_resolver_pilot/, audits/2026-06-14_extraction_blindness_existential_label/
**Tier:** landed

Omega-resolver pilot validated: `python/omega_resolver.py` (loader / authority control / SCC frontier /
checker / selftest 8/8), read-only, NOT a pipeline gate. §8 re-witnessed — `extraction_blindness` is an
existential-labeling artifact (live 16/20=80%, haiku 258/358=72.1%) → landed into OQ-129 OPEN-A
(`audits/2026-06-14_extraction_blindness_existential_label/`). §E verdict: 57 confirm / 7 contradict /
0 standoff, each contradict settled by an external fact — pilot criterion met. `blocked_on_human` relator
added; 16 `Deps:` edges authored; `issues_status --check` intact (129). OQ-130 minted (corpus scale arm,
gated on an omega-soundness spot-check). Evidence: `audits/2026-06-14_omega_resolver_pilot/`.

## 2026-06-14 — OQ-129: perspectival-gap feeder rewired onto authored stakeholder seats (was reading the retired constraint_classification)
**Files:** prolog/report_generator.pl, prolog/json_report.pl, ISSUES.md, audits/2026-06-14_omega_gap_reconstruction/
**Tier:** tripwire

`omega_from_gap/5` had been silently dead corpus-wide since the 2026-06-05 rebuild — stranded: its
feeder `detect_gap_pattern/2` queried the RETIRED `constraint_classification/3` surface (0 live
facts, so a probe over it reads "no gaps" when it means "no facts"). Rewired onto authored
stakeholder seats (`constraint_stakeholder/7` via `dr_type_for_stakeholder/3`, witnessed verdict-
equivalent to the plan's inline path); labeling made bypass-proof; the json_report gaps guard
repointed. Mechanism since SUPERSEDED by the OQ-197 three-valued `gap_status` rebuild (see the
2026-07-01 entries). Gap-Ω prevalence inherits the OQ-70 authoring-convention caveat. OPEN-A..D
carried on OQ-129. Witnesses: `audits/2026-06-14_omega_gap_reconstruction/`.

## 2026-06-14 — OQ-50 closed (explainer rebased on dr_type + type_3/type_5 per-context); OQ-74 core ruled reading-relative; OQ-122 fixture-blocker found STALE; OQ-128 minted
**Files:** prolog/report_generator.pl, prolog/drl_core.pl, ISSUES.md, docs/logic_extensions.md, audits/2026-06-14_oq122_fixture_triage/, audits/2026-06-14_oq49_remeasure/coord0_conjunction_positive_control.txt
**Tier:** landed

OQ-50 closed: `forensic_explain_false_mountain/2` headlines the post-signature `dr_type` (heuristic demoted to
a metric-level annotation; fail-closed unbound guard); `type_3`/`type_5` (`drl_core.pl:622,629`) lead with
`standard_context` + cut dropped (unbound-Ctx trap gone; caller census clears the multiplicity falsifier;
validation_suite 57/0). OQ-74 core RULED reading-relative (coordination_type a seventh authored field; the 55%
sibling disagreement is signal); OQ-49 hand-up limb MOOT (coord=0 subset positive-controlled empty —
`audits/2026-06-14_oq49_remeasure/coord0_conjunction_positive_control.txt`). OQ-122 fixture-blocker found
STALE (gate adds zero new failures; evidence `audits/2026-06-14_oq122_fixture_triage/`); OQ-128 minted; OQ-122 stays open.

---

## 2026-06-14 — OQ-116 split-closed: de-leak lint chokepoint (linter.py SSOT); MMC = non-collapsing seat divergence; SDZ → OQ-127
**Files:** python/linter.py, python/regenerate_stories.py, agent/cohort_zero_regen.py, python/tests/test_deleak_chokepoint.py, audits/2026-06-12_cohort_zero/pilot_witness.py, docs/design/design_discipline.md, ISSUES.md
**Tier:** tripwire

OQ-116 split-closed (operator: the linter is for the operator, not the engine; linting stories =
orchestrated bias): threshold-coupled lint codes must never reach the authoring LLM (de-leak-in-
reverse, OQ-74); SSOT in `linter.py` (`THRESHOLD_COUPLED_LINT`, `build_author_feedback`), the
regenerate_stories fork + cohort_zero_regen routed through it; MMC reworded as a claim-vs-metric
seat divergence that need not collapse. Engine witness
(`audits/2026-06-14_oq116_mmc_engine_witness/`): 9/9 live MMC firings diverge at the metric seat;
the "FSM exists for it" premise was WRONG (ε ranges disjoint). SDZ calibration half → OQ-127.
Promotion test applied in-entry: the mistake is made LOUD (`test_deleak_chokepoint.py` census
tripwire + design_discipline §4a) — deliberately NOT promoted.

## 2026-06-14 — Engine reads ε from constraint_metric, NOT the testset's domain_priors:base_extractiveness (corrupt-test / ε-trace tripwire)
**Files:** prolog/drl_core.pl, prolog/constraint_data.pl, prolog/domain_priors.pl
**Tier:** tripwire

The verified classification ε path is `drl_core:base_extractiveness/2` → `constraint_data` →
`config:param(extractiveness_metric_name)` → `narrative_ontology:constraint_metric(C,
extractiveness, V)`; the testset's `domain_priors:base_extractiveness/2` fact is a SEPARATE prior
path the classifier does not read for corpus constraints. Corrupt-testing or tracing ε must edit
`constraint_metric` — editing `base_extractiveness` shows no effect and wrongly reads ε as inert
(witnessed building the twin negative control, `audits/2026-06-13_twin_comparison/`). Since
covered by the OQ-205 ε declaration discipline (`docs/design/epsilon_declaration_discipline.md`:
read-site table + the three-site equality check).

## 2026-06-14 — OQ-49 SPLIT-CLOSE: signature-override re-measure on live corpora; FNL collapse witnessed by source-attribution
**Files:** python/audits/oq49_override_remeasure.py, audits/2026-06-14_oq49_remeasure/, ISSUES.md, prolog/signature_detection.pl
**Tier:** landed

OQ-49 SPLIT-CLOSE (plan `review-oq-49-in-issues-md-twinkly-mochi.md`): the (a)/(b) ruling was un-answerable as
posed (testsets_3000 dead since the reset; FNL bait driver deleted, OQ-70 `72ec2cdd`); re-measured read-only
on live corpora. Collapse witness is STRUCTURAL: every FNL firing tags source-1, zero source-2/unaccounted
(kill condition not triggered); FNL override-effective 0/6/8; the dominant live override is
`false_ci_rope→tangled_rope` (~10×); the 14-firing residual all carry coord+asym (coord=0 laundering subset
EMPTY, positive-controlled) → handed to OQ-74. Citation qualifier: never cite the testsets_3000 1730/1661
numbers as live. Evidence: `audits/2026-06-14_oq49_remeasure/`; OQ-49 resolved.

## 2026-06-13 — Twin cross-model comparison harness + two generation-quality fixes (classify_corpus driver; Fix A axiom-status, Fix B sibling snap)
**Files:** python/run_pipeline.py, python/story_repair.py, agent/generate_kernel_corpus.py, python/audits/twin_comparison.py, audits/2026-06-13_twin_comparison/
**Tier:** landed

Plan `federated-toasting-sedgewick.md` landed in four commits: Fix A (prompt offers only
`holdable`/`overridden`; `story_repair.py` coerces out-of-enum, counts + escalates — forward-only, twins
unaffected); Fix B (`snap_sibling_id()` unique-confident snap, else quarantine per OQ-58, never
wrong-snapped); B1 `classify_corpus(corpus_path, output_name, expected_model)` in `run_pipeline.py`
(non-default-corpus driver with zero-glob / load-complete / model-fingerprint / stale-raw refusals; canonical
outputs untouched). B-result (`audits/2026-06-13_twin_comparison/`, twins classified at commit `8126231`,
N=1000 permutations): H1 structural — all 7 fields HOLD; H2 drift FALSIFIED (below-band result EXPLORATORY
only, earlier over-claim corrected). Forward work → OQ-123/OQ-124/OQ-125.

## 2026-06-13 — Branch cleanup: merged oq117-evidence-block into main; landed the China-legitimacy topic-run artifacts; gitignored *.pdf
**Files:** KNOWN_STATE.md, ISSUES.md (merge), .gitignore, prolog/testsets/{demographic_resource_allocation,livelihood_security_reading,performance_legitimacy_contradictions,performance_legitimacy_flat_control,property_sector_overhang,qualitative_development_reading,quantitative_growth_reading,techno_nationalist_reading}.pl, json/ (7 matching), essays/2026-06/captive_on_both_ends_v3.md
**Tier:** landed

Merged `oq117-evidence-block` (diverged at `f3f347fe`) into main `--no-ff`; only conflict KNOWN_STATE.md (both
dated sections kept); `issues_status.py --check` 120/0. Committed the China-legitimacy topic-run artifacts
(8 testsets + 7 json + `essays/2026-06/captive_on_both_ends_v3.md`); discarded stale local edits to the two
pipeline-regenerated files; `.gitignore` now excludes `*.pdf`. Branch deleted post-merge. NEXT STEP (operator's
call): run `python3 python/run_pipeline.py` — the 8 testsets were committed generate-only, pipeline outputs
stale w.r.t. them until a run.

---

## 2026-06-13 — Two-model TWIN CORPUS: full never-generated rebuild (Haiku, 988) + Gemini Flash twin (971) reconciled into testsets_haiku/ + testsets_flash/ + testsets/ (branch corpus-rebuild-fresh, merged to main)
**Files:** agent/run_no_scope_gemini.py, agent/_pilot_ladder_strip.py, agent/generate_kernel_corpus.py, prolog/testsets_haiku/, prolog/testsets_flash/, prolog/testsets/, json_haiku/, json_flash/, prolog/beta_processed_flash.txt, ISSUES.md (OQ-75), CLAUDE.md (Corpus Loading)
**Tier:** landed

On branch `corpus-rebuild-fresh` (five-defect provenance fix cherry-picked `2e3e1998`→`dc12bf5a`): full
never-generated pool (1005 readings / 331 kernels — not the remembered 304/101) → Haiku 988/1005 (~$27 batch)
+ Gemini Flash twin 971 via `agent/run_no_scope_gemini.py` (faithful port, adapter-shaped, thinking_budget=0);
reconciled INTERSECTION = `testsets_haiku/` (960) + `testsets_flash/` (960); `testsets/` (44) reserved for the
orchestrator corpus. All five provenance defects held at scale; one grid-gate firing regenerated, not waived.
Tripwire promoted to CLAUDE.md Corpus Loading: overlay `corpus_path` with `asserta`/`retractall`-first, never
plain `assertz` (silently ignored — witnessed 44-vs-960). Residuals (ISSUES OQ-75): 17+34 redraws, dominant
cause the `status:'contested'` enum violation; run_pipeline's JSON_DIR hardcoded to `json/`.

---

## 2026-06-13 — Essay-synthesis read-site: report scalars over a propaganda-artifact testset are formalization-of-a-reading, not measurement; OQ-102(a)/OQ-103 are RESOLVED, not open
**Files:** outputs/constraint_reports/{demographic_resource_allocation,livelihood_security_reading,performance_legitimacy_flat_control,property_sector_overhang,qualitative_development_reading,quantitative_growth_reading,techno_nationalist_reading}_report.md, essays/2026-06/captive_on_both_ends_v3.md, docs/technical/build_discipline.md (Instrument-richness section), ISSUES.md (OQ-102, OQ-103)
**Tier:** correction-key

Claude-web's `captive_on_both_ends_v3.md` reading is report-witnessed (grid 0/32, INDEX VACUOUS,
OPEN(no_gradient_data), drift authored-as-PROJECTED), but the confident scalars over a regime-
self-presentation artifact are a formalization of ONE analyst's reading, never measurement of
China — rule PROMOTED to `build_discipline.md` → *Instrument richness is gated on substrate
instrumentation*. Correction (citation-staleness): it cited OQ-102(a)/OQ-103 as open; both were
RESOLVED (2026-06-11 / 2026-06-12) — the flags it leaned on ARE those fixes working; lean on a
contamination edge only when its `Provenance` reads `authored`. The "dominant Western frame"
contrast was characterized from general knowledge — needs a real-coverage check before it is
rigorous (operator's call).

---

## 2026-06-13 — OQ-109 RESOLVED: replicate spend ran (15 draws, batch), σ/seat prediction FALSIFIED-AS-TESTED (Fisher p=0.649) → discharged to OQ-118 (draw-stability tracks field-construction-type, not the σ/seat line)
**Files:** agent/cohort_replicate_batch.py, python/cohort_stability.py, python/cohort_sigma_seat_eval.py, audits/2026-06-12_cohort_zero/, ISSUES.md (OQ-109 resolved, OQ-118 filed)
**Tier:** landed

OQ-109 RESOLVED: gated replicate spend executed (15 draws = 5 contested kernels × 3, sonnet-4-5 @ temp 0.2,
batch `msgbatch_01UbfPq13BcHgJKxcsqK549i`, commit `dcfaea97`; frozen seed-spec so SIGMA_SEAT_PREDICTION
`5f2a626c` applies; Fisher instrument validated vs scipy before use). σ/seat partition FAILED its
pre-registered falsifier: 188 cells, 47.87% consistent, Fisher two-sided p=0.649 = NO SEPARATION. Operator
split ruling: ROBUST (apparatus-presence bucketing + scoped null) vs CONFOUNDED-HELD (cast/σ exact-match;
verdict-stability n=6/temp confound) with graduations. META-FINDING: draw-stability tracks
FIELD-CONSTRUCTION-TYPE, not the σ/seat line → discharged to OQ-118 (filed). Evidence: `audits/2026-06-12_cohort_zero/`.

## 2026-06-13 — OQ-109 Phase C analytical tail CLOSED to partial: population correction (Iran pair → separate cohort, n=7→n=5) + stability/σ-seat instruments wired & witnessed; two named residuals (gated σ/seat spend, cohort-one reading_diff)
**Files:** prolog/testsets/ (n=5 restored), prolog/archives/datasets/iran_essay_2026-06-11/, python/cohort_stability.py, python/cohort_sigma_seat_eval.py, ISSUES.md, audits/2026-06-12_cohort_zero/
**Tier:** landed

Phase C wire-only close (branch `oq109-phasec-closeout`; WRITEUP `audits/2026-06-12_cohort_zero/WRITEUP.md`).
Population corrected: the two untracked Iran-essay stories (different generation regime, NOT
cohort-zero-homogeneous) archived to `prolog/archives/datasets/iran_essay_2026-06-11/` (commit `d26d04a2`,
byte-identity proven), corpus restored n=7→5 (manifest `1f517a0`); Iran-count fork closed positive-controlled.
Instruments landed (commit `1f517a08`): `cohort_stability.py` (Pattern-5 absence-split; selftest PASS) +
`cohort_sigma_seat_eval.py` (zero-drift parse of the frozen prediction; REFUSES verdicts below 3 stories × 2
draws). Two named residuals (status partial): the gated σ/seat replicate spend; cohort-one `reading_diff`
re-point (no live positive control until a stakeholder-cell story lands).

---

## 2026-06-12 — design_discipline v1.3: §9 recorded — engine's pipeline seat is discovery not justification; no-verdict-skips-adjudication; benign-constraint bias control independently re-derived
**Files:** docs/design/design_discipline.md, essays/2026-06/marked_to_market.md
**Tier:** landed

§9 recorded in design_discipline.md (v1.2→v1.3): the engine sits in the context of discovery —
contribution is well-formed questions, not calibrated scores; standing condition: no verdict skips
adjudication; surviving risk is systematic bias (proposed benign-constraint control independently
re-derives open item (b)). Wiring-state claims in §9 attributed to the review, not independently
witnessed; stray marked_to_market.md:Zone.Identifier artifact removed from essays/2026-06/.

## 2026-06-12 — OQ-78 evidence pass: ε clustering two-layer; bin boundaries EQUAL config thresholds; circularity → OQ-117; THEN probe HALTED pre-spend — epsilon_bin channel DEAD at the generation interface (hypothesis is the live channel)
**Files:** prompts/uke_scope_v2_json.md, prompts/constraint_story_generation_prompt_json.md, prolog/config.pl, agent/story_generator_base.py, agent/generate_kernel_corpus.py, agent/c-orchestrator.py, ISSUES.md
**Tier:** correction-key

ε↔claimed_type banding is AUTHORING CONVENTION (OQ-70-analog, never a detection result); the
disclosed bin boundaries 0.10/0.30 EQUAL `piton_epsilon_floor`/`tangled_rope_epsilon_floor` (SCOPE
bin-assigner only; the 0.45/0.46 rope/snare split is not transmitted). Ruling: the quantization
half CLOSED working-as-designed; idiom half OPEN (re-baselined on cohort zero); independence
circularity → OQ-117. The greenlit probe then HALTED PRE-SPEND: NO production path feeds
epsilon_bin to the authoring model — the historical numeric channel was scrubbed at `b6c4e113`
(2026-06-05), recorded uke_scope blocks are MODEL-FABRICATED, so the 15/15 bin-conformance was
self-labeling; epsilon_bin is a Pattern-1 dangling wire, hypothesis-feeding is the live channel
(disposition in OQ-117). Fate-2 graduation re-routed through OQ-109 Phase C at zero marginal
spend; direction-of-fix: no target-ε disclosure, no tightening bins toward thresholds. Witnesses
W1–W3: `audits/2026-06-12_oq78_dead_bin_channel/`.

## 2026-06-12 — OQ-106 RESOLVED: RETIRE ruled and landed — `structural_coercive_intent` top verdict deleted (range-dead, producerless, consumerless); capture-as-design ratified as piton intension with recorded kill condition; GAP-08 revival stays generic
**Files:** prolog/intent_engine.pl, prolog/config.pl, prolog/config_schema.pl, ISSUES.md, docs/design/design_gaps.md, audits/2026-06-12_oq106_retire/
**Tier:** landed

RETIRE ruled + landed: `structural_coercive_intent` top verdict deleted (range-dead, producerless,
and consumerless — report_generator.pl:22 imports intent_engine except classify_interval/3);
capture-as-design ratified as the piton intension (constraint_captured/1), kill condition recorded
in the OQ-106 close arming GAP-08 revival; option (ii) declined (OQ-36 misread risk). Witness
(*prove before you replace*): full suite before/after byte-identical on substantive lines (5 [INTENT] lines); GAP-08
stale residual paragraph updated to the 2026-06-11 fail-closed ruling. Worktree oq106-retire from
`f3f1e99f`; evidence audits/2026-06-12_oq106_retire/.

## 2026-06-12 — OQ-105 RESOLVED: operator ruled fork (a) ALONE; alignment rule landed (prompt + fail-closed validate_json gate); live exposure 0 after the cohort-zero swap retired all 11 hosts
**Files:** ISSUES.md, prompts/constraint_story_generation_prompt_json.md, python/generate_constraint_pl.py, audits/2026-06-12_oq105_alignment_gate/
**Tier:** landed

Operator ruled fork (a) ALONE — grid alignment at generation: prompt rule "One time grid per story"
+ fail-closed `_grid_alignment_errors` in validate_json (both jsonschema and fallback paths); the
cohort-zero swap (`7ca48e0b`) retired all 11 hosts → live misaligned rows 0. Witnesses: W1 synthetic
misalignment fires; W2 5/5 live _c0 JSONs clean; W3 gate over the 60 archived JSONs flags EXACTLY
the 11 known hosts, 0 false positives. Reopen conditions for (b) recorded in the OQ; worktree
oq105-alignment-rule; evidence audits/2026-06-12_oq105_alignment_gate/.

## 2026-06-11 — OQ-105 per-row sweep: PREDICTED bucket discharged — 4/23 misaligned rows timing-distorted, all one snare-floor mechanism; fork ruling still open
**Files:** ISSUES.md, audits/2026-06-11_oq105_row_sweep/
**Tier:** landed

Interpolation counterfactual over all 23 grid-misaligned suppression rows: 4/23 rows (181/3588
cells, 5.0%) timing-distorted, all the one predicted mechanism (endpoint scalar ≥ snare suppression
floor 0.60, interp below → snare dated early); 19/23 substitution-robust at every context; OQ-105
(a)/(b) fork left open, (b)'s live payoff bounded to the 4 rows. Worktree oq105-row-sweep from
`37ea069f`; evidence audits/2026-06-11_oq105_row_sweep/.
## 2026-06-12 — SIGNATURE-IDENTITY WITNESS: the engine types KINDS, not stories — naming-drift triple probed in fingerprint space; identity-by-signature ruled out for the Phase C regen; seeded_from + draw index added to cohort-zero provenance spec
**Files:** audits/2026-06-12_signature_identity_witness/, ISSUES.md, CLAUDE.md, prolog/logical_fingerprint.pl, agent/c-orchestrator.py
**Tier:** correction-key

The kernel_v1 press/Reformation naming-drift triple + 3 controls probed pairwise in fingerprint
space (`audits/2026-06-12_signature_identity_witness/`, raw output pasted): both directions
witnessed — same-material draws can escape their kind (draw 2 a different mechanism class) and
different-material stories can share one (control pair 6/7). KIND-level meta-analysis survives
generation stochasticity; STORY-level identity must be authored forward (`seeded_from` + draw
index, schema-required for cohort zero — OQ-109 item 4), never recovered backward by signature
matching. Operator ruling appended (seat-theorem): a category shift on redraw is the mechanism
WORKING; the "identity does not survive" valence WITHDRAWN; the stability table reads as a σ/seat
partition (OQ-26). PROMOTED to CLAUDE.md Critical Distinctions (Generation is stochastic block).
**OQ-190 correction (2026-08-17):** the table's `status: stable` is not `positive`-stable — cells
with `agreement_kind: absence` witness nothing (`victims` 0/6 positive, not 4/6; cast bucket 3/54
positive). Filter on `agreement_kind` before citing. Tripwire promoted to CLAUDE.md; witness
`audits/2026-08-17_oq190_blast_radius/stability_positive_grade.tsv`.

## 2026-06-12 — COHORT ZERO LIVE: pilot 7/7 generated, swap executed (live corpus = 5 _c0 stories; pre-cohort set retired to kernel_v2_test2); C-arm first live decisions witnessed; trio falsifier RESOLVED (filters on new regime); OQ-116 filed
**Files:** prolog/testsets/ (corpus swap), json/, prolog/guard_exclusions.pl, prolog/archives/datasets/kernel_v2_test2/, agent/cohort_zero_regen.py, ISSUES.md, audits/2026-06-12_cohort_zero/
**Tier:** landed

Pilot 7/7; swap executed — live corpus = 5 _c0 stories, pre-cohort set retired to
prolog/archives/datasets/kernel_v2_test2/ (renamed from pre_cohort_zero_2026-06-12, manifest carries
both names). Trio falsifier RESOLVED: filters on the new regime (1/4 mountain-claims certify);
trust_erosion_c0 excluded AND chain-false; C-arm first live decisions witnessed
(battery_witnesses.out); OQ-116 filed (scaffold-zone calibration, MOUNTAIN_METRIC_CONFLICT).
Pipeline green n=5 (manifest 2026-06-12T17:48:34Z); remaining OQ-109 tail: reading_diff re-point,
stability table, σ/seat eval (frozen prediction `5f2a626c`), close-out. Evidence
audits/2026-06-12_cohort_zero/.

## 2026-06-12 — DETERMINISM-FRONTIER ruling promoted to CLAUDE.md; Phase C removal commit (schema perspectives[]/mandatrophy_resolved OUT, provenance/8 REQUIRED incl. model+sampling); archive-before-removal executed; replicate probe folded into cohort zero
**Files:** CLAUDE.md, schemas/constraint_story_schema.json, python/generate_constraint_pl.py, prolog/narrative_ontology.pl, prolog/guard_exclusions.pl, prolog/signature_detection.pl, prolog/stack.pl, agent/example_platform_commission.json, ISSUES.md, prolog/archives/datasets/pre_cohort_zero_2026-06-12/
**Tier:** landed

Ruling promoted to CLAUDE.md Critical Distinctions: generation NEVER reproduces; committed JSON is
the CHECKED determinism frontier; regens are NEW DRAWS; attribute same-material-different-results by
stage-hash diff, never assumption (record check witnessed OQ-26, the press/Reformation triplet,
OQ-112 class). Phase C removal commit: perspectives[]/mandatrophy_resolved out of schema,
provenance/8 REQUIRED (model + sampling_params); archive-before-removal executed
(prolog/archives/datasets/pre_cohort_zero_2026-06-12/: 62 pl + 60 json, schema-pinned at
`046e0a40`); replicate probe folded into cohort zero. Witnesses W1–W5
(c_removal_commit_witnesses.out) + GATE-0 W1–W3 (c_gate0_exclusion_witnesses.out).

## 2026-06-12 — OQ-114 RESOLVED: archive probe under frozen criterion → OUTCOME 3 (mixed) → operator ruled the live 3 SPLIT (2 in / trust_erosion out, kill conditions + fail-closed exclusion + named re-witness); rider: no-beneficiary conjunct WRONG
**Files:** ISSUES.md, audits/2026-06-12_oq114_archive_probe/
**Tier:** landed

Archive probe under frozen criterion (`c64f32a6`): kernel_v1 41 / v6 430 mountain-claimed → OUTCOME
3 (both duplicate-seat artifact and substantive distinct-seat dissent in both archives; NL trio
filters NOTHING on archives — C ≡ claim-mountain there). Operator ruled the live 3 SPLIT:
organization_floor + demographic_skill_mismatch IN (named re-witness at Phase C);
institutional_trust_erosion OUT with kill conditions both directions + a FAIL-CLOSED per-story
exclusion as the Phase C build item. Rider: option 4's no-beneficiary conjunct was WRONG, not over-
restrictive. Evidence audits/2026-06-12_oq114_archive_probe/.

## 2026-06-12 — OQ-109 B4 gauntlet PASS against a pre-compiled expected-divergence manifest; Phase C ordering pinned (OQ-114 first); OQ-115 filed (check_stack divergence attributed pre-Phase-B)
**Files:** ISSUES.md, audits/2026-06-11_oq109_phase_b/B4_EXPECTED_DIVERGENCE_MANIFEST.md
**Tier:** landed

Gauntlet PASS against the pre-compiled manifest
(audits/2026-06-11_oq109_phase_b/B4_EXPECTED_DIVERGENCE_MANIFEST.md): pipeline green, plunit 14/14,
rows 1–10 reconciled; the one unmanifested check_stack finding (abductive_helpers phantom-module
under [stack], OQ-57 class, present at pre-Phase-B `c22ec561`) attributed → OQ-115, not Phase-B-
attributable, non-blocking. Phase B COMPLETE; Phase C ordering pinned: OQ-114 ruling → C-arm
extension confirmed → regen.

## 2026-06-12 — OQ-109 B3: empty-table census CLOSED (A1–A6, B1–B3 all discharged); narrative_ontology A3/A4 detectors retired; linter migrated to agent-surface dispatch; gaps key carries coverage bit
**Files:** prolog/narrative_ontology.pl, python/linter.py, prolog/test_harness.pl, prolog/json_report.pl, prolog/report_generator.pl, python/shared/schemas.py, audits/2026-06-11_oq109_phase_b/
**Tier:** landed

Census A1–A6/B1–B3 all discharged (closure table b3_empty_table_census.md,
audits/2026-06-11_oq109_phase_b/): five zero-consumer narrative_ontology detectors retired (grep
positive-controlled, successors named; has_mandatrophy_declaration KEPT); linter migrated to agent-
surface dispatch (B2 example lints 5→0; corpus sweep 92→80 fully decomposed); A5 gaps made nullable
(null=didn't-look vs []=measured-empty; the enrich validator caught it loudly first); A2/A6 carry
ran-witnesses. Remaining B3: none — next is B4, then Phase C.

## 2026-06-12 — OQ-109 B3: R5 zombie consumer LANDED (A7 seam recovered, first consumer of zombie_piton_crosscheck/2); CLAUDE.md mandatrophy note retired per its own condition; presence gates + emission seam landed same day
**Files:** prolog/report_generator.pl, prolog/data_validation.pl, python/generate_constraint_pl.py, CLAUDE.md, ISSUES.md, audits/2026-06-11_oq109_phase_b/
**Tier:** landed

r5_zombie_crosscheck_line/1 landed as the FIRST consumer of
stakeholder_seats:zombie_piton_crosscheck/2; pre-registered witness shape held exactly (6 live
firings, quiet control clean, pipeline JSON untouched; corroborated_zombie=0 witnessed ONLY by the
overlay control). CLAUDE.md mandatrophy tripwire RETIRED per its own condition; presence gates (5
two-sided controls) + census-B1 emission seam landed same day. Residual: mandatrophy_resolved still
a dangling schema field until Phase C. Gotchas: Section 7 is subject-scoped; data_validation NOT
loaded by [stack]. Evidence audits/2026-06-11_oq109_phase_b/.

## 2026-06-12 — SPEC CORRECTION: unanimity bridge disjunction → conditional dispatch; extension change fully reverted (byte-identical witness); OQ-114 exposure window recorded; ensemble-decomposition practice note banked
**Files:** prolog/signature_detection.pl, ISSUES.md, docs/technical/build_discipline.md, audits/2026-06-11_oq109_phase_b/
**Tier:** correction-key

The `790bb009` bridge landed as old ∨ C — but C ⊇ old, so the union IS C's extension: the 3-story
protection, FCR un-fire, and regulatory_measurement_gap yellow→red were LIVE on main for a same-
day window, pre-answering OQ-114 (spec under-specification: "ordered so the authored path decides"
meant DISPATCH, was written disjunction; the 9/62 extension witness was in hand and not read).
Fix: conditional dispatch (authored cells present → old semantics verbatim); pipeline diff vs the
PRE-BRIDGE baseline BYTE-IDENTICAL (`b3_unanimity_dispatch_diff.out`,
`audits/2026-06-11_oq109_phase_b/`). OQ-114 carries the exposure-window note. Banked:
`build_discipline.md` → "Extension-touching diffs decompose into direct targets vs ensemble refit"
(determinism control the standard companion).

## 2026-06-12 — OQ-109 B3 unanimity guard RULED+LANDED: option-2 bridge (authored-cells ∨ nl_certification_chain); census A1 seam closed; OQ-113/OQ-114 filed; output-changing (3 targets + ensemble cascade)
**Files:** prolog/signature_detection.pl, ISSUES.md, audits/2026-06-11_oq109_phase_b/
**Tier:** landed

Both named criterion candidates FAILED the pinned gauntlet (natural_law_signature unsatisfiable by
construction → OQ-113); operator-ruled option-2 bridge landed: authored-cells arm first (dies at
Phase C, named retirement point) ∨ fail-closed nl_certification_chain/1. Extension 9/62 = old 6 + 3
(OQ-114 adjudicates the 3). Output-changing commit alone: institutional_trust_erosion FCR un-fired
(→ coupling_invariant_rope), 3 maxent_top_type piton→rope, regulatory_measurement_gap verdict_join
yellow→red; 57-story ensemble cascade determinism-controlled (same-code rerun byte-identical).
Gotchas: ε lives in domain_priors:base_extractiveness/2; emerges_naturally is static+multifile
(overlay via consulted scratch testset). Evidence audits/2026-06-11_oq109_phase_b/.

## 2026-06-11 — OQ-109 Phase B1+B2 LANDED: prompt cutover to stakeholder surface; new one-shot example (FNL statistics reset No. 2); schema/compiler perspectives-optionality (guard-not-delete)
**Files:** prompts/constraint_story_generation_prompt_json.md, agent/example_platform_commission.json, agent/story_generator_base.py, schemas/constraint_story_schema.json, python/generate_constraint_pl.py, ISSUES.md, audits/2026-06-11_oq109_phase_b/
**Tier:** landed

B1: prompt cutover to the stakeholder surface (P/T/E/S tuple + Indexed Classifications dropped,
1008→872 lines; 11 tuple terms 0 post — b1_vocab_grep_witness.out). B2: new one-shot example
app_store_commission (FNL statistics reset No. 2; minimum-prevalence pick, example_prevalence.out;
mutated per EXAMPLE_INHERITED_SIGNATURES.md); B2 changed perspectives OPTIONALITY only (guard-not-
delete; existing corpus compiles byte-identical). Known pre-B3: linter fires on the example
(b2_example_validation.out); 12/60 live-paired JSONs fail schema in BOTH states
(b2_schema_failset_diff.out). Worktree oq109-phase-b; evidence audits/2026-06-11_oq109_phase_b/.

## 2026-06-12 — OQ-103 RESOLVED: contamination-edge provenance made load-bearing + count-based salience floor at the read site
**Files:** ISSUES.md, prolog/json_report.pl, python/enhanced_report.py, python/tests/test_contamination_provenance_salience.py
**Tier:** landed

Scope-corrected at close: the provenance bit already existed (`edge_type == explicit` is the
authored-vs-derived bit); defects were an inert bit + no salience floor. Read-site fix: json_report
emits shared_agent_count per neighbor; enhanced_report gains Provenance/Salience columns + legend +
floor (authored always salient; derived agent edge iff count≥2; inferred_coupling strength≥0.6).
Witness: pipeline n=62, 82/106 (77%) edges demote to low-salience; unit test 5/5. Commit `ded4969d`
(merge `1bb6e535`); synthesis enforcement stays OQ-101.

---

## 2026-06-11 — OQ-112 item-4 sentinel trace: verdict SILENT (three mechanisms); absorber-boundary class elevated to item 2; maxent_indexed_run order dependency found
**Files:** ISSUES.md, audits/2026-06-11_oq112_item4_sentinel_trace/, prolog/maxent_classifier.pl, prolog/json_report.pl
**Tier:** landed

Verdict SILENT via three absorber mechanisms: catch-true (json_report.pl:72/:76,
trajectory_mining.pl:912), catch-fail row drops (maxent_report.pl:211, maxent_diagnostic.pl:395),
and clause-failure-before-arithmetic (W12a — the sink a catch-grep cannot see); firing set EMPTY on
the live corpus. Absorber-boundary class elevated to OQ-112 item 2; maxent_indexed_run hidden order
dependency on maxent_run found. Tripwire: maxent_profile/4 is empty until maxent_run(Ctx) runs in-
process — witness profile-present before trusting a sink result. Worktree oq112-item4-trace from
`009c793a`; evidence audits/2026-06-11_oq112_item4_sentinel_trace/.

## 2026-06-11 — OQ-97 RESOLVED: Pattern-6 census executed (160/227/210 raw lines, 19 classes); 8 candidate classes filed as OQ-112; classification path clean
**Files:** ISSUES.md, audits/2026-06-11_oq97_pattern6_census/
**Tier:** landed

Bounded grep census over 106 top-level prolog/*.pl (160/227/210 raw lines, 19 classes; all 7 pinned
positive controls fired — two grep iterations rejected by them). No confirmed candidate on the
dr_type path (drl_core.pl zero Shape-A hits — the census itself witnesses the OQ-44 commit-C fix); 8
candidate classes filed as OQ-112 (top: diagnostic_summary absence-of-alert, 13 sites, feeding the
OQ-98 join; item 4 = the unknown sentinel into maxent). Worktree oq97-pattern6-census from
`1bfd0b72`; evidence audits/2026-06-11_oq97_pattern6_census/.

## 2026-06-11 — OQ-110 RESOLVED: residual join + pinned counterfactuals; operator ruled D-fork branch b NO-OPEN (derived-d stands); Backed deposit chain discharged
**Files:** ISSUES.md, python/audits/oq110_residual_join.py, audits/2026-06-11_oq110_residual_join/, prolog/temporal_residual.pl, prolog/drl_composition.pl, prolog/json_report.pl
**Tier:** landed

Backed verified end-to-end — the OQ-33 → OQ-46 → OQ-83 → OQ-110 deposit chain TERMINATES; join
coverage both=11/62, flips_only=23, stages_only=4; all 91 backed flips pinned: 82 ε-explained / 9
supp-explained / 0 genuinely unexplained. Operator ruled D-fork branch b NO-OPEN (derived-d stands;
reopen = a backed flip surviving BOTH pins on a future join). Fresh pipeline manifest
2026-06-12T00:59:49Z at `c22ec561` (prior dirty-tree `25d6a637`; flip totals identical). Gotcha:
json_report.pl is a NON-module script — predicates live in user. Evidence
audits/2026-06-11_oq110_residual_join/.

## 2026-06-11 — OQ-99 + OQ-100(a–c) RESOLVED: omega scenarios render authored protocols (subject-bound, fail-loud); report register coherence (qualified confidence labels, rival-P-graded disagreement, self-consistency header)
**Files:** prolog/report_generator.pl, python/enhanced_report.py, python/enrich_pipeline_json.py, agent/orchestrator.py, ISSUES.md
**Tier:** landed

OQ-99: omega scenarios render authored 5-arity protocols, subject-bound + fail-loud
unresolved_source (never Constraint: unknown); plan-correction kept — the facts live in
constraint_<id> modules, NOT user. OQ-100(a–c): qualified confidence labels, rival-P-graded
disagreement header (BAND_DEEP/BAND_MODERATE constants in enrich_pipeline_json.py), fraud header →
DECLARED-TYPE self-consistency; orchestrator regex updated and verified. Commits `6b1092c0` +
`e9872538` (worktree oq99-omega-scenarios); wrong-module sweep filed one finding as OQ-111;
OQ-100(d) subsumed by OQ-101.

---

## 2026-06-11 — OQ-83 RESOLVED: measurement close-out; snapshot_type determinism guard; v7 §4.5 (A)/(B) census; OQ-109/OQ-110 filed
**Files:** ISSUES.md, prolog/transition_paths.pl, docs/deferential_realism_paper_v7.md, audits/2026-06-11_oq83_close/
**Tier:** landed

Operator-gated measurement close-out: R4 ruled SATISFIED (n=6 pilot diff = produced-and-preserved);
Ω_P transferred, not answered (observer Type-B foreclosed per TWO_AXIS; committer C/B → OQ-87).
Classifier-sync item 5: snapshot_type/3 now clears the classify_at_time nb-globals at entry
(determinism-fix-plus-document; witnesses + controls pasted, suite 0 warnings); new ε-sourcing
mismatch challenge_as_commons_maintenance T=5 recorded. v7 §4.5 amended: one (A) data bridge vs ≥3
(B) seam diagnostics. Spin-offs OQ-109 + OQ-110; census substrate = archives/datasets/kernel_v2_test
(archived at `00c639da`). Evidence audits/2026-06-11_oq83_close/.

## 2026-06-11 — Pew-typology review exchange landed: hedging-as-rigor dual, false-summit authoring discipline, OQ-107/OQ-108 filed, OQ-103 escalated
**Files:** docs/technical/build_discipline.md, CLAUDE.md, docs/design/design_discipline.md, ISSUES.md, prolog/testsets/institutional_trust_erosion.pl
**Tier:** landed

Landed: hedging-as-rigor (the under-confident dual) → build_discipline.md + CLAUDE.md synthesis item
(4); false-summit authoring discipline → design_discipline.md §4 (witness:
institutional_trust_erosion.pl:125 authored constraint_claim mountain, engine refused — the refusal
became the essay's spine); OQ-107 (survey-wave witness adapter) + OQ-108 (per-position witness-
coverage report) filed; OQ-103 escalated to load-bearing (trust↔representation shared_victim edge is
corpus-topology, institutional_trust_erosion_report.md:142); "the mint" queued as an OQ-69 ledger
item. Source: agent/analysis/originals/Pew_2026.5.10_political-typology_topline.txt.

## 2026-06-11 — OQ-90 RESOLVED: capture-keyed piton refinement in the FCR branch (piton un-darkened)
**Files:** prolog/signature_detection.pl, prolog/narrative_ontology.pl, prolog/config.pl, prolog/config_schema.pl, prolog/signature_mapper.pl, prompts/constraint_story_generation_prompt_json.md, ISSUES.md
**Tier:** landed

Piton un-darkened: capture-keyed refinement in the FCR branch — piton_candidate/1 (uncaptured ∧
prohibitive fixing_cost) gates a new resolve_with_perspectival_check clause; dr_signature stays
false_ci_rope, only dr_type becomes piton; `piton_refinement_enabled` is a SEPARATE axis from
fcr_override_enabled (dedicated kill-switch). Output delta 0→1: exactly 2 rows tangled_rope→piton
(regulatory_measurement_gap, institutional_trust_erosion); the 4 untracked working-tree testsets
must be committed for the 2-row result to reproduce. Superseded-pending: drl_core.pl:344,403 theater
piton clauses, maxent_classifier.pl:153–155 default_profile, axiom_reachability.py:171,207. Commits
`f2368073`/`64448411`/`fc724ab2`/`3a4e0209`; audit audits/2026-06-11_oq90_piton_refinement/.

## 2026-06-11 — OQ-44 RESOLVED: fail-closed-on-absence ruled (statute for new gates, marker carve-out, common-law for existing); OQ-43 closed; thermal_dissipation_constraint un-certified
**Files:** prolog/signature_detection.pl, prolog/drl_core.pl, python/shared/schemas.py, ISSUES.md
**Tier:** landed

Ruled: STATUTE — new/modified gates fail closed on absence; carve-out — absence→authored provenance
only via positive-control inference at authoring/compile time (suppression_profile precedent), never
emptiness-inference at the read site; existing gates common-law per-instance. Dispositions:
has_viable_alternatives false→unknown (`8b5a34b8`, output-changing — thermal_dissipation_constraint
UN-CERTIFIED, verdict green→red, all 277 diffs single-cause); get_raw_suppression 0→unknown sentinel
+ number/1 guard (`966d53c8`; shared/schemas.py suppression nullable); report-layer 0.0 defaults
conforming as-is. OQ-43 resolved in the same stroke. Witnesses audits/2026-06-11_oq44_policy_close/.

## 2026-06-12 — First-contact gate C-range corrected: slot-count!=32 removed (partial grids are LEGAL); first misfire had halted the pipeline on an OQ-90 flip target
**Files:** python/grid_first_contact_gate.py, python/grid_audit_ledger.json
**Tier:** landed

slot-count!=32 removed from the standing gate (the BATCH addendum's full-grid mandate had leaked in;
partial grids are operator-confirmed LEGAL): C-range = value outside [0,1] OR duplicate slots;
C-flat evaluates the slot-groups present; partial grids pass with a coverage field + prompt-
compliance NOTE. The misfire had HALTED run_pipeline on institutional_trust_erosion (Pew run, 12/32
all-valid — an OQ-90 flip target); now passes as legal partial, OQ-90's two-row delta preserved;
pipeline exit 0 on the 62-corpus. Witness 6/6:
audits/2026-06-12_gate_partial_fix/gate_partial_fix_witness.txt.

## 2026-06-11 — OQ-93 FLIP RULED + EXECUTED: live prompt opt-in grid section; κ gate → first-contact gate; 10 batch stories promoted (corpus 48→58); two latent defects found by promotion
**Files:** prompts/constraint_story_generation_prompt_json.md, prompts/grid_batch_addendum.md, python/grid_first_contact_gate.py, python/grid_audit_ledger.json, python/run_pipeline.py, python/python_test_suite.py, prolog/data_repair.pl, prolog/validation_suite.pl, json/, prolog/testsets/
**Tier:** landed

Flip ruled + executed: live prompt opt-in grid section; the one-time κ gate became the standing
FIRST-CONTACT gate (per-story fail-closed, ledgered in python/grid_audit_ledger.json; C-echo halts
run_pipeline); 10 batch stories promoted, corpus 48→58 — first live-corpus grid consumption
(witnesses first_contact_gate_witness.txt, flip_promotion_witness.txt, flip_promotion_suite.txt).
Two latent defects found by promotion and fixed: data_repair:grid_provenance read measurement/5 with
the interval ANONYMOUS (56/58 cross-reads once ten grids coexisted; now interval-scoped) and
python_test_suite's unanchored interval regex matched prose (phantom test IDs; now anchored to the
compiled fact form). TRIPWIRE: every pre-promotion 0-diff baseline is of-its-substrate (143→153
json, 48→58 corpus) — re-run before reuse.

## 2026-06-11 — OQ-93 grid migration LANDED end-to-end (stages A–D + coverage read + shim retirement); OQ-96/OQ-101/OQ-102 closed with it; intent sub-fork filed as OQ-106
**Files:** schemas/constraint_story_schema.json, python/generate_constraint_pl.py, prolog/coercion_projection.pl, prolog/pattern_analysis.pl, prolog/intent_engine.pl, prolog/report_generator.pl, prolog/signature_detection.pl, prolog/drift_report.pl, prolog/diagnostic_summary.pl, prolog/json_report.pl, prolog/narrative_ontology.pl, prolog/config.pl, prolog/config_schema.pl, prolog/scenario_manager.pl, prolog/data_repair.pl, prolog/data_verification.pl, prolog/domain_priors.pl, python/enhanced_report.py, python/run_pipeline.py, python/domain_priors.py, python/shared/schemas.py, python/tensions_ledger.py, agent/c-orchestrator.py, agent/generate_grid_batch.py, prompts/grid_batch_addendum.md
**Tier:** landed

Stages A–D landed end-to-end: schema coercion_grid + basis rider; compiler *_grid_NN emission with
fail-loud integrity (143/143 byte-identical); coverage read — system_gradient's []→0.0 fabricated
default KILLED, empty reads → OPEN; Stage C N=10 batch PASS 0/10 excluded (gradient compound-guard
bug fixed en route); Stage D level_gradient_divergence wired into FCR/FSM + extraction-blindness
omega; shim retirement closes OQ-96 (per-class counts identical, justified-wording diff recorded).
OQ-102 closed (basis chain + drift-severity confidence) and OQ-101 closed (tensions_ledger.py
replaces _step_essay); intent sub-fork → OQ-106. Pending-at-entry: the live-prompt flip (batch
parked in audits/2026-06-11_oq93_grid_migration/grid_batch/). Audit package
audits/2026-06-11_oq93_grid_migration/; branch oq93-grid-migration, commits `bc41e8f4..`.

## 2026-06-11 — Backed semantics BUCKETED (follow-on to the OQ-46 close): compiler-stamped suppression_profile(static) sanction marker; OQ-105 filed; OQ-37 piton vacuous-green fixed
**Files:** prolog/drl_composition.pl, prolog/narrative_ontology.pl, python/generate_constraint_pl.py, prolog/data_validation.pl, prolog/testsets/thermal_dissipation_constraint.pl, ISSUES.md
**Tier:** landed

SuppBacked bucketed, keyed on the compiler-stamped suppression_profile(C, static) sanction marker
(never emptiness-inference): marker-sanctioned scalar backs / grid-misalignment substitution
excluded (→ OQ-105) / unmarked seriesless fails closed. Decision witness: bucketed = 59 flips / 20
fab_adjacent vs blanket 79/0 (laundering); scalar==series-endpoint 37/39 (0 violations); pipeline
A/B 30 diffs = 28 backed_times + 2 manifest. Also fixed the OQ-37 piton vacuous-green (unconditional
"No pitons detected" → VACUOUS notice + joined-table sizes). Commits
`00040bb9`/`b0a0e380`/`609dbb47`; evidence audits/2026-06-11_oq46_backed_reconciliation/.

## 2026-06-11 — OQ-46 RESOLVED: the classify_at_time scalar suppression fallback is SANCTIONED (operator ruling), not a retirable stopgap; OQ-46's premise contradicted the live generation prompt
**Files:** prolog/drl_composition.pl, docs/technical/classify_at_time_wiring.md, prompts/constraint_story_generation_prompt_json.md, ISSUES.md
**Tier:** landed

Operator ruled: accept the prompt's design — since `220739b8` the prompt
(constraint_story_generation_prompt_json.md:457) deliberately authors scalar-only suppression for
static-enforcement stories, so the retirement premise never terminates. Read ladder permanent:
temporal at T → scalar-as-constant Backed=false → fail-closed unknown; deletion counterfactual would
flip 16/46 timelines; snapshot_type/degradation_chain have zero consumers (positive-controlled).
Comment-only edits (STOPGAP → sanctioned); wiring doc §1 re-ruled; OQ-33/OQ-40/OQ-41 cross-refs
updated; the two *_contradictions files explain the 48/46 denominator gap. Evidence
audits/2026-06-11_oq46_close/ (branch oq46-ruling).

## 2026-06-11 — Tripwire: the moderate→yellow verdict cap is confirmed-but-never-stressed; re-rule evidence arrives with the first correction-grade signature on a base-GREEN constraint
**Files:** prolog/diagnostic_summary.pl, prolog/signature_detection.pl
**Tier:** tripwire

Promoted to CLAUDE.md Architecture Invariants 2026-08-10 (beside the verdict_join rule).
Verdict: zero moderate caps have ever shipped (all 13 correction carriers base ≥ yellow); the
first correction-grade firing on a base-GREEN constraint is the deferred re-rule evidence —
re-run `audits/2026-06-11_oq98_verdict_join/histogram_gate.pl` and surface to the operator.
Cross-listed in OQ-93's fire-on-migration witnesses (kappa CONDITIONAL tail is the other
dormant OQ-98 path).

## 2026-06-11 — OQ-98 RESOLVED: report headline verdict is now verdict_join (Prolog-side join over alerts + provenance, serialized with raw inputs); schema_version 1→2
**Files:** prolog/diagnostic_summary.pl, prolog/signature_detection.pl, prolog/json_report.pl, prolog/report_generator.pl, python/enhanced_report.py, python/run_pipeline.py, python/shared/schemas.py, ISSUES.md, audits/2026-06-11_oq98_verdict_join/
**Tier:** landed

Headline = diagnostic_summary:verdict_join/3 (base verdict + severity-floored alerts via
signature_grade/severity + grid/measurement provenance), serialized as a SIBLING of
diagnostic_verdict; enhanced_report headlines the join, prints per-alert reconciliation, renders
[UNJOINED] on stale artifacts; schema_version 1→2. Corpus effect: 8/48 headlines changed (6
green→red, 2 yellow→red, all severe claim-mismatch), zero moderate caps; P1 probe ruled BRANCH A —
no diagnostic subsystem is grid-fed, so grid-diet lines carry [CONDITIONAL] tags. Tripwire promoted
to CLAUDE.md Architecture Invariants. Commits `e8ab707b` → `170db693` → `ce9a26ec`; witnesses W1–W4
+ 2 falsifiers audits/2026-06-11_oq98_verdict_join/.

## 2026-06-10 — OQ-95 resolved: constraint_neighbors/3 now fail-closed on phantom (zero-fact) constraints; giant_comp edges scoped to enumerated nodes; domain_registry throw hit independently (folded into OQ-96 at merge)
**Files:** prolog/drl_purity_network.pl, prolog/giant_component_analysis.pl, prolog/tests/test_phantom_neighbor_filter.pl, prolog/tests/test_forecloses_fpn_injection.pl, ISSUES.md, audits/2026-06-10_oq95_phantom_node_fix/writeup.md
**Tier:** landed

constraint_neighbors/3 made symmetric fail-closed on phantoms via phantom_subject/1 (neither
constraint_claim/2 nor constraint_metric/3); giant_comp edges scoped to the enumerated node set
(component > node-count impossible by construction). Witnesses: largest component 118.9%→56.8% live,
259.9%→89.2% on original_v6; gc edges 75→49 = exactly the 26 dangling affects_constraint/2 facts;
test_phantom_neighbor_filter.pl 4/4; fpn_injection 6/6; suite 39/39 (re-witnessed post-merge).
Contract change: a synthetic test constraint now needs a constraint_claim/2 to join the network.
domain_registry throw hit independently — folded into OQ-96 at merge (.gitignore:8 fossil,
run_pipeline.py:268 Pattern-1 producer, domain_priors.py --output absolute default). Evidence
audits/2026-06-10_oq95_phantom_node_fix/writeup.md.
## 2026-06-11 — OQ-33 RESOLVED: row-23 fail-close re-witnessed clean on live + kernel_v1; halt→disposition→control-gated clean re-scan; .gitignore unanchored-outputs tripwire found
**Files:** ISSUES.md, audits/2026-06-11_oq33_close/, prolog/drl_composition.pl, prolog/archives/pre_reset_outputs/, audits/2026-05-30_authoring_closure_fabricated_defaults/tripwire_fabricated_defaults_results.json, .gitignore
**Tier:** tripwire

Close re-witnessed clean: live 209 rows and kernel_v1-overlay 3,497 rows both 0 unknown-floor / 0
residual-0.5, every census carrying its own positive controls; OQ-46 annotated with live coverage
(7/46 scalar-only). Correction-key: the `drl_composition.pl:191-197` figures 471/562/91/0 are from
a never-archived 562-testset working tree (`b5ccee0d`), NOT kernel_v1 — pin the substrate (corpus
+ commit) for any exact-match expectation. Close path: HALTED on Probe D (4 pre-reset artifacts in
`outputs/`); operator disposition executed sha256-verified (archives →
`prolog/archives/pre_reset_outputs/`; the tripwire JSON moved into
`audits/2026-05-30_authoring_closure_fabricated_defaults/`); re-scan of 1,055 JSONs witnessed-
clean with in-run archive-side controls. The unanchored-`outputs/` .gitignore tripwire was
RESOLVED same day (`09390f0f`, rule anchored `/outputs/`; the 25
`audits/2026-02-25_spectral_laplacian/outputs/` evidence files, gitignored since creation,
recovered); residual citation-dangling routes → OQ-104. Evidence: `audits/2026-06-11_oq33_close/`.

## 2026-06-10 — External-review triage (two batches): OQ-98–103 filed; auto-essay synthesis ruled out (ledger replaces it); two topic runs committed under a live-witnessed gate
**Files:** ISSUES.md, audits/2026-06-10_external_review_vote_market/, audits/2026-06-10_external_review_xprize/, KNOWN_STATE.md, prolog/validation_suite.pl, agent/c-orchestrator.py
**Tier:** landed

Two batches triaged (external output = hypothesis, verified first): batch 1 (vote-market,
`2d54826c`) → OQ-98/99/100 + OQ-44/OQ-93 notes; batch 2 (XPrize, `96113b05`) → OQ-101/102/103 +
OQ-94 cross-ref. Load-bearing ruling: CUT orchestrator step 6 (Sonnet auto-essay) — the essay FORM
collapses plurality; deterministic tensions ledger replaces it (OQ-101); synthesis-fidelity
checklist lives in audits/2026-06-10_external_review_xprize/README.md. Runs committed under a live-
witnessed gate (run_dynamic_suite over 48, exit 0 —
audits/2026-06-10_external_review_vote_market/gate_witness.txt); essays/2026-06/who_owns_younger.md
left untracked; staged plan ~/.claude/plans/i-ran-an-article-merry-lagoon.md.

## 2026-06-10 — OQ-92 RESOLVED: gain_flow receipt surface live end-to-end (schema→compiler→prompt→batch→gates); GAP-10 closed; OQ-90 Steps 2–4 unblocked
**Files:** ISSUES.md, docs/design/design_gaps.md, prompts/constraint_story_generation_prompt_json.md, prolog/narrative_ontology.pl, prolog/drl_core.pl, prolog/maxent_classifier.pl, prolog/signature_detection.pl, prolog/data_repair.pl, prolog/testsets/gfbatch1/, audits/2026-06-10_oq92_step3_preregistration/
**Tier:** landed

gain_flow receipt surface live end-to-end: Stage C promoted stakeholders[] + six_questions + the
receipt surface into the LIVE generation prompt (additive; OQ-83 R4 control arm intact); first batch
gfbatch1 6/6 author gain_flow + fixing_cost, 0 diffuse, referential integrity clean; diffuse audit
0/0 observed — vacuous pass stated as vacuous. Stage D: constraint_captured/1 + OQ-94 benignity
gates rows 1–3 + maxent scaffold spec, two-sided controls all landed; fabrication-ban grep witnessed
in data_repair.pl; warning gate fired on a deliberate drift (allowlist 849→852). GAP-10 closed;
OQ-90 Steps 2–4 unblocked. Prereg audits/2026-06-10_oq92_step3_preregistration/.

## 2026-06-10 — OQ-96 interim landed (shim OFF, suite green, warning gate wired) + OQ-93 viability probe: gradient cut-bug found and fixed; all pinned values exact post-fix; intent top verdict range-dead witnessed
**Files:** prolog/config.pl, prolog/config_schema.pl, prolog/scenario_manager.pl, prolog/data_repair.pl, prolog/data_verification.pl, prolog/domain_priors.pl, prolog/coercion_projection.pl, python/run_pipeline.py, python/load_warning_gate.py, prolog/load_warning_allowlist.txt, audits/2026-06-10_oq93_grid_viability_probe/
**Tier:** tripwire

Standing: `grid_shim_enabled=false` (no injection/imputation; the throw-only `domain_registry`
refs removed); `python/load_warning_gate.py` + `load_warning_allowlist.txt` wired into
run_pipeline — never `grep -v Warning`. The OQ-93 probe (prereg `e7e78a1b`; FINDINGS in
`audits/2026-06-10_oq93_grid_viability_probe/`) found and fixed the `time_point_in_interval/2`
"(Optimized)" cut that made EVERY gradient ever computed fail into the `[] → 0.0` fabricated
default; post-fix all pinned values exact; `structural_coercive_intent` witnessed RANGE-DEAD;
rulings: intent top verdict RETIRED, keep-and-migrate for the masking/naturalization family,
imputation killed; interval scoping landed (leakage 312.5→0). Both channel pathologies ([]→0.0,
grep -v Warning) are PROMOTED — CLAUDE.md Build Discipline Pattern 6. Riders: once/1 is defense-
in-depth never primary semantics (stage-2 compiler enforces the duplicate-slot contract); partial-
grid answer = coverage-carrying G_sys + consumer-named-level requirements (witnessed 8/32 grid
read as full-system increasing_coercion).

## 2026-06-10 — OQ-94 read-site pass complete: rule sorted 12-file consumer surface; benignity-certification family escalated; prior 7-file census was head-truncated
**Files:** ISSUES.md, audits/2026-06-10_oq94_readsite_pass/READSITE_PASS.md, prolog/drl_core.pl, prolog/maxent_classifier.pl, prolog/signature_detection.pl, python/issues_status.py
**Tier:** correction-key

Census correction first: the recorded "seven-consumer list" was `head -15`-TRUNCATED — the
untruncated census finds 12 files / 33 sites, the concealed ones most load-bearing
(`drl_core.pl:346`/`:373`, the maxent boolean_spec mirror, omega1_audit); a probe-scope statement
must name its output limits. Sort: the NL/FSM mountain-likeness gates SOUND; the tangled_rope
cell, decay detection, `separability_factor`, and two NAF-voids FORBIDDEN; benignity-certification
ESCALATED then RULED GATE (rows 1–3; estimator-classifier congruence: any drl_core ruling lands in
maxent's boolean_spec same change; Q1 "0/N observed" never "clean"). Stages A–B landed same day
(8/8 schema cases, 0-diff 134/134); standing fact: 91/134 `json/` specs fail the CURRENT schema
(latent, expected residue). Bonus finds: `data_repair.pl:124-168` fabricates
`constraint_beneficiary` from metrics (OQ-93 circularity); `constraint_bridge.pl:96` first
gain_flow-migration candidate; `issues_status.py` now fails on duplicate OQ labels. Evidence:
`audits/2026-06-10_oq94_readsite_pass/READSITE_PASS.md`,
`audits/2026-06-10_oq92_step3_preregistration/PREREGISTRATION.md`.

## 2026-06-10 — OQ-81 ruled SUPPRESS and wired: reading-typed wave-upstreams dropped at seed build; A/B finds verdict import in the gradable channel (theater_ratio), absorbed before the categorical
**Files:** agent/generate_kernel_corpus.py, agent/c-orchestrator.py, agent/story_generator_base.py, ISSUES.md, audits/2026-06-10_oq81_reading_upstream_recon/
**Tier:** landed

Ruled SUPPRESS and wired: _flat_seeds_from_manifest drops reading-typed deps at both read sites (+
same predicate in the serial escape hatch, code-read sync only). Recon: ZERO historical exposure.
A/B (3 arms × 3 reps, injected verdict ≠ hypothesis): claimed_type held 9/9 snare, but the injected
verdict pulled authored theater_ratio 0.690→0.513 — verdict import in the GRADABLE channel, absorbed
before the categorical (categorical sticky, not safe; R-arm prose = positive control). Standing
cautions: injection-channel asymmetry is an instance (n=3), not an effect size; the CSR line poisons
vocabulary-based leakage probes in ALL arms. Full chain
audits/2026-06-10_oq81_reading_upstream_recon/ (RECON → AB_PLAN → AB_RESULTS → WIREUP).

## 2026-06-10 — OQ-77 closed: giant_comp SIGSEGV not serially reproducible (10/10 at exact crash size n=39; archives to n=3380) — concurrency artifact, operational rule promoted; OQ-95 filed (phantom network nodes)
**Files:** ISSUES.md, CLAUDE.md, prolog/giant_component_analysis.pl, prolog/drl_purity_network.pl, python/run_pipeline.py, audits/2026-06-10_oq77_serial_kill_condition/writeup.md
**Tier:** landed

Pre-registered kill condition executed: serial 10/10 rc=0 at the exact crash size n=39 (byte-
identical), 12/12 under 12-way co-residency, serial archive runs at kernel_v1 n=1106 + original_v6
n=3380 ×3 byte-identical → resolved as a concurrency artifact; one-pipeline-at-a-time rule promoted
to CLAUDE.md Running the System. Reopen path: any SERIAL segfault. Side-finding filed as OQ-95:
phantom network nodes (25 phantom atoms live, component 118.9%; ~2.6× on original_v6). Evidence
audits/2026-06-10_oq77_serial_kill_condition/writeup.md.

## 2026-06-10 — OQ-92 rulings recorded + step-2 gain-flow prototype PASSED 8/8: capture and fixing_cost separate on authored fields; step-3 surface build unblocked (OQ-92/OQ-90/GAP-10)
**Files:** ISSUES.md, docs/design/design_gaps.md, audits/2026-06-10_gain_flow_prototype/PREREGISTRATION.md, audits/2026-06-10_gain_flow_prototype/FINDINGS.md
**Tier:** landed

Rulings recorded (`4e04c2dc`): (a) build the authored gain-flow surface prototype-first; (b) ONE
authoring surface, TWO fields (gain_flow + fixing_cost; the binary-bit argument recorded as REJECTED
to prevent re-citation); tri-valued provenance authored-gain-to-NAMED-seat / explicit-diffuse /
absent-fails-closed; malformed-gain absorbs into fail-closed with a schema-rejection validation
item. Step-2 prototype (prereg `eb24a927`, eight-control battery): Outcome 1 PASS 8/8 — case 5 vs 4
witnessed fixing_cost load-bearing, OQ-90's decisive pre-wiring control discharged. Promotions:
scaffold-push collision homed as OQ-94; diffuse-gate tolerance/sample RESERVED for operator at
step-3 prereg. Evidence audits/2026-06-10_gain_flow_prototype/ (PREREGISTRATION.md, FINDINGS.md).

## 2026-06-10 — OQ-57 re-witnessed post-reset: resolution holds; original behavioral witnesses were pre-reset/corpus-specific, now superseded by a corpus-independent positive control
**Files:** prolog/drift_events.pl, ISSUES.md, audits/2026-06-10_oq57_live_rewitness/FINDINGS.md
**Tier:** correction-key

OQ-57's fix re-witnessed (the original behavioral witnesses ran on the corpus reset 2026-06-05):
the `drift_events.pl:236` `domain_priors:` qualifier is durable — the pre-fix qualifier still
throws (diagnostic positive control, probe not vacuously clean); the original emitter set
reproduced exactly on kernel_v1 (kodashim byte-identical); a corpus-independent synthetic positive
control added (the witness the original entry lacked); 0/4,525 throws across live + archives.
Tripwire carried, NOT promoted (corpus-state-specific, self-resolving): the `internalized_piton`
clause is UNREACHED on the live corpus — "no drift throw" is a Pattern-5 vacuous pass until a low-
extraction/high-theater constraint re-enters; check reachability before claiming exercised.
Evidence: `audits/2026-06-10_oq57_live_rewitness/FINDINGS.md`.

## 2026-06-09 — OQ-93 opened + mitigated: imputation shim diagnosed (unmigrated v3.4 grid contract) and made visible via three-bucket provenance threading
**Files:** prolog/data_repair.pl, prolog/scenario_manager.pl, prolog/test_harness.pl, prolog/intent_engine.pl, prolog/report_generator.pl, ISSUES.md, audits/2026-06-09_imputation_shim_census/census.md
**Tier:** landed

Shim diagnosed as an unmigrated v3.4 grid contract: empty intersection — 0/32 grid points
authorable, ever, corpus-wide; fires only via scenario_manager:load_and_run; fabrication-fed
products are [INTENT] / verification gate / κ (MaxEnt is authored-fed). Phase 2 visibility landed
(witnessed): three-bucket [PROVENANCE] line — authored / injected-0.5 / imputed (a binary split
would launder injection into authored, operator correction) — plus stray-anchor [WARN] and diet
flags; report regen diff = provenance-lines-only; run_dynamic_suite 0 errors / 0 warnings. Producer-
vs consumer-side migration left as the unruled OQ-93 fork. Census
audits/2026-06-09_imputation_shim_census/census.md.

---

## 2026-06-09 — OQ-80 + OQ-08 closed: generate-step token totals threaded (hard-0 retired); DR/CS Π-asymmetry annotated in both mismatch report layers
**Files:** agent/generate_kernel_corpus.py, agent/c-orchestrator.py, prolog/json_report.pl, python/enhanced_report.py, python/tests/test_token_acc_threading.py
**Tier:** landed

OQ-80: token totals threaded via an optional token_acc out-param (None = NOT measured, never 0;
summed at receipt incl. parse failures); the hard 0 + "unthreaded" note retired. Witness:
python/tests/test_token_acc_threading.py (all three cases pass). OQ-08: cs_drift_mismatch_note
emitted (json_report.pl) + rendered (enhanced_report.py) — Π-asymmetric by design (DR instance-blind
at the fixed analytical context, CS context-free authored facts); witnessed both directions on each
layer; eventual permanent home = the OQ-15 mediator.

---

## 2026-06-09 — Three doc-sync OQs closed with witnesses: OQ-07 (mismatch candidate runtime-probed SILENT, blocking conjunct named), OQ-28 (seat-theorem amendment provenance), OQ-14 (bridge unblessed; mediator is the decided join)
**Files:** ISSUES.md, docs/seat-theorem-v1.md, docs/design/two_axis_architecture_v7.md, prolog/cs_drift_mismatch.pl
**Tier:** landed

OQ-07: candidate UID runtime-probed SILENT on archives/datasets/kernel_test (positive control: 11
corpus-wide firings); cs_is_metric_stable FAILS — the blocking conjunct named; verdict
architecturally-possible-but-not-this-case (audits/2026-06-09_oq07_mismatch_runtime_probe/). OQ-28:
docs/seat-theorem-v1.md Amendment-provenance section (witness asymmetry: §3 run-grounded via
test_forecloses_fpn_injection.pl; §5/§8 scope-declarations). OQ-14:
docs/design/two_axis_architecture_v7.md amended — the influences bridge unblessed (16 cross-axis
surfaces in 7 modules); the OQ-15 mediator is the decided-but-unbuilt join; three grep-enforceable
invariants recorded.

---

## 2026-06-09 — Capture-cut discriminating control HALTED (Outcome 2): `has_computed_capturer` proxy false-positives; capture needs an authored gain-flow surface (OQ-92 / GAP-10, gates OQ-90)
**Files:** ISSUES.md, docs/design/design_gaps.md, prolog/stakeholder_seats.pl, prolog/constraint_indexing.pl
**Tier:** correction-key

The pre-registered Step-1 control for OQ-90's capture cut → Outcome 2 HALT: the cut fires TRUE on
a mild-favorable non-capturer and an uncaptured DMV agenda_setter — χ
(`extractiveness_for_agent_d/4`) is extraction-FROM-seat, not gain-TO-seat, and every beneficiary-
side role gets low d, so the cut degenerates into "has a beneficiary-side-role seat at all";
`constraint_beneficiary/2` even pushes a capturer toward scaffold. Capture is NOT computed-
representable from current signals — needs the authored gain-flow surface (OQ-92 / GAP-10, gating
OQ-90 Steps 2–4); the proxy was NOT shipped. Promotion test applied in-entry: correction-key only
(the cut is rejected, not pending); covered at `stakeholder_seats.pl:86–88` + GAP-10/OQ-92.
Witnesses: `audits/2026-06-09_capture_axis_cut_control/` (PREREGISTRATION.md, FINDINGS.md).

---

## 2026-06-10 — Cell controls (witnessed): snare is capture-blind (`Supp ≤ 0.2` is not the piton discriminator); coordination "non-rope" cases scatter (FSM vs FCR) — falsification-grade; rebuild held (OQ-90/OQ-91)
**Files:** prolog/signature_detection.pl, docs/repair_dynamics.md, ISSUES.md
**Tier:** correction-key

Three pre-registered cell controls settled two theory claims BEFORE they landed: the DMV witness
(designed, enforced Supp 0.5, no concentrated capturer → snare) proves `Supp ≤ 0.2` is NOT the
piton discriminator and snare is capture-blind — capture and suppression separable on this witness
("orthogonal across the range" is the opened hypothesis, not established). The coordination non-
rope cases SCATTER (emergent → `false_summit_mountain`, designed-but-unmaintained →
`false_ci_rope`): "emergent coordination = one cell / piton's mirror" FALSIFIED; FSM home-vs-
shadow stays OPEN. Rebuild held for operator go (OQ-90/OQ-91); method: each control pre-registered
before the bash call. Witnesses: `audits/2026-06-
10_signature_liveness_crosscorpus/{dmv_cell_control.out,desirepath_cell_control.out}`.

## 2026-06-10 — Piton: agenda_setter is a BETTER proxy (the fixer role), but extraction<fixing_cost stays uncheckable; build as computed false_ci_rope refinement — OPEN pending the fixing_cost control (OQ-90)
**Files:** prolog/signature_detection.pl, prolog/stakeholder_seats.pl, prompts/constraint_story_generation_prompt_json.md
**Tier:** correction-key

Two in-conversation overreaches corrected: the piton gate's `resistance > 0.2` is CORRECT (a lossy
symptom-proxy, not sign-inverted), and `agenda_setter` (d=0.12, populated 22/57) is a better fixer
proxy but carries only ONE of the two piton terms — `extraction < fixing_cost` stays uncheckable,
so "representable via the stakeholder layer" was OPEN (lossy both directions). Design (operator-
ruled; spec in OQ-90, landed 2026-06-11): piton ⊂ `false_ci_rope` refined in-branch; the no-
capture test is COMPUTED per-seat χ, never authored beneficiary-absence (Pattern-5 / OQ-83 R3);
prompt fix non-leaky (drop the `theater_ratio ≥ 0.70` recitation — threshold-leakage). The build
tripwire (verify the `chi_for_stakeholder/3` sign convention before `seat_captures/1`, DMV-vs-
capturing positive control) was discharged by the OQ-90 build.

## 2026-06-10 — Cross-corpus signature-liveness sweep: 7/12 signatures LIVE, 5 dark everywhere; the fail-closed fix makes archive sweeps runnable (OQ-89)
**Files:** prolog/signature_detection.pl, prolog/corpus_loader.pl, audits/2026-06-10_signature_liveness_crosscorpus/
**Tier:** correction-key

Corrects the naive "doesn't fire on live n=34 ⇒ dead" read: swept `constraint_signature/2` across
four corpora (~5,222 stories, 0 throws — the 2026-06-09 fail-closed fix makes archive sweeps
safe). 7/12 signatures LIVE (natural_law 404 on v6 / 26 on kernel_v1, false_summit_mountain,
false_natural_law 15 on v5 — all zero on live = live-but-narrow); 5 DARK everywhere
(`coordination_scaffold`, `piton_signature`, `constructed_low_extraction`,
`constructed_constraint`, `ambiguous`) — evidence feeding the value question, NOT a cruft verdict
(Unwired ≠ worthless). Consistency: NL=404 reproduces the OQ-43 figure; FNL=0 on kernel_v1
corroborates the OQ-70 fix. Counts are liveness, never prevalence (OQ-70 bait, OQ-25 ID-reuse,
schema-drift abstention); the overlay recipe is PROMOTED to CLAUDE.md Corpus Loading. Matrix:
`audits/2026-06-10_signature_liveness_crosscorpus/MATRIX.md`.

## 2026-06-09 — `accessibility_collapse`/`resistance` now REQUIRED for all constraint types; `get_metric_average` fail-closes to `unknown` (was 0.5); 3 articles regenerated (OQ-89)
**Files:** prolog/signature_detection.pl, schemas/constraint_story_schema.json, prompts/constraint_story_generation_prompt_json.md, python/generate_constraint_pl.py, agent/c-orchestrator.py
**Tier:** landed

Root cause (audits/2026-06-08_coordination_washing_clean_pass/): the metrics were never authored for
non-mountains and get_metric_average defaulted to 0.5 > snare_epsilon_floor 0.46 — fabricating
constructed_high_extraction from no data. Landed: schema + prompt REQUIRE both metrics for ALL types
(fallback validator made consistent); engine fail-closes — 0.5→unknown, abstain clause, number/1
guards (0 throws; anti-over-abstain control byte-identical); 3 articles regenerated
(world3/magnifica/china; V5 substitution B==C for all 16 — fix is structural, not verdict-changing).
Residuals (OQ-89): full re-runs RE-DECOMPOSE into different axes (orphans left in place per operator
ruling; 9 corpus members abstain to unknown); ~94/116 legacy json/ lack the metrics; class
generalization deferred (cross-ref OQ-43/44).

## 2026-06-08 — Flat router stably under-routes a COUPLED methodological kernel (World3); false-mountain (mountain→rope) is a candidate missed-kernel signal (OQ-88)
**Files:** agent/c-orchestrator.py, agent/generate_kernel_corpus.py, ISSUES.md
**Tier:** correction-key

Routing discrimination works (china + World3 → FLAT; magnifica → KERNEL, seat layer reaching the
essay), but the flat path has a witnessed blind spot: World3's load-bearing policy-REGIME seat
routed stably FLAT across 2 samples — the gate decomposes a coupled kernel into independent axes +
epistemic omegas, dropping the coupling that makes it a kernel. Actionable finding: flat-routed ∧
false-mountain (authored mountain → computed rope, conf 0.01, witnessed 2× incl.
`demographic_skill_mismatch`) = candidate kernel false-negative → OQ-88 (N=2 is the positive
control; a negative-control sweep REQUIRED before auto-routing, else OQ-79's kernel-liberal over-
routing one level up; OQ-88 mitigated 2026-07-04). Also logged: a magnifica reading carrying 3
DANGLING `cs_reading_relation` edges (naming drift — the OQ-58 integrity sweep is skipped on the
no-scope/kernel path).

## 2026-06-08 — Register OQ-83 committer-stage-time / observer-residual fields in pipeline schema
**Files:** python/shared/schemas.py, prolog/json_report.pl
**Tier:** landed

The four OQ-83 emissions — cs_reference_frame, cs_drift_moment, cs_drift_gap (commit ef5a9188) and
temporal_residual (de3736a6) — added to PIPELINE_FIELDS as nullable declarations, ending ~280 [WARN]
unexpected-field lines per run. Witness: validate_pipeline_output + validate_enriched_pipeline both
0 errors / 0 warnings; producer side (json_report.pl) unchanged — schema caught up to the emitter,
not the reverse.

## 2026-06-08 — make_brief: source-abstraction tool for oversized/refusing inputs (canonical llm_call; measured ingest ceiling; STOP-by-default refusal)
**Files:** agent/llm_call.py, agent/make_brief.py, agent/c-orchestrator.py
**Tier:** tripwire

Built `agent/llm_call.py` (THE canonical Anthropic call path, consolidating the fix-#1 refusal
detection `7e85b261` into one spot — new callers import `agent.llm_call`, never the orchestrator,
whose hyphenated filename blocks import), `agent/make_brief.py` (NEUTRAL structural compression,
no READINGS partition, map-reduce above ~250 KB), and asymmetric orchestrator triggers: SIZE
auto-briefs only above the MEASURED ingest ceiling (`_ingest_decision`; decompose binds, ~175K
tok); REFUSAL stops by default, `--auto-bypass-refusal` opt-in with logged witness. Tripwires now covered at the edit sites (make_brief.py
header; `_ingest_decision` comments): a brief is LOSSY — never feed one when the doc fits whole
(don't reintroduce a KB default below the measured ceiling; magnifica feeds WHOLE); a neutral
brief of a SINGLE-VOICE source under-routes to flat without research grounding (witnessed spacex
S-1 — research is load-bearing for kernels from single-voice docs, and a `--skip-search` manifest
comparison is not apples-to-apples).

## 2026-06-08 — Type-A snapshot floor + observer residual detector landed (time-aware d; ε-driven flips are NOT empty — 56/100)
**Files:** prolog/constraint_indexing.pl, prolog/drl_composition.pl, prolog/transition_paths.pl, prolog/temporal_residual.pl, prolog/json_report.pl, prolog/stack.pl, audits/2026-06-08_typea_template_extensibility/, docs/deferential_realism_paper_v7.md
**Tier:** landed

Landed derive_directionality_at/4 + effective_time/3, classify_at_time/5 surfacing snap(...), snapshot_type sync, and
NEW read-only temporal_residual.pl (emitted per constraint by json_report). Finding: the residual is NOT empty —
56/100 constraints, 155 flips, all observer-metric-driven at frozen d. V3 caveat: full classify_at_time ≡
snapshot_type is FALSE (3 mismatch points at default context, sync OPEN). Pointers: audits/2026-06-08_typea_template_extensibility/
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-06-08 — Observer-side temporal review: the DR "trajectory" is mostly dark; three "defects" dissolved; three deferrals are ONE coupled ruling gated on time-varying-d
**Files:** prolog/drl_composition.pl, prolog/transition_paths.pl, prolog/drift_events.pl, prolog/cs_kernel_registry.pl, ISSUES.md
**Tier:** correction-key

Pre-rebuild observer-temporal review (merged late from worktree `sdm-temporal-records`; superseded
in part: scalar-as-constant SANCTIONED / OQ-46 resolved 2026-06-11; OQ-83 resolved →
OQ-109/OQ-110; the time-varying-d D-fork ruled NO-OPEN at OQ-110). Still-current findings: the
prior 471/562 coverage figure was pre-reset STALE; `BaseX=0.5` is REACHABLE-BUT-LOCKED (OQ-41 rows
24–25 corrected); the DR trajectory classifier was DORMANT positive-controlled
(`constraint_history`/`snapshot_type`/`degradation_chain` zero callers — later the OQ-182 revive
arc); fail-closed-vs-impute is the OQ-44 once-for-class ruling; the three deferred temporal
threads were ONE coupled ruling gated on time-varying-d (recorded on OQ-83, with the
check_capture_between launder mechanism). Meta (OQ-85 instance): the live load-bearing surface is
smaller than the activity around it — the rebuild is the carry-forward-vs-shed decision point.

## 2026-06-07 — Stakeholder-layer migration Pass-1 audit: computed path ignores authored perspectives (controlled null); straitjacket witnessed; mandatrophy surface is a dangling wire
**Files:** prolog/constraint_indexing.pl, prolog/drl_core.pl, prolog/constraint_data.pl, prolog/probe_harness.pl, prolog/inferred_coupling_protocol.pl, prolog/drl_purity_network.pl, prolog/reading_diff.pl, prolog/narrative_ontology.pl, python/generate_constraint_pl.py, schemas/constraint_story_schema.json, audits/2026-06-07_stakeholder_layer_migration/
**Tier:** landed

Pass-1 audit: the computed classification path ignored authored perspectives (flip byte-identical 162/162; ε-overlay
control moved every register) → stakeholder layer landed as an additive refactor (schema stakeholders[], compiler
constraint_stakeholder/7, engine seat layer); mandatrophy surface a dangling wire; 4c pilot flips were a resolution
artifact. Pointers: audits/2026-06-07_stakeholder_layer_migration/, `6f997d71`/`3641ae71`, OQ-83 R1–R5, OQ-84, OQ-85, OQ-86, OQ-87
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

---

## 2026-06-06 — Kernel-first router: `_step_decompose` now uses the PRIMED scope prompt (construction-as-classifier)
**Files:** agent/c-orchestrator.py, agent/generate_kernel_corpus.py, outputs/kernel_first_phase0/PHASE0_READOUT.md
**Tier:** tripwire

`_step_decompose` no longer builds the unprimed §3-independence prompt — it calls gkc
`_scope_user_prompt` (the PRIMED kernel-question prompt; single source, both front-ends share it),
closing OQ-79 mechanism-2 (the flat-miss that silently flattened magnifica). Witnessed: magnifica
→ is_contested_kernel=true (3 readings) where the unprimed path flattened; flat topic → reasoned
rejection; A3 grounding-leg dropped (wrong instrument). Both tripwires PROMOTED to CLAUDE.md
Critical Distinctions: never revert to the unprimed prompt (silently re-flattens genuine kernels),
and a kernel-positive means "admits a foundational construction", dominance UNJUDGED (kernel-
LIBERAL, uncurated accrual; seated dominance stage deferred). Phase 0 + widen evidence + ruling:
`outputs/kernel_first_phase0/PHASE0_READOUT.md`.

## 2026-06-06 — Generation-backend unification: c-orchestrator routed through the shared backend; the kernel-dropping fork DELETED
**Files:** agent/c-orchestrator.py, agent/generate_kernel_corpus.py, agent/story_generator_base.py, python/audits/capture_generation_payloads*.py
**Tier:** landed

The kernel-dropping fork (OQ-79 mech-1) healed by DELETION:
generate_kernel_corpus.generate_from_manifests is the single manifest→corpus path (seed-type
dispatch; c-orch _step_generate calls it; forked _step_generate_batch + delegators + dead imports
removed, grep 0; serial escape hatch kept). Witness ladder P0/W1/W2/P3/P4 in commits `0f61517c`,
`099066c4`, `a7d56a14`, `ed2ec212`: flat path byte-identical across cold processes and after the
splice; Zionism readings land with cs_kernel_id; seed-dup bug caught pre-live. TRIPWIRE: gkc --scope
still runs its own kernel generation (OQ-82); new OQ-80 (token totals) + OQ-81 (reading-upstream
appropriateness); OQ-76 still uncovered.

## 2026-06-05 — Pre-build ruling session executed: OQ-70/64/63 ruled and landed, intent_* declared GAP-08, perturbation-principle §1.1 added
**Files:** prolog/signature_detection.pl, prolog/constraint_indexing.pl, prolog/narrative_ontology.pl, schemas/constraint_story_schema.json, python/generate_constraint_pl.py, prompts/constraint_story_generation_prompt_json.md, docs/design/design_gaps.md, docs/the_perturbation_principle.md
**Tier:** landed

One principle (the_perturbation_principle.md §1.1, operator-authored): the authored layer's
definition is authoritative — the computed layer must never consume what the author did not assert.
OQ-70-A ruled as the CLASS (`72ec2cdd`: no signature reads a single authored perspective as a story-
level claim; live-20 FCR 16→5, FNL 3→1, positive control manpower_exhaustion_trap still fires);
OQ-64-A (`e5fbc2e8`: vindicated_propositions → constraint_vindicates/2, feeds no metric/gate);
OQ-63-A (`28f2dfc8`: d consumes agent_beneficiary, zero-diff 80/80 cutover + guard positive
control); intent_* declared design_gaps GAP-08 (`f618c1f1`) — residual pass-open noted as the OQ-43
fifth instance, fail-close deliberately deferred to its own ruling.

## 2026-06-05 — CORPUS RESET: live testsets/ rebuilt from scratch under the de-leaked pipeline; all previous corpora consolidated to prolog/archives/datasets/
**Files:** prolog/testsets/, prolog/archives/datasets/, CLAUDE.md, AGENTS.md
**Tier:** tripwire

Operator reorganization (by hand; commit `29889e50`, 13,532 renames): the pre-reset live corpus
(1,106 + stage1_probe/flatctl_probe/lineage_probe_01 run-tags) →
`prolog/archives/datasets/kernel_v1/`; testsets_3000 (3,380 chimera-era) → `original_v6/`;
testsets_sotu (189) → `sotu/`; new `testsets/` seeded with the first three post-de-leak topic
runs; `json/` reset to match same day (`1a0acfb8`, pre-reset specs → `kernel_v1_json/`). Tripwires
PROMOTED to CLAUDE.md Critical Distinctions: all pre-2026-06-05 empirical findings were measured
on kernel_v1 or its ancestors (re-witness before citing against live; retrospective audits overlay
`corpus_path`); run_pipeline reports n_sotu=0 (graceful — sotu analyses overlay the archive). The
first-pass new-vs-old comparison (3/20 new mountain claims all firing type_1_false_summit; 0.68
idiom 11/20; old comparison biased) stays in git history.

## 2026-06-05 — c-orchestrator batch generation (dependency waves); repair de-fanged; report highlights authored-vs-computed divergence
**Files:** agent/c-orchestrator.py, agent/story_generator_base.py, python/story_repair.py, python/enhanced_report.py
**Tier:** landed

_step_generate dispatches to a BATCH path by default (one Anthropic batch per §5.1 dependency wave;
--serial-generate / DR_SERIAL_GENERATE=1 keeps the legacy loop); build_prompt → build_prompt_parts
with a byte-parity witness; offline simulation witnessed wave partitioning, upstream context
injection, cache_control, 5/5 saved. Operator ruling folded in: stories are NOT linted at generation
and the authored side is never "fixed" — story_repair.py no longer fabricates mandatrophy_resolved
(witnessed) and enhanced_report.py renders the explicit Authored-vs-Computed divergence line
(witnessed both directions); batch path contains zero lint calls (grep = 0).

## 2026-06-05 — Generate-both landed: forced-flat control on every kernel, mechanical alignment key flat_control_of/2 (OQ-76 mitigated)
**Files:** agent/generate_kernel_corpus.py, python/generate_constraint_pl.py, prolog/testsets/flatctl_probe/, ISSUES.md
**Tier:** landed

Generate-both promoted to PRIMARY fix for the stochastic kernel/flat gate: flatten_manifests auto-
emits a <kernel_id>_flat_control seed per kernel (reading set never shown to the flat author);
compiler emits narrative_ontology:flat_control_of/2 outside the cs_structure gate (flat controls
carry no cs_kernel_id/cs_reading_relation); ASYMMETRIC by design (flat-on-every-kernel only).
Witnesses: compiler emission + negative control; seed/prompt independence on a real K1 manifest; E2E
run-tag flatctl_probe — first construction-pair diff: computed dr_type construction-ROBUST
(tangled_rope ×4 seats), authored layer divergent (snare ε=0.65 vs tangled_rope ε=0.48). Stage-2
residue: the readout stratum (OQ-76 Remaining). Writeup + probe + seed
audits/2026-06-05_flat_control_generate_both/.

## 2026-06-05 — K1 kernel-gate replication: real topic-classed boundary band; under-firing misses against explicit §1.3-K criteria (OQ-76 filed; Stage-2 condition)
**Files:** python/audits/kernel_gate_replication_probe.py, prompts/uke_scope_v2_json.md, ISSUES.md
**Tier:** landed

K3 hand-adjudication: gig classification and content moderation both pass all three §1.3-K criteria
→ flat takes are gate MISSES, not definitional ambiguity. K1 (k=8 × 5 topics, 40/40 calls, pre-
registered invalidation conditions): controls 0/8 and 8/8 (instrument valid); affirmative action
8/8, gig 5/8, content moderation 3/8 — the boundary band is real and topic-classed; noise localized
to the binary gate (conditional reading counts stable 4/3/3). Dispositions recorded in OQ-76
(interim kernel-bias hedge; generate-both candidate fix; K2 licensed); Stage-2 (OQ-75) carries the
routing condition. Writeup + 40 manifests + driver audits/2026-06-05_kernel_gate_replication/.

## 2026-06-05 — SCOPE count-distribution probe: 7-7-7 was coincidence + run noise, NOT an implicit target (OQ-75 watch resolved)
**Files:** python/audits/scope_count_distribution_probe.py, prompts/uke_scope_v2_json.md, agent/c-orchestrator.py, ISSUES.md
**Tier:** landed

Two-arm (current vs pre-`d179423d` SCOPE prompt) 8-topic battery, 16/16 calls, pre-registered
signatures incl. the masked-target sub-criterion: selected counts 3→11 track richness; upper tiers
spread among themselves (A: 5/6/6/11, B: 5/7/6/9); deferrals fire; replicate noise ±1; arms agree;
bridge replicate gig-economy 7→5 — the original 7-7-7 uniformity was mid-richness coincidence +
temp-0.2 run noise. Stage-2 (OQ-75) NOT gated on a SCOPE-framing fix; axis-count distribution at
scale is a readout, not a gate. Side observation: kernel-recognition itself noisy (T5 kernel in one
arm only). Writeup + 16 raw manifests + driver audits/2026-06-05_scope_count_distribution/.

## 2026-06-05 — Generation-pipeline de-leak: schema/prompt/feedback boundaries no longer hand the author the engine's bands (audit brief F1–F9)
**Files:** schemas/constraint_story_schema.json, prompts/constraint_story_generation_prompt_json.md, prompts/uke_scope_v2_json.md, python/linter.py, python/regenerate_stories.py, python/generate_constraint_pl.py, agent/c-orchestrator.py, agent/orchestrator.py, agent/uke_narrative_orchestrator.py, agent/story_generator_base.py, agent/generate_kernel_corpus.py, docs/logic_extensions.md, docs/technical/generation_path_resolution.md
**Tier:** landed

The binding leak was the SCHEMA (allOf conditionals tied claimed_type to numeric bands; a claimed-mountain/high-ε
story was unauthorable), fixed with schema/prompt/linter de-leak commits; canonical schema relocated to
schemas/constraint_story_schema.json. Pointers: `29cd45d4`, `9f2d050a`, `b6c4e113`, `7ad86c5a`, `07f7b1c0`,
`d179423d`, OQ-72/73/74, OQ-75, docs/technical/generation_path_resolution.md
*(Body compressed 2026-10-11 per roll-off rule; full text in git history.)*

## 2026-06-04 — OQ-71 depth-lineage probe: SCALE RUN COMPLETE — H1/H3 falsified beyond noise (boundedness is within-regime only)
**Files:** prolog/testsets/lineage_probe_01/, docs/design/a_hypothesis_about_corpus_size.md, ISSUES.md
**Tier:** correction-key

[Compressed 2026-07-05; full text in git history.] The 438-story depth-lineage arm minted
distinct 5-dim structural classes at ~1.5× the same-generator breadth control at every matched n.
**Citation discipline: falsifies UNCONDITIONAL boundedness only — depth was confounded with seed
authorship; do not cite as depth-specific discovery until OQ-71's authorship-controlled arm runs.**
Full record: ISSUES.md OQ-71 (partial); finding in `a_hypothesis_about_corpus_size.md` §10.

## 2026-06-04 — OQ-71 depth-lineage probe: machinery pilot (generator run-tag routing, fingerprint probe validated by exact reproduction)
**Files:** agent/generate_kernel_corpus.py, python/lineage_fingerprint_probe.py, audits/2026-06-04_oq71_depth_lineage/
**Tier:** tripwire

[Compressed 2026-07-05; warnings retained; full text in git history.]
- **The regression gate for the no-scope request path is REQUEST-PAYLOAD identity, not story
  bytes** (generation is stochastic) — stubbed-client capture harness in
  `audits/2026-06-04_oq71_depth_lineage/gate2_capture.py`; re-gate any edit the same way.
- **`validate_reading_relation_integrity` writes its quarantine to the FLAT path**
  (`prolog/testsets/cs_reading_relation_quarantine.json`) even on run-tagged dirs — a run-tagged
  sweep silently clobbers a flat-corpus quarantine.
- `python/lineage_fingerprint_probe.py` is a validated six-dim fingerprint dumper (reproduced the
  v5 dump exactly; salvaged originals + md5s in the audit dir / OQ-71).

## 2026-06-04 — Probe/loading infrastructure hardening (gotchas → utilities; two commits)
**Files:** prolog/corpus_loader.pl, prolog/cache_registry.pl, prolog/probe_harness.pl, prolog/check_stack.pl, prolog/json_report.pl, python/run_pipeline.py
**Tier:** tripwire

[Compressed 2026-07-05; most warnings promoted → CLAUDE.md Corpus Loading / Running the System;
full text in git history.] Commits `1460e873` (behavior-preserving) + `801390a5`
(output-affecting): cwd-independent corpus loading, `corpus_empty` throw, `corpus_constraint/1`
registry, `cache_registry:clear_all_caches/0`, `probe_harness` overlay utilities, manifest
single-writer convention. **check_stack BASELINE (cited by CLAUDE.md; UPDATED 2026-06-18,
engine-only): 3 undefined-predicate references** — `data_repair:constraint_beneficiary/2`
(:134, :174), `data_repair:constraint_victim/2` (:147), `validation_suite:test_case/4`
(test_harness.pl:26) — plus load warnings; findings beyond this list = regressions; each tracked
with a non-bite witness under OQ-142 (OQ-143/OQ-144 annotate-only). Not a pipeline gate while
the baseline is non-empty.

## 2026-06-04 — OQ-65 detector-bait census COMPLETE: bait=2 (no new), omega-routed=75, 6/10 firings expectation-authored
**Files:** python/audits/oq65_bait_census.py, audits/2026-06-04_oq65_bait_census/
**Tier:** landed

[Compressed 2026-07-05; full text in git history.] Per-file census (7 channels, 10-assertion
self-test, blind decoys): explicit_bait 2/1106 (no new — OQ-63 scope qualifier CLOSED);
omega_routed 75 (6.8%); expectation-authored union 87 (7.9%); 6/10 FSM firings
expectation-authored. Method corrections (truncating omega regex; dual-anchor windows) recorded
in the audit dir. Artifacts: `audits/2026-06-04_oq65_bait_census/`; memory
`project_oq65_bait_census`; OQ-65 mitigated.

## 2026-06-04 — Audit corpus consolidated into `audits/<YYYY-MM-DD>_<slug>/` (location mandate)
**Files:** audits/, python/audits/false_ci_rope_audit.py, python/audits/scaffold_piton_gate_audit.py, python/audits/bc_coupling_audit.py
**Tier:** tripwire

[Compressed 2026-07-05; mandate promoted → CLAUDE.md Audit Methodology; move map + conventions
→ `audits/README.md`; full text in git history.] 22 subdirectories consolidated from docs/,
root packages, and gitignored outputs/. Convention: `outputs/` = live workspace, `audits/` =
dated archive. Consumers of `outputs/bc_coupling_audit.json` need
`python/audits/bc_coupling_audit.py` run first on a fresh clone.

## 2026-06-04 — FNL prevalence is template-bait-confounded (OQ-70): mechanism witnessed end-to-end, counterfactual run
**Files:** prolog/signature_detection.pl, agent/verification_bottleneck.json, audits/2026-06-04_fnl_bait_confound/
**Tier:** tripwire

[Compressed 2026-07-05; warning promoted → CLAUDE.md Critical Distinctions (OQ-70 block, resolved
2026-06-05); full text in git history + ISSUES.md OQ-70.] The 827/1106 FNL era rode
`claimed_natural/2` source 2 reading ANY authored mountain perspective as a naturality claim
(counterfactual: retraction → FNL→FCR 809, zero mass to genuine NL/CI_rope). Probe evidence:
`audits/2026-06-04_fnl_bait_confound/`. The `catholic_church_1200` demo-exclusion rule is also
in Critical Distinctions.

## 2026-06-04 — sheaf_status provenance traced end-to-end; arakelov_threshold now emitted + cited
**Files:** prolog/json_report.pl, prolog/arakelov_height.pl, prolog/sheaf_analysis.pl, python/enhanced_report.py
**Tier:** tripwire

[Compressed 2026-07-05; the "don't patch sheaf_analysis piecemeal, OQ-51 moves consumers
together" warning is SUPERSEDED by OQ-51's resolution (2026-06-25, promoted → CLAUDE.md
Architecture Invariants h1_band block); full text in git history.] Chain coherent (H¹, heights,
sheaf_status on one site); `arakelov_threshold` (corpus p75) now emitted as
`diagnostic.arakelov_threshold` and cited by enhanced_report on height-dependent regimes;
witnessed against independent recompute.

## 2026-06-04 — Schema drift fixed: `sheaf_status` added to `PIPELINE_FIELDS` (schemas.py)
**Files:** python/shared/schemas.py, prolog/json_report.pl
**Tier:** landed

[Compressed 2026-07-05; full text in git history.] Producer-side emission (205a8187) had no
validator-side whitelist entry → 1107 warnings/run (Pattern 1 in miniature: additive-to-producer
requires same-change schema sync). Fixed + enum check; witnessed clean run + positive controls.

## 2026-06-04 — Engine/shadow split anatomy (debt-ceiling probe): confidence-0 is wiring-determined for victim-less FSM hosts; filed on OQ-65/OQ-66
**Files:** prolog/maxent_classifier.pl, prolog/config.pl, prolog/signature_detection.pl
**Tier:** correction-key

[Compressed 2026-07-05; full text in git history.] For every victim-less FSM host,
engine=tangled_rope vs shadow p(tangled_rope)≈0 is structurally guaranteed (the shadow's
tangled_rope requires `has_asymmetric_extraction` ← `constraint_victim/2`) — confidence≈0 is
WIRING, not per-item calibration evidence. Residual signal is the shadow's TOP type. Recorded
as OQ-65 evidence; debt-ceiling scope-out at OQ-66.

## 2026-06-04 — Tracking-surface consolidation: AGENDA.md, AUDIT.md, TODO.md deleted; ISSUES.md is the single tracker
**Files:** ISSUES.md, CLAUDE.md, AGENTS.md, README.md
**Tier:** landed

[Compressed 2026-07-05; rule promoted → CLAUDE.md End-of-Session (single-tracker, Pattern 2);
full text in git history, deleted files last at `a1140d0d`.] Item-by-item substrate review
before deletion; still-live items became OQ-67/68/69.

## 2026-06-04 — Ledger sweep: five trivial OQs closed (11, 12, 13, 24, 42)
**Files:** ISSUES.md, prolog/config.pl, prolog/drl_purity_network.pl
**Tier:** landed

[Compressed 2026-07-05; full text in git history.] Four were already done in substrate with
stale ledger entries; OQ-24 needed one comment. Lesson (kept): "open" in ISSUES.md is a claim
about the substrate that can go stale in BOTH directions — a closure sweep needs the same
witness discipline as a fix.

## 2026-06-04 — OQ-57 RESOLVED: drift_events.pl:230 wrong-module qualifier (one-token fix, land-alone)
**Files:** prolog/drift_events.pl, prolog/json_report.pl
**Tier:** tripwire

[Compressed 2026-07-05; mechanism promoted → CLAUDE.md (wrong-qualifier/load-path) +
`swipl_load_path_and_probe_gotchas.md`; full story in ISSUES.md OQ-57.] Wrong-qualifier bugs
can throw in the REPL and silently work in the pipeline (json_report.pl is a non-module file;
imports land in `user`) — diagnose on the consumer's exact load path.

## 2026-06-04 — OQ-63 diagnostic run: directionality's beneficiary read measured (read-only; no engine change)
**Files:** prolog/constraint_indexing.pl, ISSUES.md
**Tier:** correction-key

[Compressed 2026-07-05; full evidence in ISSUES.md OQ-63; morphology rule promoted → CLAUDE.md
Cross-Sibling Disambiguation + OQ-64.] The d→χ mis-derivation on proposition-kind beneficiary
values is REAL but χ-immaterial today (all |Δχ| ≤ 0.022, zero band crossings; suffix-probe
population known to undercount). Escalation ruled AGENT on in-file witness; OQ-63 →
"consumer working correctly."

## 2026-06-03 — FSM agency gate: agent_beneficiary/2 two-site narrowing (maxwell un-stripped; one-row manifest diff, derived then confirmed)
**Files:** prolog/narrative_ontology.pl, prolog/signature_detection.pl, prolog/tests/test_agent_beneficiary.pl
**Tier:** tripwire

[Compressed 2026-07-05; the TWO-GATE non-agent-registry principle is documented at the registry
itself (narrative_ontology.pl) and in memory `project_fsm_agency_gate`; full text in git
history.] `non_agent_beneficiary/1` registry (2 ruled entries; unlisted = agent, fail-open) +
`agent_beneficiary/2`; FSM gate + `count_power_beneficiaries/2` narrowed. Manifest diff exactly
1 row (maxwell → mountain×4/natural_law), derived pre-write then confirmed. Guard tests in
`prolog/tests/test_agent_beneficiary.pl` incl. the :287 inertness tripwire (fails loudly when
the OQ-66 deferral goes stale). Gotcha (kept): `setup_call_cleanup/3` defers cleanup while the
goal holds choicepoints — wrap the goal in `once/1`.

## 2026-06-03 — Purity audit: structural_purity/2 was dead (bound-probe bug, now fixed); correction key for purity readings
**Files:** prolog/signature_detection.pl, prolog/boltzmann_compliance.pl, prolog/purity_scoring.pl, docs/logic_extensions.md
**Tier:** tripwire

[Compressed 2026-07-05; the bound-arg warning is a comment at the `epistemic_access_check/2`
definition (boltzmann_compliance.pl) — promoted to substrate; full audit
`audits/2026-06-03_purity/`.] `structural_purity/2` returned `inconclusive` unconditionally for
its whole life (bound-probe `epistemic_access_check(C, false)` satisfied by the catch-all);
fixed to unbound + `Access == false`; post-fix 96.6% contaminated, 0 scalar scores moved.
Open findings: OQ-60 (absence-reward), OQ-61 (purity restates type composition), OQ-62 (band
vocabulary fork — do not auto-unify).

## 2026-06-03 — never-generated kernels generated (300/304); corpus 803→1103
**Files:** agent/generate_kernel_corpus.py, agent/build_never_generated_seeds.py, prolog/validation_suite.pl
**Tier:** tripwire

[Compressed 2026-07-05; both warnings live in the memory index
(`reference_no_scope_skips_integrity_sweep`, `reference_validation_suite_autogenerated`);
corpus superseded by the 2026-06-05 reset; full text in git history.] The ~102 never-generated
kernels were naming drift, not missing content; generated per the sibling-kernels-are-distinct
ruling (commit `64cc249a`). Warnings (kept): **no-scope mode does NOT run the OQ-58
reading-relation integrity sweep** — run it manually after any no-scope batch; **a modified
`validation_suite.pl` after a pipeline run is expected regeneration, not a hand edit.**

## 2026-06-03 — `reading_diff.pl`: the cyclopean disparity operator (OQ-59 disposition)
**Files:** prolog/reading_diff.pl, prolog/axiom_diff.pl, prolog/stack.pl, prolog/reading_diff_census.pl
**Tier:** tripwire

[Compressed 2026-07-05; invariants carried in memory `project_reading_diff_operator` +
`feedback_verdict_omits_seat` and in-module docs; census pre-reset; full text in git history.]
OQ-59 ruled preserve-and-diff, not merge. Invariants (kept): authored-cells-only (never the
computed export); regime is pair × key with an order-independent stability verdict; counts over
vantage-groups, not pairs; `weighted` keys throw on `reading_diff/6`. Census (pre-reset corpus):
53.7% key_fragile. Axiom layer: 0/935 reading-pairs share an axiom NAME — `exact_name`
structurally all-blind; don't compare `cs_axiom_status` across readings; don't bake
`axiom_concept` (superseded 2026-07-02: OQ-72 baked a RATIFIED registry —
`axiom_concept_registry.pl`, see AGENTS.md Rule 3c). westphalia/westphalian are distinct
sibling kernels, not a spelling dup.

## 2026-06-02 — Reading-reference linter + the "complete kernels, not patch edges" finding
**Files:** python/audits/reading_reference_linter.py
**Tier:** landed

[Compressed 2026-07-05; full text in git history.] Linter (reporter, 3 rules, each with a
synthetic positive control): the dangling-edge problem was kernel-COMPLETENESS (119 missing
readings across 69 kernels), not edge-patching → OQ-58. `affects_constraint` targets may be
abstract nodes — its "dangling" refs are NOT an integrity signal. R3 over-flags by design.

## 2026-06-02 — Reading-axis structural obstruction built + cs_reading_relation name-form repair
**Files:** prolog/cs_kernel_registry.pl, agent/generate_constraint_pl.py, agent/generate_kernel_corpus.py, prolog/cs_corpus_analysis.pl, prolog/json_report.pl
**Tier:** tripwire

[Compressed 2026-07-05; full text in git history.] Built `cs_kernel_obstruction/4` (committer
H¹ analog, observer-blind, fail-closed on untyped pairs). Repaired 86 short-form
`cs_reading_relation` targets → canonical `<kernel>__<short>` across 47 files (predicted-delta
control passed exactly); generator now canonicalizes at emit (`generate_constraint_pl.py:482`)
+ hard-fail integrity check with quarantine (OQ-58 policy: attach-or-quarantine, NO auto-rewrite
tier, NO plausible-form tier). **Tripwire (kept): consumers stay EXACT-MATCH; do NOT add a
read-time short→full resolver — it re-hides the defect.**

## 2026-06-02 — Coupling liveness profile wired into per-constraint JSON (seat structure, not just verdict)
**Files:** prolog/boltzmann_compliance.pl, prolog/json_report.pl, python/query.py, python/enhanced_report.py
**Tier:** landed

[Compressed 2026-07-05; full text in git history.] `coupling.scope_violations` /
`power_violations` / `live_index` now emitted per constraint (violation logic single-sourced in
`coupling_violation_components/5`); score path byte-identical pre/post (773/773). Framing:
`live_index=none` is Mountain-consistent (seat-free verdict), not a pathology flag.

## 2026-06-02 — Toy corpus finished 769/770; generator repair + 3 robustness fixes
**Files:** agent/generate_kernel_corpus.py, python/story_repair.py, prompts/constraint_story_generation_prompt_json.md
**Tier:** tripwire

[Compressed 2026-07-05; toy corpus superseded by the 2026-06-05 reset; generator fixes live on;
full text in git history.] Fixes: `overwrite=True` in the no-scope path (**tripwire, kept: do
not revert to skip-on-exists — the ladder `beta_processed.txt` is the idempotence source, and
`json/` held a stale pre-rebuild corpus**); `poll_batch` transient-error retry; plain-seed
summaries capped ≤500; `python/story_repair.py` canonical deterministic repair (never touches
conditional `allOf/then` bounds — clamping would fabricate).

## 2026-06-02 — `sheaf_status` now persisted (W1×sheaf join built); orbit provenance is a sidecar
**Files:** prolog/json_report.pl, python/run_pipeline.py, python/w1_sheaf_join.py, prolog/sheaf_analysis.pl
**Tier:** tripwire

[Compressed 2026-07-05; the sidecar rule is GAP-03 in `design_gaps.md` (promoted) and the
freshness rule is Build Discipline Pattern 1; full text in git history.] `sheaf_status` emitted
per constraint; `orbit_data.manifest.json` sidecar asserts same-run. Warnings (kept):
**`orbit_data.json` provenance lives in the SIDECAR — do not inject a `"manifest"` key in-file**
(7 consumers iterate it with bare `.items()`); **`sheaf_status` recomputed on a bare `[stack]`
(no maxent run) is VACUOUS** — heights degenerate, fragile count reads 0.

## 2026-06-02 — Dirac Axis-1 (`derived_from/3`) removed → design gap; `gauge_fixed/3` straggler fixed
**Files:** prolog/dirac_classification.pl, docs/design/design_gaps.md
**Tier:** tripwire

[Compressed 2026-07-05; warning promoted → GAP-01 in `design_gaps.md` (cited by CLAUDE.md Design
intent); full text in git history.] `derived_from/3` had zero producers corpus-wide (Pattern 5:
every constraint read `primary` via the `\+` cut) — removed; do NOT re-add unfed.
`gauge_fixed/3` straggler migrated off deleted `standard_context/1`. `full_dirac_report/3`
still has no consumers (candidate for the same treatment).

## 2026-06-02 — False-summit forensic detector repaired (was vacuous) + two report bugs + stale comment
**Files:** prolog/drl_core.pl, prolog/report_generator.pl, prolog/drl_composition.pl
**Tier:** tripwire

[Compressed 2026-07-05; the dr_claim_mismatch region now carries the OQ-128 severity split +
in-code rationale (drl_core.pl:625-644); follow-ups OQ-50; full text in git history.]
`dr_claim_mismatch(_,_,type_1_false_summit,_)` had NEVER functioned (`is_mountain(C,Ctx,fail)`
satisfied by the unconditional catch-all clause; the report queried a nonexistent atom on top —
doubly dormant, Pattern 5). Fixed: negate post-signature `dr_type/3`, enumerate contexts, no
cut. **Warnings (kept): do not "simplify" back to `is_mountain` (pre-signature — flags genuine
mountains at mid-power contexts) and do not re-add the cut.** Sibling type_3/type_5 clauses
silently no-op on unbound Context (OQ-50).

## 2026-06-02 — Removed superseded observer-axis husk (saturation_floor) — commit ef92a61d
**Files:** prolog/drl_composition.pl, python/enrich_pipeline_json.py, python/enhanced_report.py, python/run_pipeline.py, python/shared/schemas.py
**Tier:** tripwire

[Compressed 2026-07-05; full text in git history.] **If you are looking for `--- HUSK
SIGNATURE ---` / `saturation_floor` / `husk_metrics`: deleted deliberately (commit `ef92a61d`),
do not re-add.** Two husks existed; only the observer-axis draft (zero engine consumers,
superseded within 4h of landing) was removed — **the CS husk (`cs_terminal_attractor(...,
husk)` + 9 consumers) is live and design-endorsed; the §5.11 "husk 57" count is that one.**
The real underlying finding (static ε understates series peak, 70/499 one-sided) was never
opened as an OQ.

## 2026-06-01 — Corpus rebuild pipeline built + validated on N=1 (decompose → no-scope gen)
**Files:** agent/generate_kernel_corpus.py, python/merge_kernels.py, python/partition_probe.py
**Tier:** tripwire

[Compressed 2026-07-05; modes + recipes promoted → `docs/technical/bulk_corpus_generation.md`;
full text in git history.] Three CLI modes (no-scope default / --decompose / --scope);
collision-proof naming; 3× retry. **Warnings (kept): `story_uid` is ALWAYS overwritten with a
fresh uuid4 (`generate_kernel_corpus.py` — do NOT revert to `setdefault`; Haiku copies the
example's placeholder and duplicates halt the corpus);** reading ids >64 chars are skipped
fail-loud (batch custom_id limit). Probe: the v5 archive is observer-axis (0 committer kernels
/ 99, 74% positive control) — kernels come from authored kernel files, archive supplies plain
seeds.

## 2026-06-01 — Corpus rebuild Phase 0: old corpora archived, `testsets/` emptied
**Files:** prolog/testsets/, prolog/archives/, python/sweeps/range_sweep.py
**Tier:** tripwire

[Compressed 2026-07-05; superseded by the archive map in CLAUDE.md Critical Distinctions (the
archives have since moved to `prolog/archives/datasets/<name>/`); full text in git history.]
Start of the rebuild: old corpora archived (v5 = 3,380, v6 = 229), fresh empty `testsets/`;
4 hardcoded `testsets_3000` overlays retargeted with a positive control.

## 2026-06-01 — `signature_detection.pl`: honest `unknown` now SURFACES (override removed, OQ-37)
**Files:** prolog/signature_detection.pl, python/sweeps/regenerate_orbits.py, python/enhanced_report.py
**Tier:** tripwire

[Compressed 2026-07-05; warning carried in memory index (`project_oq37_unknown_surfaces`); full
text in git history.] Commit `c90c5482`: FNL/FCR overrides no longer launder honest `unknown`
into tangled_rope (guards at :738 and :685). **Warnings (kept): do NOT reinstate "never
preserve unknown" — removed by ruling; `unknown` surfacing is load-bearing for OQ-37.** Also:
perturb.py's staleness guard checks only the testsets hash, NOT engine state — after an engine
edit that changes classifications, regenerate `product_site_orbits.json` manually or
stability-band comparisons silently read a stale baseline. `coordination_type_offset` is
per-constraint, not perturb-sweepable — keep it out of `_WITNESSED_PARAMS`.

## 2026-05-31 — Surface-2 primitive built; lock hypothesis witnessed (lever was misnamed)
**Files:** python/sweeps/surface2_lock_sweep.py, prolog/boltzmann_compliance.pl, prolog/signature_detection.pl
**Tier:** correction-key

[Compressed 2026-07-05; carried in memory `project_surface2_lock_primitive`; full text in git
history.] The handoff/OQ-30 lock lever was wrong: `boltzmann_floor_*` moves excess but not the
lock; the gate is `boltzmann_compliant` via `boltzmann_coupling_threshold` (+
`coordination_type_offset`), which flips 48/56 load-bearing locked readings (floor flips 5/96).
Floor hypothesis FALSIFIED, coupling-threshold WITNESSED. Row-level witness tier:
structure-closed + regenerable from `outputs/surface2_lock_sweep_results.json` (`db66cc53`),
not pasted.

## 2026-05-31 — Commit A: row-23 fail-close in `drl_composition.pl` `classify_at_time` (OQ-41)
**Files:** prolog/drl_composition.pl
**Tier:** tripwire

[Compressed 2026-07-05; full text in git history.] `classify_at_time/4` no longer fabricates
`Supp=0.5`: temporal series → authored scalar → `unknown` (scalar fallback, not literal
`unknown` — 650/650 no-series rows carried an authored scalar; returning `unknown` would
discard authored data). 268 rows corrected. **Warning (kept): the scalar clause is a labeled
STOPGAP — retired by OQ-46 (temporal series authoring), gated behind OQ-47; do not harden or
build an equivalence check on it.** Downstream audit: one live consumer
(`cs_kernel_divergence`), persisted counts invariant; the per-context divergence set grew +642
(real divergence the fabricated 0.5 homogenized).

## 2026-05-31 — Commit B LANDED (behavior-preserving batch behind Commit A)
**Files:** prolog/signature_detection.pl, prolog/constraint_bridge.pl, python/constraint_story_schema.json, prompts/constraint_story_generation_prompt_json.md
**Tier:** tripwire

[Compressed 2026-07-05; full text in git history.] B1 NL-gate fail-close (reads authored
`constraint_beneficiary`, not the empty `intent_power_change` join; live NL certs 5→2 — a
correct decline, not a regression); B2–B4 dead-clause/schema strips. Deferred with reasons
(kept): **`psych_bridge` is a dead UNLOADED module — remove/revive deliberately, don't strip
its reads (OQ-38 family); `resistance_to_change` is NOT a free strip (live report paths);
`python/constraint_story_schema.json` (canonical) vs `agent/data/constraint_story_schema.json`
is an unreconciled Pattern-2 fork** — B4 edited only the canonical one.

## 2026-05-31 — Legacy bullets imported from CLAUDE.md (2026-05-28 → 2026-05-31 items)
**Files:** prolog/product_site_export.pl, prolog/config_validation.pl, python/sweeps/perturb.py, python/sweeps/demotion_pass.py, python/enhanced_report.py, agent/generate_kernel_corpus.py, prolog/signature_detection.pl, prolog/drl_composition.pl
**Tier:** history

[Compressed 2026-07-05; full text in git history.] Verbatim import of the CLAUDE.md Known State
section at the 2026-05-31 split. Everything here has a later home: the LCO-critical cut →
CLAUDE.md Architecture Invariants + OQ-02; the OQ-25 ε-coherence load guard →
`config_validation_wiring.md`; kernel-linkage join → memory `project_kernel_linkage_join` +
bulk runbook; perturb()/stability-band/191-param sweep → memory (`project_sweep_primitive`,
`project_stability_band`, `project_perturbable_parameter_surface`) + OQ-29/OQ-30; bound-probe
Pattern 3 [now Pattern 7 — OQ-278, 2026-08-17] → `build_discipline.md` + `signature_detection_wiring.md`; OQ-43 satisfy-on-absence →
CLAUDE.md Build Discipline #5; the NL-gate "diagnostic-decline ≠ classification-changing"
correction and the "demotion_pass.py is engine-blind — route verification through perturb.py,
not its static buckets" caveat live in git history and OQ-30/OQ-33.
