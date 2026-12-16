% ============================================================================
% CONSTRAINT STORY: statutory_debt_ceiling__constitutional_nullity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statutory_debt_ceiling__constitutional_nullity_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:constraint_vindicates/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    narrative_ontology:measurement_basis/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: statutory_debt_ceiling__constitutional_nullity_reading
 *   human_readable: Statutory Debt Ceiling (Constitutional Nullity Reading)
 *   domain: constitutional_law/political_economy/fiscal_governance
 *
 * SUMMARY:
 *   The debt ceiling is a statutory cap on the face amount of federal debt
 *   (31 U.S.C. 3101(b)), first enacted in 1917 and raised, suspended, or
 *   reimposed more than a hundred times since. This story is the
 *   constitutional-nullity reading of that kernel: Section 4 of the
 *   Fourteenth Amendment provides that the validity of the public debt of the
 *   United States, authorized by law, shall not be questioned, and on this
 *   reading a statute that would prevent Treasury from paying obligations
 *   Congress has already authorized cannot lawfully bind. Borrowing to fund
 *   appropriated obligations is ministerial; the ceiling's votes are a
 *   ceremony that has never stopped debt service. What persists is not a
 *   legal constraint but an equilibrium of theatrical maintenance:
 *   extraordinary measures, X-dates, contingency planning, and standoffs
 *   whose outcomes are ordinary budget bargains conducted under a dramatic
 *   backdrop. The reading is epsilon-invariant: it assesses the standing
 *   arrangement (the ceiling as operated), not the arrangement it would
 *   prefer (no ceiling).
 *
 * KEY AGENTS:
 *   - congress: statutory author and administrator (institutional/constrained) -- sets, suspends, and could repeal the limit
 *   - treasury_department: operational administrator (institutional/constrained) -- runs extraordinary measures, has declined to invoke Section 4
 *   - incumbent_legislators: incidental beneficiary (organized/mobile) -- collect positional political returns, bank no durable rent
 *   - federal_employees_and_contractors: target (powerless/constrained) -- furloughs, delayed pay, fund disinvestment
 *   - benefit_recipients: target (powerless/trapped) -- payments contingent on the X-date
 *   - treasury_market_participants: target but mobile (powerful/mobile) -- price the risk, pass it into future borrowing cost
 *   - federal_courts: analytical seat (institutional/analytical) -- have avoided the merits
 *   - constitutional_law_scholars: analytical seat (moderate/analytical) -- argue the public debt clause without a vote
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statutory_debt_ceiling__constitutional_nullity_reading, 0.15).
domain_priors:suppression_score(statutory_debt_ceiling__constitutional_nullity_reading, 0.3).
domain_priors:theater_ratio(statutory_debt_ceiling__constitutional_nullity_reading, 0.85).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__constitutional_nullity_reading, extractiveness, 0.15).
narrative_ontology:constraint_metric(statutory_debt_ceiling__constitutional_nullity_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 0.85).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__constitutional_nullity_reading, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(statutory_debt_ceiling__constitutional_nullity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statutory_debt_ceiling__constitutional_nullity_reading, piton).
narrative_ontology:human_readable(statutory_debt_ceiling__constitutional_nullity_reading, "Statutory Debt Ceiling (Constitutional Nullity Reading)").
narrative_ontology:topic_domain(statutory_debt_ceiling__constitutional_nullity_reading, "constitutional_law/political_economy/fiscal_governance").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statutory_debt_ceiling__constitutional_nullity_reading, '27a2b7dd-b167-42d9-8b3f-cfdb331509dc').
narrative_ontology:cs_kernel_codification('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', formalized).
narrative_ontology:cs_authority_grounding('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', self_enforcing).
narrative_ontology:cs_reading_relation('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', statutory_debt_ceiling__coordination_scaffold_reading, influences).
narrative_ontology:cs_reading_relation('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', statutory_debt_ceiling__extraction_snare_reading, coexists_with).
narrative_ontology:cs_axiom('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', foundational, public_debt_clause_supersedes_statutory_borrowing_limit).
narrative_ontology:cs_axiom_status(public_debt_clause_supersedes_statutory_borrowing_limit, holdable).
narrative_ontology:cs_axiom_grounding('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', public_debt_clause_supersedes_statutory_borrowing_limit, deontological).
narrative_ontology:cs_axiom('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', secondary, debt_limit_vote_has_no_legal_effect_on_authorized_obligations).
narrative_ontology:cs_axiom_status(debt_limit_vote_has_no_legal_effect_on_authorized_obligations, holdable).
narrative_ontology:cs_axiom_grounding('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', debt_limit_vote_has_no_legal_effect_on_authorized_obligations, conventional).
narrative_ontology:cs_reference_frame('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', appropriations_authorize_borrowing_and_payment).
narrative_ontology:cs_drift_state('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', contemporary_brinksmanship_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('27a2b7dd-b167-42d9-8b3f-cfdb331509dc', '').
narrative_ontology:cs_kernel_id(statutory_debt_ceiling__constitutional_nullity_reading, statutory_debt_ceiling).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__constitutional_nullity_reading, incumbent_legislators).
narrative_ontology:constraint_victim(statutory_debt_ceiling__constitutional_nullity_reading, federal_employees_and_contractors).
narrative_ontology:constraint_victim(statutory_debt_ceiling__constitutional_nullity_reading, benefit_recipients).
narrative_ontology:constraint_victim(statutory_debt_ceiling__constitutional_nullity_reading, treasury_market_participants).
narrative_ontology:constraint_vindicates(statutory_debt_ceiling__constitutional_nullity_reading, public_debt_clause_supremacy).
narrative_ontology:constraint_vindicates(statutory_debt_ceiling__constitutional_nullity_reading, appropriations_authorize_borrowing).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the statutory pen: it enacted the limit, votes to raise or suspend it, and could repeal it by ordinary statute. Its members face electoral consequences for both raising and refusing, so the calendar and the whip counts -- not the ceiling's legal force -- determine when Treasury's authority is extended. The appropriations for the spending that generates the borrowing have already been enacted by the same body before the limit is ever reached.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, congress, agenda_setter,
    institutional, generational, constrained, national).

% Administers the limit operationally: tracks debt subject to limit daily, runs extraordinary measures (disinvesting the G-Fund and Civil Service Retirement Fund, suspending reinvestment), writes X-date letters, and prepares contingency plans for delayed payments. It has publicly considered and so far declined to invoke Section 4. It bears the legal and operational risk of whichever course it takes and has no authority to change the statute.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, treasury_department, agenda_setter,
    institutional, immediate, constrained, national).

% Collect the standoff's political returns: attention, fundraising, and leverage over spending priorities. The returns are positional and shared across both parties over time -- they are spent in the contest rather than banked. Members' districts and offices keep operating throughout; the material costs land on agencies, recipients, and bondholders.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, incumbent_legislators, beneficiary,
    organized, biographical, mobile, national).

% Bear furloughs, delayed pay, and stop-work orders during standoffs, and are the counterparties to contingency measures that disinvest retirement funds. They have no seat in the negotiation and no legal claim on the timing of Treasury's payments; their exposure depends on the X-date, which they can observe only through Treasury's announcements.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, federal_employees_and_contractors, payer,
    powerless, biographical, constrained, national).

% Social Security, Medicare, veterans', and other payments are at risk when Treasury's cash runs short. They cannot adjust their dependence on the payments at the speed of a standoff and have no representative in the negotiation; the harm is contingent on the calendar rather than on any legal ruling.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, benefit_recipients, payer,
    powerless, biographical, trapped, national).

% Hold and deal Treasury securities. They price standoff risk into bill yields, run their own contingency planning for delayed payments, and can shift into alternatives. Their repricing passes the cost into the government's future borrowing. They cleared every auction in the interval, at elevated cost.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, treasury_market_participants, payer,
    powerful, immediate, mobile, global).

% Have declined to reach the merits of Section 4 challenges, dismissing on standing and equitable discretion. They hold the authority to declare the limit void or the question political, and have done neither.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, federal_courts, observer,
    institutional, generational, analytical, national).

% Argue publicly over whether the public debt clause is self-executing, whether the limit is merely a procedural rule, and whether the question is political. They have no vote and no seat in the negotiation, and no court has adopted their position on the merits; their arguments circulate among the other seats.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__constitutional_nullity_reading, constitutional_law_scholars, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statutory_debt_ceiling__constitutional_nullity_reading, diffuse).
narrative_ontology:fixing_cost_class(statutory_debt_ceiling__constitutional_nullity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Under this reading the limit coordinates nothing that appropriations and Treasury debt management do not already coordinate: Congress authorizes spending and borrowing through appropriations, Treasury issues debt to fund authorized obligations, and the limit adds a second, redundant vote that mainly produces information about the debt stock and a focal point for fiscal debate.
% TRANSFER_FUNCTION: Legally, nothing: the limit cannot transfer borrowing authority that appropriations have already conferred. Practically it moves risk and attention -- contingency costs onto federal employees, contractors, benefit recipients and bondholders, and political leverage toward whichever bloc holds the ceiling at the moment.
% ABSENT_VOICES: Benefit recipients and federal employees bear the risk without a seat in the standoff; bondholders speak only through prices; the Section 4 argument is made by scholars whom no court has heard on the merits; future taxpayers bear the borrowing cost of the risk premia.
% DISAPPEARANCE_RATIONALE: Treasury would issue debt against authorized obligations without the periodic ritual; Congress would lose a focal point for budget confrontations and a fundraising device; the contingency apparatus (extraordinary measures, G-Fund disinvestment, X-date letters) would be dismantled; the bond market would reprice away the standoff premium. The appropriations process, which does the actual authorizing, would be unchanged.
% FOUNDING_PROBLEM: In 1917 Congress wanted to finance war borrowing without voting on each bond issue; the limit let Treasury manage issuance within a ceiling while Congress retained formal control over aggregate borrowing.
% FOUNDING_PROBLEM_CORROBORATION: Congressional Research Service and Treasury historical accounts document the 1917 origin; constitutional scholars and budget analysts outside the political beneficiary set attest that control migrated to appropriations decades ago; GAO has repeatedly documented the ceiling's brinksmanship costs. Defenders in Congress attest the control function is still live, but no corroboration outside the political class supports the claim that the ceiling constrains spending.
narrative_ontology:disappearance_verdict(statutory_debt_ceiling__constitutional_nullity_reading, world_rearranges).
narrative_ontology:founding_problem_status(statutory_debt_ceiling__constitutional_nullity_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statutory_debt_ceiling__constitutional_nullity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statutory_debt_ceiling__constitutional_nullity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statutory_debt_ceiling__constitutional_nullity_reading, 0.15, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statutory_debt_ceiling__constitutional_nullity_reading_tests).
:- end_tests(statutory_debt_ceiling__constitutional_nullity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the arrangement, independent of the claim. Extractiveness (0.15) is low because by this reading's lights the statute cannot stop borrowing against authorized obligations; what remains is the episodic cost of the political equilibrium that treats it as binding -- contingency measures, risk premia, planning burden -- measured in the cycle (peaks at standoffs, troughs at suspensions). Theater ratio (0.85 at the end of the interval) is high and rising: the votes, the X-date letters, and the extraordinary-measures choreography are the observable content of the constraint, while its legal operation is nil. Accessibility collapse (0.25) is low: alternatives -- Section 4 invocation, premium bonds, payment prioritization, coin seigniorage, outright repeal -- remain open, which is exactly what this reading asserts. Resistance (0.45) is moderate: abolition proposals, economist consensus, and the nullity argument press against it, while fiscal conservatives and members who value the leverage defend it. The temporal record is cyclical (standoff, crisis, suspension, calm), roughly two cycles over the interval (t=0..15 maps to 2010..2025, grid at 0,2,4,6,8,10,12,15); the oscillation is part of the mechanism -- intermittent risk -- rather than noise.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently from different seats. From Congress's seat it is a live instrument: the votes bind the agenda and produce concessions. From Treasury's seat it is a compliance ritual plus a contingency-planning burden. From a benefit recipient's seat it is a contingent threat to income. From a bondholder's seat it is a priced risk. This reading's claim is that the first seat's experience is theatrical: the instrument's legal force is nil, so the leverage Congress feels is a bluff that works only because the other seats act as if it were real. The gap between the legislators' felt constraint and the legal nullity is the perspectival gap this story records.
 *
 * DIRECTIONALITY LOGIC:
 *   Congress and Treasury administer the arrangement (agenda_setter) and neither is a target of extraction in the directionality sense: Congress bears political cost and gains political return; Treasury bears operational cost. Incumbent legislators are declared beneficiaries because they collect the standoff's political returns, but those returns are positional and non-durable -- spent in the contest, not banked as a rent stream -- which is why gain_flow is diffuse rather than naming them. Federal employees, benefit recipients, and Treasury market participants are the target seats: they bear contingency costs and risk without a seat in the negotiation. Market participants are powerful but mobile, so their exposure is priced and transferable; benefit recipients are trapped and powerless, so the same risk lands as a threat to subsistence.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- congressional control of aggregate borrowing -- is dead: appropriations authorize spending, the public debt clause obliges payment, and the ceiling has not constrained aggregate borrowing in a century. The arrangement persists because it is useful as theater to the political class that administers it. The R5 interview records founding_problem_status dead against disappearance_verdict world_rearranges, the mismatch that flags a zombie: the world is organized around the ritual even though the problem it was built for is gone. The piton classification says the same thing from the metrics: high and rising theater, low extraction, no seat capturing a rent stream. What prevents mislabeling it as pure extraction is the absence of a durable capturer; what prevents mislabeling it as coordination is the absence of any coordination the appropriations process does not already perform.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the statutory_debt_ceiling kernel governs: the ceiling as constitutional nullity, as coordination scaffold, or as extraction snare?',
    'A judicial ruling on Section 4 justiciability, or an actual Treasury invocation followed by the observed market and political response.',
    'Determines whether the ceiling''s extractiveness sits near zero (void), low and benign (coordination), or high and asymmetric (snare).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: this story instantiates the constitutional_nullity_reading.').

omega_variable(
    section_4_justiciability,
    'Is the public debt clause self-executing and judicially enforceable, or a political question committed to the political branches?',
    'A court reaching the merits of a Section 4 challenge; to date courts have dismissed on standing or equitable discretion.',
    'If nonjusticiable, the nullity reading remains a political resource rather than a legal constraint; if justiciable and upheld, the statutory limit is void and the piton collapses into surplusage.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(section_4_justiciability, conceptual, 'Justiciability of the public debt clause.').

omega_variable(
    market_reaction_counterfactual,
    'Would Treasury''s invocation of Section 4 produce market disruption severe enough to vindicate the brinksmanship equilibrium?',
    'Observed auction and yield behavior after an actual invocation; historical analogies are weak because no invocation has occurred.',
    'If markets absorb it calmly, the nullity reading''s fix is cheap and the piton collapses; if disruption is severe, the political constraint is real despite the legal nullity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(market_reaction_counterfactual, empirical, 'Counterfactual market response to a Section 4 invocation.').

omega_variable(
    extraction_attribution,
    'Do the episodic costs of brinksmanship (risk premia, contingency measures, downgrade) count as extraction by the ceiling or as costs of the political equilibrium surrounding it?',
    'Event studies isolating the limit''s contribution to yield premia, and comparison with jurisdictions that have no separate debt limit.',
    'Determines whether base extractiveness sits near 0.05 (pure theater) or near 0.30 (real episodic extraction).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_attribution, empirical, 'Attribution of brinksmanship costs to the ceiling versus the surrounding equilibrium.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statutory_debt_ceiling__constitutional_nullity_reading, 0, 15).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 0, 0.58).
narrative_ontology:measurement_basis(stat_tr_t0, observed).
narrative_ontology:measurement(stat_tr_t2, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 2, 0.66).
narrative_ontology:measurement_basis(stat_tr_t2, observed).
narrative_ontology:measurement(stat_tr_t4, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 4, 0.72).
narrative_ontology:measurement_basis(stat_tr_t4, observed).
narrative_ontology:measurement(stat_tr_t6, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 6, 0.62).
narrative_ontology:measurement_basis(stat_tr_t6, observed).
narrative_ontology:measurement(stat_tr_t8, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 8, 0.7).
narrative_ontology:measurement_basis(stat_tr_t8, observed).
narrative_ontology:measurement(stat_tr_t10, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 10, 0.76).
narrative_ontology:measurement_basis(stat_tr_t10, observed).
narrative_ontology:measurement(stat_tr_t12, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 12, 0.82).
narrative_ontology:measurement_basis(stat_tr_t12, observed).
narrative_ontology:measurement(stat_tr_t15, statutory_debt_ceiling__constitutional_nullity_reading, theater_ratio, 15, 0.85).
narrative_ontology:measurement_basis(stat_tr_t15, observed).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 0, 0.06).
narrative_ontology:measurement_basis(stat_be_t0, observed).
narrative_ontology:measurement(stat_be_t2, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 2, 0.19).
narrative_ontology:measurement_basis(stat_be_t2, observed).
narrative_ontology:measurement(stat_be_t4, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 4, 0.14).
narrative_ontology:measurement_basis(stat_be_t4, observed).
narrative_ontology:measurement(stat_be_t6, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 6, 0.07).
narrative_ontology:measurement_basis(stat_be_t6, observed).
narrative_ontology:measurement(stat_be_t8, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 8, 0.11).
narrative_ontology:measurement_basis(stat_be_t8, observed).
narrative_ontology:measurement(stat_be_t10, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 10, 0.13).
narrative_ontology:measurement_basis(stat_be_t10, observed).
narrative_ontology:measurement(stat_be_t12, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 12, 0.17).
narrative_ontology:measurement_basis(stat_be_t12, observed).
narrative_ontology:measurement(stat_be_t15, statutory_debt_ceiling__constitutional_nullity_reading, base_extractiveness, 15, 0.15).
narrative_ontology:measurement_basis(stat_be_t15, observed).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(statutory_debt_ceiling__constitutional_nullity_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:affects_constraint(statutory_debt_ceiling__constitutional_nullity_reading, statutory_debt_ceiling__coordination_scaffold_reading).
narrative_ontology:affects_constraint(statutory_debt_ceiling__constitutional_nullity_reading, statutory_debt_ceiling__extraction_snare_reading).

% DUAL FORMULATION NOTE:
% The statutory debt ceiling decomposes into three linked readings of one kernel: constitutional nullity (this story; the limit is void against the public debt clause), coordination scaffold (the limit as a procedural device), and extraction snare (the limit as a weaponized boundary). They share a referent and differ in epsilon: near zero under nullity, low-benign under coordination, high-asymmetric under extraction. No single story can carry all three without violating epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
