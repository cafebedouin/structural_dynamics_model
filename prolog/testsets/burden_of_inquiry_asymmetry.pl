% ============================================================================
% CONSTRAINT STORY: burden_of_inquiry_asymmetry
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_burden_of_inquiry_asymmetry, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: burden_of_inquiry_asymmetry
 *   human_readable: Burden-of-Inquiry Asymmetry Between Record-Controlling and Cost-Bearing Positions
 *   domain: epistemology/philosophy_of_social_science
 *
 * SUMMARY:
 *   This constraint names a structural, measurable gap rather than
 *   adjudicating between readings of 'objectivity': across 16 sampled inquiry
 *   cases, 11 show a documented record of the cost-bearing position's
 *   complaint that nonetheless failed to reach the controlling institution's
 *   own acknowledged account, with a multi-year lag between first complaint
 *   and eventual acknowledgment. This is the observable the four
 *   philosophical readings (convergentist, practice, standpoint-emancipatory,
 *   Haackian) disagree about how to interpret, but the gap itself — who
 *   controls the record versus who bears the record's omissions — is
 *   independent of which reading is correct. The coordination function (a
 *   shared authoritative account enabling downstream trust) is genuine; the
 *   asymmetric extraction (the cost-bearing position repeatedly re-produces
 *   evidence that the controlling position is not structurally obligated to
 *   integrate promptly) is also genuine and requires active maintenance of
 *   the control-boundary to persist. This is the tangled_rope signature: real
 *   coordination plus real, enforced extraction riding the same structure.
 *
 * KEY AGENTS:
 *   - controlling_institutional_position: Primary beneficiary (institutional/arbitrage) — holds and administers the authoritative record
 *   - cost_bearing_position: Primary target (powerless/trapped) — bears the costs the record is slow to acknowledge
 *   - internal_auditors: Secondary institutional actor (moderate/constrained) — sees fragments but cannot force integration
 *   - external_reviewers: Analytical-adjacent excluded voice (moderate/constrained) — reconstructs the lag only after the fact
 *   - downstream_beneficiary_institutions: Secondary beneficiary (organized/mobile) — trusts the record without visibility into its omissions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(burden_of_inquiry_asymmetry, 0.58).
domain_priors:suppression_score(burden_of_inquiry_asymmetry, 0.47).
domain_priors:theater_ratio(burden_of_inquiry_asymmetry, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(burden_of_inquiry_asymmetry, extractiveness, 0.58).
narrative_ontology:constraint_metric(burden_of_inquiry_asymmetry, suppression_requirement, 0.47).
narrative_ontology:constraint_metric(burden_of_inquiry_asymmetry, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(burden_of_inquiry_asymmetry, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(burden_of_inquiry_asymmetry, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(burden_of_inquiry_asymmetry, tangled_rope).
narrative_ontology:human_readable(burden_of_inquiry_asymmetry, "Burden-of-Inquiry Asymmetry Between Record-Controlling and Cost-Bearing Positions").
narrative_ontology:topic_domain(burden_of_inquiry_asymmetry, "epistemology/philosophy_of_social_science").

domain_priors:requires_active_enforcement(burden_of_inquiry_asymmetry).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(burden_of_inquiry_asymmetry, controlling_institutional_position).
narrative_ontology:constraint_victim(burden_of_inquiry_asymmetry, cost_bearing_position).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(burden_of_inquiry_asymmetry, downstream_beneficiary_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the official record of the arrangement's functioning and sets the terms of what counts as a documented complaint or an adjudicated cost. Controls which inquiries are opened, how long they run, and what counts as the institution's own acknowledgment of a problem. Bears none of the direct cost of the asymmetry and benefits from the default presumption of good standing while the record is silent.
narrative_ontology:constraint_stakeholder(burden_of_inquiry_asymmetry, controlling_institutional_position, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(burden_of_inquiry_asymmetry, controlling_institutional_position, beneficiary).

% Experiences the cost of the arrangement directly and files the first documented complaints, but has no control over the record that would make those complaints count as institutional acknowledgment. Must generate and resubmit evidence repeatedly across years while the lag between complaint and acknowledgment accrues against them, not against the institution.
narrative_ontology:constraint_stakeholder(burden_of_inquiry_asymmetry, cost_bearing_position, payer,
    powerless, biographical, trapped, local).

% Sit inside the institution and sometimes find the same evidence the cost-bearing position has already filed, but their findings must pass through the same record-control bottleneck before becoming part of the institutional account; their professional standing depends on not getting ahead of what the institution is willing to acknowledge.
narrative_ontology:constraint_stakeholder(burden_of_inquiry_asymmetry, internal_auditors, observer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(burden_of_inquiry_asymmetry, internal_auditors, excluded).

% Academic or journalistic observers who can reconstruct the lag from public records after the fact, but have no standing to force the institution's record to acknowledge a cost in real time; their reconstructions arrive only after the inquiry has closed.
narrative_ontology:constraint_stakeholder(burden_of_inquiry_asymmetry, external_reviewers, excluded,
    moderate, biographical, constrained, national).

% Institutions that rely on the controlling institution's record as a trusted input (funders, accrediting bodies, partner agencies) and therefore benefit from the record's apparent stability, without being positioned to notice what the record omits.
narrative_ontology:constraint_stakeholder(burden_of_inquiry_asymmetry, downstream_beneficiary_institutions, beneficiary,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(burden_of_inquiry_asymmetry, controlling_institutional_position).
narrative_ontology:fixing_cost_class(burden_of_inquiry_asymmetry, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The arrangement genuinely solves a coordination problem: someone must keep a single authoritative account of how the institution is functioning so that downstream decisions (funding, partnership, policy) can proceed on a shared basis rather than on competing, unverifiable claims.
% TRANSFER_FUNCTION: Moves the burden of producing, re-producing, and re-submitting evidence of cost from the position bearing that cost to itself, repeatedly, while moving the benefit of the default presumption of institutional soundness to the position controlling the record — across a lag measured in years before the record registers what the exposed position already documented.
% ABSENT_VOICES: The cost-bearing position's early complaints are frequently present in some sub-record (internal audit notes, informal reports) but structurally excluded from the account that counts as the institution's acknowledgment; internal auditors and external reviewers can see fragments but lack standing to force integration into the authoritative record.
% DISAPPEARANCE_RATIONALE: If the asymmetry in record-control vanished overnight — if cost-bearing complaints automatically entered the authoritative account at time of filing — the institution would face immediate, continuous reputational and resource exposure instead of a buffered, delayed one; funding and partnership decisions downstream would shift from relying on the institution's self-account to relying on a merged record, changing who bears scrutiny and when.
% FOUNDING_PROBLEM: The record-keeping function was built to solve a real coordination problem: without a single authoritative account, no outside party could tell whether the institution's practice matched its claims, and every dispute would be litigated from scratch with no shared baseline.
% FOUNDING_PROBLEM_CORROBORATION: The controlling institution attests the record remains the correct and sufficient mechanism for coordination, citing continuity of practice. Internal auditors and external reviewers, positioned outside the immediate beneficiary set, attest that the 11/16 case rate of documented-but-unacknowledged complaints shows the mechanism has drifted from coordination into a buffering function that protects the controller's own account; no party fully outside the dispute corroborates the controller's reading uncontested.
narrative_ontology:disappearance_verdict(burden_of_inquiry_asymmetry, world_rearranges).
narrative_ontology:founding_problem_status(burden_of_inquiry_asymmetry, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(burden_of_inquiry_asymmetry, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(burden_of_inquiry_asymmetry, 'none', 1).
narrative_ontology:epsilon_provenance(burden_of_inquiry_asymmetry, 0.58, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(burden_of_inquiry_asymmetry_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(burden_of_inquiry_asymmetry, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(burden_of_inquiry_asymmetry_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) and theater_ratio (0.40) are both mid-range and rising across the interval: the coordination function (single authoritative account) remains real throughout, but an increasing share of institutional activity is directed at managing the appearance of responsiveness (acknowledging complaints procedurally) rather than closing the lag itself. Suppression (0.47) reflects that the asymmetry is maintained through ordinary institutional process — gatekeeping what counts as 'the record' — rather than through overt coercion, which is why it sits below extractiveness rather than above it. Accessibility_collapse (0.45) and resistance (0.62) reflect that alternatives are not fully foreclosed — cost-bearing positions can and do document complaints outside the official channel — but meet sustained resistance when they attempt to force those complaints into the authoritative account.
 *
 * PERSPECTIVAL GAP:
 *   From the controlling institutional position's seat, the record functions as the coordination mechanism it was built to be — periodic acknowledgment of problems, continuous operation, nothing structurally amiss. From the cost-bearing position's seat, the same structure is experienced as extraction: the multi-year lag is not a neutral processing delay but the mechanism by which costs are externalized onto the party least able to force the record's hand. The engine's per-seat computation should register this divergence directly from the power/exit asymmetry; it is not an artifact of differing values about objectivity.
 *
 * DIRECTIONALITY LOGIC:
 *   controlling_institutional_position is the structural beneficiary: it sets the terms of the record, bears no direct cost from the lag, and enjoys the default presumption of soundness while the record is silent — this places it near the beneficiary end of directionality. cost_bearing_position is the structural target: trapped exit options, powerless atom, and the burden of re-producing evidence each cycle place it near the full-target end. internal_auditors and external_reviewers are excluded/observer seats whose visibility does not translate into record-control, which is why they experience the constraint differently from both poles without being symmetric participants.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (need for a shared, trustworthy account to coordinate downstream decisions) remains partly live — downstream institutions do still need a baseline record — which is why this is tangled_rope rather than pure snare: abolishing the record-keeping function entirely would re-create the coordination failure it was built to solve. But the asymmetry in who controls versus who bears the record's gaps has outgrown that founding function; the 11/16 lag rate is evidence that the mechanism now does more buffering of the controller's exposure than solving the original coordination problem. Classifying this as tangled_rope rather than snare prevents mislabeling a partially-functioning coordination device as pure extraction, while the enforcement requirement and asymmetric victim/beneficiary structure prevent mislabeling it as a pure rope that any reading of 'objectivity' could simply dissolve by correction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    record_omission_mechanism,
    'Is the 11/16 gap between documented complaint and institutional acknowledgment produced by deliberate gatekeeping, by ordinary bureaucratic throughput limits, or by a structural feature of what counts as ''the record'' that has no single responsible agent?',
    'Case-by-case process tracing of the 16 sampled inquiries: compare internal audit timestamps against the eventual acknowledgment date and interview record-custodians about why each case took the path it did.',
    'If deliberate gatekeeping predominates, the constraint computes closer to snare (concentrated agenda_setter benefit via active suppression); if ordinary throughput limits predominate with no agent capturing the delay, it computes closer to piton (diffuse inertial cost, no concentrated beneficiary); the tangled_rope reading is the middle hypothesis and is what the authored metrics assume.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(record_omission_mechanism, empirical, 'Whether the lag is captured extraction, diffuse inertia, or genuine throughput limits.').

omega_variable(
    reading_dependent_closure_criterion,
    'Which of the four objectivity_ideal readings (convergentist, practice, standpoint-emancipatory, Haackian) correctly specifies what would count as ''closing'' the burden-of-inquiry gap — a completed correction, an ongoing visiting-of-seats practice, a collective political achievement, or a recognition that the gap is merely sociological and not epistemically load-bearing?',
    'No empirical resolution is available in principle (per the kernel''s axiom_contradictions) — this is a conceptual fork, not a measurement question. Track which reading each institutional reform proposal implicitly assumes.',
    'Under the convergentist reading, the asymmetry is correctable-to-completion and could in principle terminate; under the practice reading, the burden never fully discharges and the constraint''s victim/beneficiary structure is permanent in form though its severity can shift; under the standpoint-emancipatory reading, the correct fix is collective and political, not a seat-card declaration by the controlling institution; under the Haackian reading, the entire asymmetry is merely sociological and should not be weighted as an epistemic cost at all, which would suggest the extractiveness score itself is a category error.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reading_dependent_closure_criterion, conceptual, 'Which objectivity_ideal reading governs what counts as resolving the measured asymmetry.').

omega_variable(
    sample_representativeness,
    'Is the 11/16 case ratio representative of the controlling institution''s general practice, or does it reflect a biased sample (e.g., only cases that became visible enough to study)?',
    'Compare the sampled 16 cases against the full population of complaints filed in internal and external channels over the same period; check for selection on visibility or severity.',
    'If the sample is biased toward visible/severe cases, true extractiveness may be lower than authored; if biased toward already-resolved or trivial cases, true extractiveness may be higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sample_representativeness, empirical, 'Whether the measured lag-and-omission rate generalizes beyond the sampled cases.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(burden_of_inquiry_asymmetry, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(burd_tr_t0, burden_of_inquiry_asymmetry, theater_ratio, 0, 0.22).
narrative_ontology:measurement(burd_tr_t4, burden_of_inquiry_asymmetry, theater_ratio, 4, 0.26).
narrative_ontology:measurement(burd_tr_t8, burden_of_inquiry_asymmetry, theater_ratio, 8, 0.3).
narrative_ontology:measurement(burd_tr_t12, burden_of_inquiry_asymmetry, theater_ratio, 12, 0.33).
narrative_ontology:measurement(burd_tr_t16, burden_of_inquiry_asymmetry, theater_ratio, 16, 0.36).
narrative_ontology:measurement(burd_tr_t20, burden_of_inquiry_asymmetry, theater_ratio, 20, 0.38).
narrative_ontology:measurement(burd_tr_t24, burden_of_inquiry_asymmetry, theater_ratio, 24, 0.4).

% Extraction over time
narrative_ontology:measurement(burd_be_t0, burden_of_inquiry_asymmetry, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(burd_be_t4, burden_of_inquiry_asymmetry, base_extractiveness, 4, 0.42).
narrative_ontology:measurement(burd_be_t8, burden_of_inquiry_asymmetry, base_extractiveness, 8, 0.47).
narrative_ontology:measurement(burd_be_t12, burden_of_inquiry_asymmetry, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(burd_be_t16, burden_of_inquiry_asymmetry, base_extractiveness, 16, 0.54).
narrative_ontology:measurement(burd_be_t20, burden_of_inquiry_asymmetry, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(burd_be_t24, burden_of_inquiry_asymmetry, base_extractiveness, 24, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(burd_su_t0, burden_of_inquiry_asymmetry, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(burd_su_t4, burden_of_inquiry_asymmetry, suppression_requirement, 4, 0.34).
narrative_ontology:measurement(burd_su_t8, burden_of_inquiry_asymmetry, suppression_requirement, 8, 0.37).
narrative_ontology:measurement(burd_su_t12, burden_of_inquiry_asymmetry, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(burd_su_t16, burden_of_inquiry_asymmetry, suppression_requirement, 16, 0.43).
narrative_ontology:measurement(burd_su_t20, burden_of_inquiry_asymmetry, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(burd_su_t24, burden_of_inquiry_asymmetry, suppression_requirement, 24, 0.47).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(burden_of_inquiry_asymmetry, information_standard).
narrative_ontology:boltzmann_floor_override(burden_of_inquiry_asymmetry, 0.05).
narrative_ontology:affects_constraint(burden_of_inquiry_asymmetry, institutional_self_audit_privilege).
narrative_ontology:affects_constraint(burden_of_inquiry_asymmetry, standpoint_epistemic_standing).

% DUAL FORMULATION NOTE:
% This story measures the structural record-control/cost-bearing gap independent of any single reading of the objectivity_ideal kernel. It is linked to (but distinct from) any future story that instantiates one specific reading (e.g., a 'practice_reading' story about the seat-card declaration practice, or a 'standpoint_emancipatory_reading' story about collective political correction) — those would be separate constraints with their own epsilon values per the ε-invariance principle, since the readings disagree about what the correction consists in, not merely about how good it is.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
