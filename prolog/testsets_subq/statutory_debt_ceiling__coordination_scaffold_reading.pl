% ============================================================================
% CONSTRAINT STORY: statutory_debt_ceiling__coordination_scaffold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_statutory_debt_ceiling__coordination_scaffold_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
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
 *   constraint_id: statutory_debt_ceiling__coordination_scaffold_reading
 *   human_readable: Statutory Debt Ceiling as Aggregate Borrowing Coordination
 *   domain: constitutional/political_economy/fiscal_governance
 *
 * SUMMARY:
 *   The statutory debt ceiling caps total federal debt outstanding and must
 *   be adjusted periodically by Congress. This reading treats the cap as a
 *   procedural coordination device: Congress fixes an aggregate borrowing
 *   envelope, and Treasury manages issuance, refunding, cash balances, and
 *   debt composition inside it without seeking authorization for each
 *   instrument. Adjustments take the form of limit increases or time-limited
 *   suspensions with sunset dates, so the arrangement runs on recurring
 *   reauthorization rather than a single fixed state. The reading's metrics
 *   describe what its own record shows: low extractiveness with episodic
 *   excursions when the cap binds, moderate theater around adjustment votes,
 *   and alternatives (suspension, repeal, extraordinary measures) that remain
 *   partly open. The claimed type states what the reading holds the
 *   arrangement to be; the metrics state what it observes.
 *
 * KEY AGENTS:
 *   - congress: agenda setter and secondary beneficiary (institutional/mobile) - sets and adjusts the aggregate limit, owns the fiscal checkpoint
 *   - us_treasury: primary beneficiary and administrator (institutional/constrained) - manages debt operations within the cap, invokes extraordinary measures
 *   - treasury_securities_holders: beneficiary (organized/mobile) - rely on predictable issuance and servicing, can reprice or exit
 *   - federal_payment_recipients: payer (powerless/trapped) - bear payment-prioritization risk during binding episodes without a negotiating seat
 *   - future_taxpayers: excluded (powerless/trapped) - inherit the debt but are absent from adjustment negotiations
 *   - fiscal_policy_analysts: analytical observer (analytical/analytical) - estimate the X-date and assess the limit's fiscal effects
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(statutory_debt_ceiling__coordination_scaffold_reading, 0.24).
domain_priors:suppression_score(statutory_debt_ceiling__coordination_scaffold_reading, 0.22).
domain_priors:theater_ratio(statutory_debt_ceiling__coordination_scaffold_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__coordination_scaffold_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(statutory_debt_ceiling__coordination_scaffold_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(statutory_debt_ceiling__coordination_scaffold_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(statutory_debt_ceiling__coordination_scaffold_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(statutory_debt_ceiling__coordination_scaffold_reading, scaffold).
narrative_ontology:human_readable(statutory_debt_ceiling__coordination_scaffold_reading, "Statutory Debt Ceiling as Aggregate Borrowing Coordination").
narrative_ontology:topic_domain(statutory_debt_ceiling__coordination_scaffold_reading, "constitutional/political_economy/fiscal_governance").

domain_priors:requires_active_enforcement(statutory_debt_ceiling__coordination_scaffold_reading).
narrative_ontology:has_sunset_clause(statutory_debt_ceiling__coordination_scaffold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(statutory_debt_ceiling__coordination_scaffold_reading, '96bbdc78-f06b-40d7-ad93-ecdd24ce84ca').
narrative_ontology:cs_kernel_codification('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', formalized).
narrative_ontology:cs_authority_grounding('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', practice).
narrative_ontology:cs_interpretation_layer_present('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca').
narrative_ontology:cs_reading_relation('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', statutory_debt_ceiling__extraction_snare_reading, influences).
narrative_ontology:cs_reading_relation('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', statutory_debt_ceiling__constitutional_nullity_reading, coexists_with).
narrative_ontology:cs_axiom('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', foundational, aggregate_limit_coordinates_fiscal_authority).
narrative_ontology:cs_axiom_status(aggregate_limit_coordinates_fiscal_authority, holdable).
narrative_ontology:cs_axiom_grounding('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', aggregate_limit_coordinates_fiscal_authority, conventional).
narrative_ontology:cs_axiom('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', foundational, routine_adjustment_dominates_hostage_dynamics).
narrative_ontology:cs_axiom_status(routine_adjustment_dominates_hostage_dynamics, holdable).
narrative_ontology:cs_axiom_grounding('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', routine_adjustment_dominates_hostage_dynamics, empirically_contingent).
narrative_ontology:cs_reference_frame('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', routine_aggregate_adjustment_framework).
narrative_ontology:cs_drift_state('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', contemporary_standoff_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('96bbdc78-f06b-40d7-ad93-ecdd24ce84ca', '').
narrative_ontology:cs_kernel_id(statutory_debt_ceiling__coordination_scaffold_reading, statutory_debt_ceiling).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__coordination_scaffold_reading, congress).
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__coordination_scaffold_reading, us_treasury).
narrative_ontology:constraint_beneficiary(statutory_debt_ceiling__coordination_scaffold_reading, treasury_securities_holders).
narrative_ontology:constraint_victim(statutory_debt_ceiling__coordination_scaffold_reading, federal_payment_recipients).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and periodically adjusts the aggregate borrowing limit. It receives Treasury's borrowing projections, attaches conditions in some cycles, and authorizes increases or time-limited suspensions. It owns the fiscal checkpoint and can remove or reform the limit by ordinary legislation, though it also bears blame if borrowing authority lapses.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, congress, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(statutory_debt_ceiling__coordination_scaffold_reading, congress, beneficiary).

% Manages federal debt issuance, auctions, refunding, and cash balances under the aggregate cap. When the cap binds it suspends reinvestment in certain trust funds and prioritizes payments. It gains standing authority to operate in deep markets without instrument-by-instrument approval, but cannot raise the limit itself and must plan around Congress's calendar.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, us_treasury, beneficiary,
    institutional, generational, constrained, national).

% Hold domestic and foreign Treasury debt. They depend on predictable auction schedules and timely coupons, and can shorten duration, demand a premium, or exit when the cap creates technical-default risk. The adjustment cycle gives them periodic information; it also gives them periodic repricing risk.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, treasury_securities_holders, beneficiary,
    organized, biographical, mobile, global).

% Households, contractors, and program beneficiaries who receive federal payments. When the cap binds, they bear payment prioritization risk and uncertainty without a seat in the adjustment negotiation. They cannot exit the arrangement; they depend on Treasury's cash management and on Congress's adjustment timing.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, federal_payment_recipients, payer,
    powerless, biographical, trapped, national).

% Will service the debt accumulated under the arrangement but are not present in any adjustment negotiation. Their exposure is structural and long-lived, and no mechanism gives them voice in the periodic limit decisions.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, future_taxpayers, excluded,
    powerless, generational, trapped, national).

% Estimate the X-date, model Treasury cash flows, and assess whether the limit changes spending. They hold no negotiating seat but supply the shared factual basis used by the other seats.
narrative_ontology:constraint_stakeholder(statutory_debt_ceiling__coordination_scaffold_reading, fiscal_policy_analysts, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(statutory_debt_ceiling__coordination_scaffold_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets an aggregate borrowing envelope so Congress controls total debt while Treasury handles continuous debt issuance, refunding, and cash management without case-by-case authorization; it also regularizes the flow of debt-stock information to Congress and the market.
% TRANSFER_FUNCTION: Moves borrowing authority from Congress to Treasury within a cap; moves debt-stock and cash information from Treasury to Congress; and moves the costs of binding episodes (uncertainty, extraordinary measures, payment-prioritization risk) onto payment recipients and market participants.
% ABSENT_VOICES: Future taxpayers, who inherit the debt but sit in no adjustment negotiation; federal payment recipients, who bear prioritization risk without negotiating access; and holders in jurisdictions with no political channel into the process.
% DISAPPEARANCE_RATIONALE: If the limit vanished overnight, Treasury would keep issuing debt and Congress would keep its spending power, but the periodic aggregate checkpoint, the X-date apparatus, the extraordinary-measures playbook, and the adjustment ritual would need replacement; market participants would reprice the technical-default premium away, and payment recipients would no longer face prioritization risk. The coordination function would migrate to appropriations and Treasury reporting rather than vanish.
% FOUNDING_PROBLEM: Congress needed aggregate control over federal borrowing and a check on executive debt management without authorizing each debt instrument; Treasury needed standing authority to issue, refund, and manage cash in deep markets.
% FOUNDING_PROBLEM_CORROBORATION: Treasury's cash-management statements and auction calendars attest the operational need; GAO and CBO reports document the aggregate control problem; fiscal-policy analysts outside the beneficiary set model the X-date and note that the limit does not constrain spending decisions already enacted. The instrument is contested; the underlying problem is not.
narrative_ontology:disappearance_verdict(statutory_debt_ceiling__coordination_scaffold_reading, world_rearranges).
narrative_ontology:founding_problem_status(statutory_debt_ceiling__coordination_scaffold_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(statutory_debt_ceiling__coordination_scaffold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(statutory_debt_ceiling__coordination_scaffold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(statutory_debt_ceiling__coordination_scaffold_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(statutory_debt_ceiling__coordination_scaffold_reading_tests).
:- end_tests(statutory_debt_ceiling__coordination_scaffold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scaffold: the arrangement's justification is the recurring transition between authorizations (suspensions carry sunset dates), not a permanent steady state, which is why has_sunset_clause is true and active enforcement is declared. Extractiveness 0.24: the cap imposes procedural friction and episodic risk, but no systematic transfer; the value is read at the interval's end. Suppression 0.22: the limit binds Treasury operationally (extraordinary measures, cash prioritization) but Congress can adjust it and has done so repeatedly. Theater 0.30: adjustment votes have performative content (votes that do not change spending already enacted) alongside real information and control functions. Accessibility collapse 0.32: suspension, repeal, and extraordinary measures remain available, so alternatives are only partly closed. Resistance 0.30: condition-attachers, repeal advocates, and Treasury's constrained operations all push against the routine mode. Temporal record: the interval (0-30) covers the modern statutory-limit era; one shared six-point grid (0, 6, 12, 18, 24, 30) is used for both tracked metrics, every metric is authored at every point, the standoff-era point (18) is an excursion rather than the baseline, and the final values equal the base properties. Receipt: the coordination gains are diffuse across seats; no seat captures the extraction.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From Congress's position the limit is a control instrument it owns and can adjust; from Treasury's position it is a periodic operational constraint that forces cash-management workarounds; from holders' positions it is a priced event they can reprice or shorten around; from payment recipients' positions it is concentrated risk with no exit. The base metrics are the aggregate; the engine derives per-seat classifications from the declared roles, powers, exits, and beneficiary/victim data, and this story expects the payment-recipient seat to compute as the most extracted even though the aggregate is low.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are Congress (aggregate control and information without micromanagement), Treasury (standing authority to operate in debt markets), and holders (predictable issuance and servicing). Declared victims are payment recipients, who bear prioritization risk when the cap binds. Beneficiaries with mobile or constrained exit derive toward the beneficiary end; the trapped payment-recipient seat derives toward the target end. Holders are mobile, so their directionality sits nearer the symmetric midpoint: they can exit by shortening duration, and they price the risk rather than absorb it. No directionality overrides are declared because the beneficiary and victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (aggregate borrowing authority without repeated congressional micromanagement) is live: the operational need for debt issuance and cash management is permanent, and no party claims it has disappeared. The reading therefore does not produce the capture signature the R5 mismatch consumer reads: founding_problem_status is live, and disappearance_verdict is world_rearranges because arrangements (adjustment cycles, auction calendars, X-date monitoring) depend on the limit. The reading distinguishes coordination from extraction by locating the mechanism's regular operation in routine adjustment and market function; it does not claim that binding episodes never extract, only that extraction is episodic rather than the operating logic.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement among readings of the statutory debt ceiling kernel located?',
    'Compare the sibling readings'' authored structural data over the same referent: each reading''s epsilon, beneficiary and victim declarations, and per-seat classifications. The disagreement is located at whichever structural element moves between readings: the extraction level of binding episodes, the victim set, or the constitutional validity of the statutory limit.',
    'If the disagreement is located in the extraction level of binding episodes, this reading''s low epsilon is the contested value and the snare reading''s high epsilon is its counterpart; if it is located in constitutional validity, this reading''s coordination account is orthogonal to the nullity dispute and both can be held.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of kernel statutory_debt_ceiling: the coordination_scaffold_reading, which holds the limit to be a procedural borrowing checkpoint. Sibling readings are the extraction_snare_reading, which would raise epsilon and widen the victim set, and the constitutional_nullity_reading, which contests the limit''s validity rather than its operation.').

omega_variable(
    routine_adjustment_vs_structural_brinkmanship,
    'Are debt-limit adjustments routine administrative events, or is brinkmanship the operating logic?',
    'Measure binding episodes per adjustment cycle, time from binding to adjustment, use of extraordinary measures, and market repricing across cycles; compare eras with and without standoffs.',
    'If standoffs are frequent and systematically extract concessions, this reading''s low extractiveness is falsified and the arrangement is better described as extraction; if adjustments remain routine, the coordination reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(routine_adjustment_vs_structural_brinkmanship, empirical, 'Whether periodic adjustments are routine housekeeping or structural hostage-taking.').

omega_variable(
    treasury_discretion_under_the_cap,
    'How much operational discretion does Treasury actually retain within the aggregate cap?',
    'Examine Treasury''s extraordinary-measures inventory, cash-management choices, and the legal opinions constraining payment prioritization during binding episodes.',
    'If discretion collapses when the cap binds, the operational-autonomy component of this reading is overstated and the Treasury seat''s extraction is higher than the base epsilon suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(treasury_discretion_under_the_cap, empirical, 'The scope of Treasury''s operational autonomy inside the limit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(statutory_debt_ceiling__coordination_scaffold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stat_tr_t6, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(stat_tr_t12, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(stat_tr_t18, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(stat_tr_t24, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 24, 0.26).
narrative_ontology:measurement(stat_tr_t30, statutory_debt_ceiling__coordination_scaffold_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(stat_be_t6, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 6, 0.13).
narrative_ontology:measurement(stat_be_t12, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 12, 0.15).
narrative_ontology:measurement(stat_be_t18, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 18, 0.27).
narrative_ontology:measurement(stat_be_t24, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 24, 0.19).
narrative_ontology:measurement(stat_be_t30, statutory_debt_ceiling__coordination_scaffold_reading, base_extractiveness, 30, 0.24).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(statutory_debt_ceiling__coordination_scaffold_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(statutory_debt_ceiling__coordination_scaffold_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(statutory_debt_ceiling__coordination_scaffold_reading, statutory_debt_ceiling__extraction_snare_reading).
narrative_ontology:affects_constraint(statutory_debt_ceiling__coordination_scaffold_reading, statutory_debt_ceiling__constitutional_nullity_reading).

% DUAL FORMULATION NOTE:
% The statutory debt ceiling decomposes into three readings of one kernel: the coordination scaffold reading (this story, low epsilon), the extraction snare reading (high epsilon, hostage-taking), and the constitutional nullity reading (the limit is void under the Fourteenth Amendment's public debt clause). Each reading authors its own epsilon over the same standing arrangement; they are linked as a family rather than merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
