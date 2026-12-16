% ============================================================================
% CONSTRAINT STORY: legitimacy_of_practice_standardization__endogenous_displacement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-03-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_practice_standardization__endogenous_displacement_reading, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: legitimacy_of_practice_standardization__endogenous_displacement_reading
 *   human_readable: Emergent-Usage Legitimation of Civil-Calendar Standardization (Endogenous Displacement Reading)
 *   domain: political/social/institutional_change
 *
 * SUMMARY:
 *   One reading of the practice-standardization kernel: the
 *   endogenous-displacement reading, on which a practice change is legitimate
 *   exactly when it emerges from voluntary adoption driven by perceived
 *   utility or cultural evolution. The referent is civil time-reckoning in
 *   the British Isles and the Atlantic dependencies, 1600-1782: Scottish
 *   adoption of the Gregorian under the privy council, a century and a half
 *   of merchant double-dating while England kept the Julian year, statutory
 *   ratification in 1750-52, and the Irish act of 1782. The reading's own
 *   prediction (gradual adoption curves, regional variation, elite-to-mass
 *   diffusion, temporary resistance, a transitional double life) fits the
 *   adoption record well and the distributive record poorly: the double life
 *   did not end - Quaker month numbering, Catholic feasts, Episcopalian holy
 *   days, and the fiscal year all outlived it - and the transition's cost
 *   fell where the voice was weakest. Per the epsilon-invariance rule, the
 *   dress analogue and the Ottoman, Russian, or Japanese calendar cases are
 *   separate constraints in the same family, not measurement variants of this
 *   one.
 *
 * KEY AGENTS:
 *   - commercial_intermediaries: early voluntary adopters (organized power, mobile exit) - the reading's legitimacy source
 *   - astronomers_and_navigators: technical witnesses (moderate power, mobile exit)
 *   - exchequer_and_fiscal_administrators: administrators and durable beneficiaries (institutional power, constrained exit)
 *   - ecclesiastical_calendar_authorities: holders of the liturgical reckoning (institutional power, constrained exit)
 *   - rural_tenant_households: primary cost bearers (powerless, trapped)
 *   - traditional_ritual_communities: identity-locked practitioners (moderate, identity_locked)
 *   - irish_catholic_majority: cost bearers without voice (powerless, trapped, excluded)
 *   - The analytical observer seat sees the full structure: adoption, ratification, cost allocation, and retention.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_practice_standardization__endogenous_displacement_reading, 0.52).
domain_priors:suppression_score(legitimacy_of_practice_standardization__endogenous_displacement_reading, 0.38).
domain_priors:theater_ratio(legitimacy_of_practice_standardization__endogenous_displacement_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__endogenous_displacement_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__endogenous_displacement_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(legitimacy_of_practice_standardization__endogenous_displacement_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_practice_standardization__endogenous_displacement_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_practice_standardization__endogenous_displacement_reading, "Emergent-Usage Legitimation of Civil-Calendar Standardization (Endogenous Displacement Reading)").
narrative_ontology:topic_domain(legitimacy_of_practice_standardization__endogenous_displacement_reading, "political/social/institutional_change").

domain_priors:requires_active_enforcement(legitimacy_of_practice_standardization__endogenous_displacement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_practice_standardization__endogenous_displacement_reading, 'aba1de00-3820-4b52-8b08-ce30fe4d346b').
narrative_ontology:cs_kernel_codification('aba1de00-3820-4b52-8b08-ce30fe4d346b', implicit).
narrative_ontology:cs_authority_grounding('aba1de00-3820-4b52-8b08-ce30fe4d346b', practice).
narrative_ontology:cs_interpretation_layer_present('aba1de00-3820-4b52-8b08-ce30fe4d346b').
narrative_ontology:cs_reading_relation('aba1de00-3820-4b52-8b08-ce30fe4d346b', legitimacy_of_practice_standardization__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('aba1de00-3820-4b52-8b08-ce30fe4d346b', legitimacy_of_practice_standardization__dual_practice_equilibrium_reading, influences).
narrative_ontology:cs_axiom('aba1de00-3820-4b52-8b08-ce30fe4d346b', foundational, voluntary_adoption_is_sufficient_legitimation).
narrative_ontology:cs_axiom_status(voluntary_adoption_is_sufficient_legitimation, holdable).
narrative_ontology:cs_axiom_grounding('aba1de00-3820-4b52-8b08-ce30fe4d346b', voluntary_adoption_is_sufficient_legitimation, deontological).
narrative_ontology:cs_axiom('aba1de00-3820-4b52-8b08-ce30fe4d346b', secondary, emergent_practice_tracks_utility).
narrative_ontology:cs_axiom_status(emergent_practice_tracks_utility, holdable).
narrative_ontology:cs_axiom_grounding('aba1de00-3820-4b52-8b08-ce30fe4d346b', emergent_practice_tracks_utility, instrumental).
narrative_ontology:cs_reference_frame('aba1de00-3820-4b52-8b08-ce30fe4d346b', emergent_usage_legitimation).
narrative_ontology:cs_drift_state('aba1de00-3820-4b52-8b08-ce30fe4d346b', contemporary_standardization_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('aba1de00-3820-4b52-8b08-ce30fe4d346b', '').
narrative_ontology:cs_kernel_id(legitimacy_of_practice_standardization__endogenous_displacement_reading, legitimacy_of_practice_standardization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__endogenous_displacement_reading, commercial_intermediaries).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__endogenous_displacement_reading, astronomers_and_navigators).
narrative_ontology:constraint_beneficiary(legitimacy_of_practice_standardization__endogenous_displacement_reading, exchequer_and_fiscal_administrators).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__endogenous_displacement_reading, rural_tenant_households).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__endogenous_displacement_reading, traditional_ritual_communities).
narrative_ontology:constraint_victim(legitimacy_of_practice_standardization__endogenous_displacement_reading, irish_catholic_majority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Merchant houses, insurers, and shipping correspondents who date bills, policies, and letters across jurisdictions. They kept two dates in the same document for a century and a half before any statute, because one reckoning lowered the cost of every cross-border transaction. Their exit is real: a firm can keep a private reckoning or move its business to a jurisdiction on the other calendar. The utility they realized is the reading's core evidence.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, commercial_intermediaries, beneficiary,
    organized, biographical, mobile, continental).

% Computers of ephemerides, instrument makers, and ships' officers whose tables and almanacs only agree if the date is shared. They supplied the technical case that the reform was a correction rather than a confession. They are mobile: their work follows whichever observatory or nation adopts the better tables, and they bear almost none of the rearrangement cost.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, astronomers_and_navigators, beneficiary,
    moderate, biographical, mobile, global).

% Officers of the revenue who date assessments, exchequer terms, and debt service. They administer the standard and are also among its most durable beneficiaries: when the eleven days were removed in 1752, the revenue kept the old Lady Day for its own year, so the fiscal year continued to open on what is now 5 April. Their exit is constrained; they are the calendar's keeper, not its customer.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, exchequer_and_fiscal_administrators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_practice_standardization__endogenous_displacement_reading, exchequer_and_fiscal_administrators, beneficiary).

% Bishops, kirk sessions, and the Roman curia, who hold the liturgical reckoning and had already made the Gregorian correction on their own authority in 1582. In this reading they are one source of adoption among others: their decree supplied the technical reform but not the compliance of Protestant merchants. They cannot abandon the liturgy's calendar without abandoning the liturgy.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, ecclesiastical_calendar_authorities, agenda_setter,
    institutional, civilizational, constrained, continental).

% Tenants and smallholders whose rents, hires, fairs, and customary terms fell on quarter days. When the quarter days moved, their obligations moved with them, and the eleven omitted days fell inside their terms rather than outside them. They had no part in the decision, little access to the almanacs that explained it, and no practical way to keep a separate reckoning for a lease. Exit is effectively nil while they hold land.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, rural_tenant_households, payer,
    powerless, biographical, trapped, local).

% Congregations that keep a ritual calendar: Quaker meetings that numbered the months rather than naming them, Catholic and Episcopalian bodies with feast days and fasts, dissenting sects with their own observances. They can use the civil date for business and the old reckoning for worship, but that double life is a discipline, not a choice: the community is constituted by the observance. Leaving the calendar means leaving the meeting.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, traditional_ritual_communities, payer,
    moderate, generational, identity_locked, regional).

% Tenants, labourers, and small farmers in Ireland, whose civil dating was set by a Dublin parliament they could not sit in, and whose fairs, rent days, and legal terms were re-dated in 1782. They already kept the Gregorian for worship, so the change brought them no ritual gain while rearranging the agrarian year. They bear the cost and have no voice in the same institution.
narrative_ontology:constraint_stakeholder(legitimacy_of_practice_standardization__endogenous_displacement_reading, irish_catholic_majority, payer,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(legitimacy_of_practice_standardization__endogenous_displacement_reading, irish_catholic_majority, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_practice_standardization__endogenous_displacement_reading, exchequer_and_fiscal_administrators).
narrative_ontology:fixing_cost_class(legitimacy_of_practice_standardization__endogenous_displacement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes a single mutually legible date for contracts, correspondence, credit, court terms, shipping, and tax schedules across jurisdictions that had kept different reckonings, so that a dated obligation means the same thing to both parties without per-transaction conversion.
% TRANSFER_FUNCTION: Moves the burden of adjustment from the coordinating centres (commercial houses, the revenue, the courts) to the periphery (tenants, ritual congregations, the Irish majority): the centres gain legibility and the periphery absorbs the re-dating of rents, fairs, holidays, and obligations, plus the eleven days retained in the revenue year.
% ABSENT_VOICES: Tenants, ritual congregations, and the Irish Catholic majority would object that a 'technical' change re-dated their obligations, and none of them sat in the councils that ratified it; the one objection that reached the record ('give us back our eleven days') was answered administratively rather than negotiated.
% DISAPPEARANCE_RATIONALE: Every dated instrument would become ambiguous at once: leases, bonds, court terms, hiring fairs, shipping schedules, and the revenue year. The double dating merchants already practised shows the coordination would be improvised immediately; but the allocation of cost (whose quarter-day moves) would have to be renegotiated, and the ritual calendars would lose the civil counterpart against which they are measured.
% FOUNDING_PROBLEM: In a society running several reckonings at once (ecclesiastical, legal, agrarian, commercial), the same dated obligation means different things in different places: a Scottish and an English correspondent writing on the same day mean different days.
% FOUNDING_PROBLEM_CORROBORATION: The adopters attest the problem (merchant correspondence, astronomical tables), but they are beneficiaries, so their testimony is not corroboration. From outside that set: the ritual congregations kept the old reckoning for centuries, which attests the problem was never solved for them; the tenants' complaint attests the cost was not a fiction; and the revenue's retained 5 April year is evidence against the administering seat's own interest - even it did not treat the coordination as complete.
narrative_ontology:disappearance_verdict(legitimacy_of_practice_standardization__endogenous_displacement_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimacy_of_practice_standardization__endogenous_displacement_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_practice_standardization__endogenous_displacement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_practice_standardization__endogenous_displacement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_practice_standardization__endogenous_displacement_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_practice_standardization__endogenous_displacement_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_practice_standardization__endogenous_displacement_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_practice_standardization__endogenous_displacement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is mid-range (0.52 at the end of the interval) because the arrangement genuinely coordinates - a shared date is a large, real benefit - and genuinely extracts: the transition's costs were assigned to seats with no voice, and the revenue retained its eleven days. Suppression is lower (0.38): the machinery is legal and economic rather than violent - a date that courts and tax accept and that employers require. Theater (0.40, rising) is substantial: the reform's justification ('merely technical, no one is harmed') is repeated in almanac prefaces, statutes, and sermons while the redistribution it accomplishes becomes less visible rather than smaller. Accessibility collapse (0.45) is moderate: the double life stayed possible for a long time, which is precisely why the reading's 'transitional' prediction is contestable. Resistance (0.50) is real but episodic - Protestant refusal 1582-1700, the 1752 disturbances and the durable popular complaint, Irish and later Orthodox retention. The three series share one time grid (1600/1650/1700/1752/1760/1782) so no metric is backfilled from its end state; the 1752 peak in extractiveness is the transition year itself. Base metrics describe the state at the interval's end.
 *
 * PERSPECTIVAL GAP:
 *   From the merchants' or astronomers' seat the constraint is coordination: they chose it, it lowered their costs, and they could leave. From the tenants' seat it is a re-dating of obligations they never agreed to, arriving with a statute and an almanac they could not read. From the revenue's seat it is legibility plus eleven days a year. One structure, three different objects - the engine computes the seats from the declared structure rather than from any authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries - commercial intermediaries, astronomers, the revenue - sit toward the beneficiary end (low d): the arrangement subsidizes their work and they can arbitrage it. Victims sit toward the target end (high d): tenants are trapped by land tenure and powerless, so near full-target; ritual communities are identity-locked, which is nearer full-target than a mobile payer because the exit cost includes the self; the Irish majority is powerless, trapped, and excluded. No overrides are needed: the declared beneficiary/victim structure already separates the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding coordination problem - several reckonings in one society - is still live, so this is not a mandatrophic shell. What has aged is the legitimation narrative: 'voluntary adoption' describes the first century and a half better than the last. The residual 5 April revenue year is a clean specimen of an extraction that outlived every stated reason for it. The classification question is whether this is coordination with extraction layered on (tangled rope) or extraction with a coordination cover story (snare): the merchants' adoption was genuinely mutually beneficial and preceded any enforcement, which is why tangled rope is the honest claim, while the Irish case is the one that pulls toward snare. If the double life proves durable rather than transitional, the constraint is better modelled as domain-partitioned coordination and the displacement reading loses its descriptive claim - that is the omega, not a conclusion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    voluntary_phase_versus_ratified_decree,
    'Was the adoption that legitimized the new reckoning genuinely voluntary, or was the ''voluntary'' commercial phase already structured by state-backed credit, litigation, and employment?',
    'Compare merchant ledgers, court records of dated instruments, and the petitions that preceded the 1750 Act against the timing of statutory enforcement.',
    'If the voluntary phase was itself shaped by coercive advantage, the reading''s legitimation claim fails and the constraint is better classified as extraction with a coordination cover story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_phase_versus_ratified_decree, empirical, 'Whether the endogenous adoption was voluntary or already coerced.').

omega_variable(
    double_life_durability,
    'Is the double life (civil Gregorian, ritual older reckoning) a transitional phase or a stable equilibrium?',
    'Long-run retention data from communities that keep a parallel ritual calendar for centuries after the civil change: dissenters, Catholics, Jews, and later the Orthodox churches.',
    'If retention is stable rather than transitional, the dual-practice reading is descriptively superior and this reading''s displacement prediction is false; the constraint would be better modelled as domain-partitioned coordination.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(double_life_durability, empirical, 'Whether the parallel-calendar double life is transitional or durable.').

omega_variable(
    utility_versus_status_emulation,
    'Did adopters choose the new reckoning because it was more useful, or because it signalled status and access to a modernizing elite?',
    'Comparative adoption timing across merchants, gentry, professionals, and tenants, controlling for the actual commercial benefit at each position.',
    'If status emulation dominates, ''cultural evolution'' describes a ratchet rather than utility discovery, and the legitimacy claim is weakened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(utility_versus_status_emulation, empirical, 'Whether adoption tracked utility or elite emulation.').

omega_variable(
    reading_location_in_kernel,
    'Where exactly do the three readings of this kernel disagree: on who holds authority over practice, on whether change should be ratified or decreed, or on whether domains are separable?',
    'Structural comparison of the readings'' declared authority grounding and reference frames; a reading that differs only in time horizon collapses into its sibling.',
    'Locates the kernel disagreement. If the endogenous reading differs from the dual-practice reading only in predicting a transition rather than an equilibrium, the two are one constraint with a temporal parameter and should be merged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_in_kernel, conceptual, 'Locates the committer-axis disagreement among the kernel''s readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_practice_standardization__endogenous_displacement_reading, 1600, 1782).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t1600, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1600, 0.18).
narrative_ontology:measurement(legi_tr_t1650, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1650, 0.22).
narrative_ontology:measurement(legi_tr_t1700, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1700, 0.26).
narrative_ontology:measurement(legi_tr_t1752, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1752, 0.33).
narrative_ontology:measurement(legi_tr_t1760, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1760, 0.37).
narrative_ontology:measurement(legi_tr_t1782, legitimacy_of_practice_standardization__endogenous_displacement_reading, theater_ratio, 1782, 0.4).

% Extraction over time
narrative_ontology:measurement(legi_be_t1600, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1600, 0.3).
narrative_ontology:measurement(legi_be_t1650, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1650, 0.36).
narrative_ontology:measurement(legi_be_t1700, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1700, 0.42).
narrative_ontology:measurement(legi_be_t1752, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1752, 0.62).
narrative_ontology:measurement(legi_be_t1760, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1760, 0.57).
narrative_ontology:measurement(legi_be_t1782, legitimacy_of_practice_standardization__endogenous_displacement_reading, base_extractiveness, 1782, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t1600, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1600, 0.08).
narrative_ontology:measurement(legi_su_t1650, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1650, 0.12).
narrative_ontology:measurement(legi_su_t1700, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1700, 0.18).
narrative_ontology:measurement(legi_su_t1752, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1752, 0.34).
narrative_ontology:measurement(legi_su_t1760, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1760, 0.36).
narrative_ontology:measurement(legi_su_t1782, legitimacy_of_practice_standardization__endogenous_displacement_reading, suppression_requirement, 1782, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_practice_standardization__endogenous_displacement_reading, information_standard).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__endogenous_displacement_reading, legitimacy_of_practice_standardization__exogenous_override_reading).
narrative_ontology:affects_constraint(legitimacy_of_practice_standardization__endogenous_displacement_reading, legitimacy_of_practice_standardization__dual_practice_equilibrium_reading).

% DUAL FORMULATION NOTE:
% Constraint family from one kernel: the same practice change can be read as ratified adoption, as decree, or as domain partition. Each reading is a separate constraint with its own epsilon; they are linked rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
