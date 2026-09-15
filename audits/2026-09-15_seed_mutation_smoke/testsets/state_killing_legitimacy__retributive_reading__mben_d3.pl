% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mben_d3, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: state_killing_legitimacy__retributive_reading__mben_d3
 *   human_readable: Retributive Lex Talionis Constraint
 *   domain: criminal_justice/legal_theory
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy treats execution as
 *   morally required desert for murder, grounded in lex talionis. This
 *   constraint coordinates society's demand for proportional justice while
 *   extracting life from the convicted offender. The claimed type is tangled
 *   rope because it genuinely coordinates moral order (beneficiary:
 *   society_moral_order) while asymmetrically extracting life from the
 *   offender (victim: convicted_murderer), requiring active enforcement by
 *   the state execution apparatus. The Vetterlein Custodial Trust note is
 *   inapplicable here as no material surplus is generated; the benefit is
 *   psychic and normative.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d3, 0.82).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mben_d3, 0.75).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mben_d3, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d3, extractiveness, 0.82).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d3, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d3, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mben_d3, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mben_d3, "Retributive Lex Talionis Constraint").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mben_d3, "criminal_justice/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mben_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mben_d3, 'c1af877a-7ff0-489b-b8ef-4d055fc3e056').
narrative_ontology:cs_kernel_codification('c1af877a-7ff0-489b-b8ef-4d055fc3e056', fixed_text).
narrative_ontology:cs_authority_grounding('c1af877a-7ff0-489b-b8ef-4d055fc3e056', lineage).
narrative_ontology:cs_interpretation_layer_present('c1af877a-7ff0-489b-b8ef-4d055fc3e056').
narrative_ontology:cs_reading_relation('c1af877a-7ff0-489b-b8ef-4d055fc3e056', state_killing_legitimacy__deterrence_reading__mben_d3, coexists_with).
narrative_ontology:cs_reading_relation('c1af877a-7ff0-489b-b8ef-4d055fc3e056', state_killing_legitimacy__abolition_reading__mben_d3, coexists_with).
narrative_ontology:cs_axiom('c1af877a-7ff0-489b-b8ef-4d055fc3e056', foundational, lex_talionis_morally_required).
narrative_ontology:cs_axiom_status(lex_talionis_morally_required, holdable).
narrative_ontology:cs_axiom_grounding('c1af877a-7ff0-489b-b8ef-4d055fc3e056', lex_talionis_morally_required, deontological).
narrative_ontology:cs_axiom('c1af877a-7ff0-489b-b8ef-4d055fc3e056', secondary, proportionality_as_moral_equilibrium).
narrative_ontology:cs_axiom_status(proportionality_as_moral_equilibrium, holdable).
narrative_ontology:cs_axiom_grounding('c1af877a-7ff0-489b-b8ef-4d055fc3e056', proportionality_as_moral_equilibrium, deontological).
narrative_ontology:cs_created_at('c1af877a-7ff0-489b-b8ef-4d055fc3e056', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mben_d3, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d3, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mben_d3, convicted_murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d3, victims_family).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mben_d3, proportional_desert_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects psychic and moral utility from seeing desert-based justice done; experiences affirmation of shared norms when punishment aligns with moral intuition of proportionality.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, society_moral_order, beneficiary,
    organized, generational, mobile, national).

% Bears the cost of execution; forfeits life as proportional desert for murder; no alternative outcome satisfies the retributive demand once convicted.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, convicted_murderer, payer,
    powerless, biographical, trapped, national).

% Administers the lethal injection or other execution method; derives institutional legitimacy and budget from carrying out the sentence; has no discretion to substitute alternative punishment once retributive verdict is rendered.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, state_execution_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Receives symbolic closure and moral satisfaction from state-administered proportional punishment; does not collect material gain but experiences psychic benefit from lex talionis fulfillment.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, victims_family, beneficiary,
    moderate, biographical, mobile, national).

% Would argue for abolishing death penalty or substituting life imprisonment; excluded from influence once retributive framing dominates sentencing phase; their voice is structurally silenced in venues where desert is invoked.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, penal_reform_advocates, excluded,
    organized, biographical, arbitrage, national).

% Analyze and defend the retributive reading of state killing; produce jurisprudence justifying lex talionis as morally required; do not bear costs or collect gains from the constraint's operation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d3, legal_scholars_retributive, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the coordination problem of aligning societal moral intuitions with state-administered punishment for the gravest offenses, preventing private vengeance cycles and vendetta.
% TRANSFER_FUNCTION: Transfers the life of the convicted murderer to the satisfaction of societal desert and moral order, from the offender's body to the collective psychic equilibrium of the community.
% ABSENT_VOICES: Penal reform advocates and abolitionists would object if present; they are excluded from sentencing hearings and legislative debates once retributive desert is asserted as the sole justifying principle.
% DISAPPEARANCE_RATIONALE: If the retributive constraint vanished overnight, state killings for murder would cease; life imprisonment would become the maximum penalty; private vengeance might increase in communities distrustful of state justice; the expressive function of proportional desert would disappear from legal culture.
% FOUNDING_PROBLEM: Early legal systems faced the problem of uncontrolled vendetta and private retaliation for murder, threatening social order and requiring a state monopoly on legitimate violence that could satisfy moral demands for proportionality.
% FOUNDING_PROBLEM_CORROBORATION: Historical legal anthropologists outside the retributive tradition attest that the founding problem of vendetta control was real and that early state killing emerged as a response to private vengeance cycles; criminological data shows correlation between retributive sentencing and reduced homicide in high-honor cultures.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mben_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mben_d3, 0.82, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mben_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.82) because the constraint takes the life of the offender as proportional desert, a non-negotiable cost. Suppression is substantial (0.75) because alternatives like life imprisonment are actively suppressed once retributive desert is invoked, and private vengeance is monopolized by the state. Theater ratio is low (0.18) because the coordination function (aligning societal intuitions with state punishment) is genuine and not largely performative; most enforcement serves the retributive purpose directly. Accessibility collapse (0.40) reflects that life imprisonment remains a conceivable alternative but is morally and politically blocked in retributive jurisdictions. Resistance (0.60) comes from offenders' families, penal reform advocates, and international human rights bodies opposing the death penalty on moral grounds.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seat (society_moral_order), the constraint is experienced as morally required coordination that prevents vendetta and affirms justice. From the victim seat (convicted_murderer), the same structure is experienced as irreversible extraction of life with no compensatory benefit, despite claims of desert. The engine computes this divergence from structural data: beneficiaries have low directionality (subsidy/low χ), victims have high directionality (high χ), and the agenda_setter has intermediate d due to its role in enforcement without direct gain.
 *
 * DIRECTIONALITY LOGIC:
 *   Society_moral_order and victims_family are beneficiaries (low d: constraint affirms shared moral intuitions, provides psychic utility). Convicted_murderer is the target (high d: bears the ultimate cost of life forfeiture). State_execution_apparatus is the agenda_setter (administers the constraint, derives institutional legitimacy from it, but does not collect the psychic benefit — its d is intermediate due to constrained exit and duty-bound role). Penal reform advocates are excluded (would object but are structurally barred from influencing sentencing once retributive framing dominates).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction labeling because it provides genuine coordination: solving the vendetta problem and aligning state power with societal moral intuitions. It avoids pure coordination labeling because the extraction is asymmetric and morally contested — someone pays (the offender's life) while others benefit (society's moral satisfaction). The mandatrophy is resolved by recognizing both functions coexist in the same structure: coordination enables the extraction's legitimacy, and the extraction (as desert) validates the coordination's moral basis. If either function alone dominated, it would be rope or snare; the hybrid structure is essential to its persistence in societies that retain death penalty for murder.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_utility_tradeoff,
    'Is the psychic benefit to society from proportional desert real and measurable, or is it a retrospective justification for state power exercised through killing?',
    'Cross-cultural studies measuring societal well-being, trust in legal system, and vengeance inhibition in jurisdictions with vs. without death penalty for murder, controlling for confounding factors.',
    'If the psychic benefit is real and substantial, the coordination function is strengthened; if it is epiphenomenal or weakly correlated, the constraint leans toward snare as extraction draped in moral rhetoric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_utility_tradeoff, empirical, 'Whether societal benefit from lex talionis is genuine or instrumentalized.').

omega_variable(
    material_surplus_question,
    'Does the Vetterlein Custodial Trust, referenced in the beneficiary note, actually collect any material surplus from the operation of this constraint, or is the note inapplicable to the retributive reading?',
    'Financial audits of state execution budgets and trust disbursements in jurisdictions where the trust is named; tracing any funds from execution-related fees, asset forfeiture, or inmate labor to the trust.',
    'If the trust collects material surplus, it becomes a concentrated beneficiary, potentially shifting the constraint toward snare if the beneficiary is distinct from society_moral_order. If no surplus exists, the beneficiary remains diffuse and psychic, supporting the tangled rope classification.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(material_surplus_question, empirical, 'Whether the named beneficiary entity actually gains from the constraint''s operation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mben_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 10, 0.13).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 20, 0.15).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 30, 0.16).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 40, 0.17).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__mben_d3, theater_ratio, 50, 0.18).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 10, 0.73).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 20, 0.76).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 30, 0.79).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 40, 0.81).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__mben_d3, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 10, 0.63).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 20, 0.66).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 30, 0.69).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 40, 0.72).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__mben_d3, suppression_requirement, 50, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
