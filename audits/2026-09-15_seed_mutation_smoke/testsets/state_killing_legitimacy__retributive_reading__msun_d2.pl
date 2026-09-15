% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2024-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__msun_d2, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__msun_d2
 *   human_readable: State Killing Legitimacy — Retributive Reading (Lex Talionis)
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their life-right through proportional desert (lex talionis),
 *   with execution serving as a morally justified restoration of societal
 *   order. This constraint models the standing arrangement where the state
 *   administers death as punishment for murder, justified by desert rather
 *   than utility. The offender is cast as a moral debtor who owes their life
 *   to the moral order; society and victims' families are beneficiaries who
 *   receive expressive justice; the executioner institution administers the
 *   penalty. The arrangement includes a sunset clause expiring on 31 December
 *   2031 unless renewed.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d2, 0.82).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__msun_d2, 0.75).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__msun_d2, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d2, extractiveness, 0.82).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d2, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d2, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d2, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d2, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__msun_d2, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__msun_d2, "State Killing Legitimacy — Retributive Reading (Lex Talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__msun_d2, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__msun_d2).
narrative_ontology:has_sunset_clause(state_killing_legitimacy__retributive_reading__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__msun_d2, 'd8a6838e-2bda-4ca6-a009-916cd61849f5').
narrative_ontology:cs_kernel_codification('d8a6838e-2bda-4ca6-a009-916cd61849f5', formalized).
narrative_ontology:cs_authority_grounding('d8a6838e-2bda-4ca6-a009-916cd61849f5', extraction).
narrative_ontology:cs_interpretation_layer_present('d8a6838e-2bda-4ca6-a009-916cd61849f5').
narrative_ontology:cs_reading_relation('d8a6838e-2bda-4ca6-a009-916cd61849f5', state_killing_legitimacy__deterrence_reading__msun_d2, coexists_with).
narrative_ontology:cs_reading_relation('d8a6838e-2bda-4ca6-a009-916cd61849f5', state_killing_legitimacy__abolition_reading__msun_d2, forecloses).
narrative_ontology:cs_axiom('d8a6838e-2bda-4ca6-a009-916cd61849f5', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('d8a6838e-2bda-4ca6-a009-916cd61849f5', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('d8a6838e-2bda-4ca6-a009-916cd61849f5', foundational, life_is_the_only_equivalent_to_murder).
narrative_ontology:cs_axiom_status(life_is_the_only_equivalent_to_murder, holdable).
narrative_ontology:cs_axiom_grounding('d8a6838e-2bda-4ca6-a009-916cd61849f5', life_is_the_only_equivalent_to_murder, deontological).
narrative_ontology:cs_reference_frame('d8a6838e-2bda-4ca6-a009-916cd61849f5', lex_talionis_as_moral_restoration).
narrative_ontology:cs_drift_state('d8a6838e-2bda-4ca6-a009-916cd61849f5', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('d8a6838e-2bda-4ca6-a009-916cd61849f5', '2024-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__msun_d2, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__msun_d2, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__msun_d2, convicted_murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__msun_d2, victims_families).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d2, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d2, moral_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives symbolic restoration of moral balance through proportional punishment; views execution as affirming societal values and deterring moral decay via expressive justice.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% Forfeits life-right as proportional desert for murder; subject to state-administered execution with no legal avenue to avoid punishment once convicted under capital statutes.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, convicted_murderer, payer,
    powerless, immediate, trapped, national).

% Administers the punishment protocol, validates legal proceedings, and carries out the execution; derives institutional legitimacy and operational mandate from upholding the retributive framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, executioner_institution, agenda_setter,
    institutional, generational, constrained, national).

% Interprets and applies capital statutes, ensures procedural compliance, and debates proportionality in courts; retains option to advocate for reform or abolition through legal channels.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, legal_profession, observer,
    organized, biographical, mobile, national).

% Seek closure and moral satisfaction through state-administered proportional punishment; view execution as honoring the deceased and affirming societal condemnation of murder.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, victims_families, beneficiary,
    moderate, biographical, constrained, national).

% Observes the punishment ritual but holds no direct role in its administration or receipt; retains freedom to support or oppose capital punishment through democratic participation and discourse.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d2, general_public, excluded,
    organized, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading__msun_d2, society_moral_order).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading__msun_d2, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Affirms societal moral order through proportional response to extreme wrongdoing, solving the coordination problem of maintaining shared values in the face of murder.
% TRANSFER_FUNCTION: Transfers the life-right from the convicted murderer to society via state-administered execution, moving moral status from offender to collective moral order as proportional desert.
% ABSENT_VOICES: The murdered victim cannot speak; their perspective is represented by proxies (family, state) but lacks direct voice in the punishment process.
% DISAPPEARANCE_RATIONALE: If state killing via lex talionis vanished overnight, murderers would face only incarceration, victims' families would lack state-administered proportional retribution, and society would need alternative mechanisms to express moral condemnation and maintain perceived moral balance.
% FOUNDING_PROBLEM: Early societies faced unchecked vendetta and private vengeance in response to murder, threatening social order and requiring a state-monopolized mechanism for proportional justice.
% FOUNDING_PROBLEM_CORROBORATION: Historical anthropologists and legal historians outside the retributive tradition attest that pre-state societies exhibited cycles of private vengeance requiring institutional intervention; the problem persists where state monopolies on punishment are weak or absent.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__msun_d2, 0.82, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__msun_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82) because the constraint imposes the ultimate penalty—loss of life—based on moral desert, with significant cost to the offender and symbolic benefit to society. Suppression is substantial (0.75) due to the state's monopoly on punishment and legal barriers to avoiding execution once convicted. Theater ratio (0.4) reflects that while the expressive justice function is real, a notable share of the ritual serves to affirm state power and institutionalize the punishment regime. Accessibility collapse (0.6) indicates that alternatives like life imprisonment or restorative justice are partially closed off once the retributive framework is understood as authoritative. Resistance (0.7) arises from moral opposition to state killing, legal challenges, and advocacy for abolition, which the constraint must overcome to persist.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's seat, the constraint is pure extraction—life forfeited with no recourse. From the beneficiary seats (society, victims' families), it is expressive coordination that affirms moral order. The executioner institution sees it as both coordinating (upholding justice) and extracting (institutional self-perpetuation). The engine computes this divergence from structural data: power, exit options, and beneficiary/victim declarations produce seat-specific directionalities that the offender experiences as targeting and beneficiaries as gaining.
 *
 * DIRECTIONALITY LOGIC:
 *   The convicted murderer is the structural target (powerless, trapped exit) bearing the full cost of life forfeiture—directionality near 1.0. Society, victims' families, and the executioner institution are beneficiaries or administrators with constrained or mobile exit, placing their directionality nearer the beneficiary end (0.2–0.4). The legal profession and general public have mobile exit and observer/excluded roles, situating them symmetrically or near-beneficiary. This asymmetry drives divergent effective extraction: high χ for the offender, low/negative χ for beneficiaries.
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive reading avoids mislabeling coordination as pure extraction by acknowledging the genuine coordination function: restoring moral balance through proportional response. It avoids mislabeling extraction as coordination by recognizing the asymmetric cost—life forfeiture borne solely by the offender—requiring active enforcement to suppress alternatives like life imprisonment. The pact holds only because society values the expressive function enough to bear the enforcement cost; were that valuation to collapse, the constraint would fail as a snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_utility_basis,
    'Is the legitimacy of state killing in this reading grounded in moral desert (lex talionis) or forward-looking utility (deterrence/incapacitation)?',
    'Empirical studies comparing jurisdictions with retributive vs. deterrent justifications for capital punishment, measuring public understanding and motivational sources.',
    'If legitimacy is desert-based, the constraint''s extraction is proportional and expressive; if utility-based, it shifts toward deterrence reading and may reduce perceived extraction through incapacitation benefits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_utility_basis, empirical, 'Whether the constraint''s legitimacy rests on backward-looking desert or forward-looking utility.').

omega_variable(
    proportionality_threshold,
    'What establishes the proportionality of life-for-life exchange in lex talionis, and could alternative ratios (e.g., life for liberty) satisfy the moral balance function?',
    'Cross-cultural and historical analysis of punishment ratios in retributive systems, paired with philosophical deliberation on the moral weight of life versus other goods.',
    'If life-for-life is not uniquely proportional, the constraint''s extraction may be excessive; if alternative ratios can achieve moral balance, the current form may be unnecessarily extractive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proportionality_threshold, conceptual, 'Whether the life-for-life ratio in lex talionis is necessary for proportional desert or culturally contingent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__msun_d2, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_tr_t2024, state_killing_legitimacy__retributive_reading__msun_d2, theater_ratio, 2024, 0.3).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_tr_t2027, state_killing_legitimacy__retributive_reading__msun_d2, theater_ratio, 2027, 0.35).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_tr_t2030, state_killing_legitimacy__retributive_reading__msun_d2, theater_ratio, 2030, 0.4).

% Extraction over time
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_be_t2024, state_killing_legitimacy__retributive_reading__msun_d2, base_extractiveness, 2024, 0.75).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_be_t2027, state_killing_legitimacy__retributive_reading__msun_d2, base_extractiveness, 2027, 0.78).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_be_t2030, state_killing_legitimacy__retributive_reading__msun_d2, base_extractiveness, 2030, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_su_t2024, state_killing_legitimacy__retributive_reading__msun_d2, suppression_requirement, 2024, 0.65).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_su_t2027, state_killing_legitimacy__retributive_reading__msun_d2, suppression_requirement, 2027, 0.7).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__msun_d2_su_t2030, state_killing_legitimacy__retributive_reading__msun_d2, suppression_requirement, 2030, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
