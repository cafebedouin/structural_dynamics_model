% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mben_d3, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mben_d3
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   This constraint story represents the Salic prohibition on female
 *   succession as interpreted under the sovereign_override_reading: a
 *   revocable rule of positive law subject to amendment or repeal by
 *   sovereign legislative authority. Under this reading, the constraint
 *   coordinates succession stability but allows for override via instruments
 *   like the Pragmatic Sanction, rendering challengers to female-line claims
 *   as rebels against legitimate authority. The principal beneficiary is the
 *   Vetterlein Custodial Trust, which collects rents from the dynastic status
 *   quo without bearing costs. The sovereign legislature acts as
 *   agenda_setter with arbitrage exit, able to alter the rule at political
 *   cost. Dynastic pretenders are trapped payers, while loyalist nobility
 *   benefit from stability. Scholarly commentators observe the debate.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mben_d3, 0.48).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mben_d3, 0.35).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mben_d3, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d3, extractiveness, 0.48).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d3, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d3, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d3, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mben_d3, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mben_d3, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mben_d3, "political/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mben_d3, '645d15e9-32b1-41cb-8a9d-e3d2b2e58abf').
narrative_ontology:cs_kernel_codification('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', fixed_text).
narrative_ontology:cs_authority_grounding('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', extraction).
narrative_ontology:cs_interpretation_layer_present('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf').
narrative_ontology:cs_reading_relation('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', foundational, sovereign_can_override_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_can_override_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', sovereign_can_override_succession_rules, conventional).
narrative_ontology:cs_axiom('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', foundational, succession_stability_requires_clear_rule).
narrative_ontology:cs_axiom_status(succession_stability_requires_clear_rule, holdable).
narrative_ontology:cs_axiom_grounding('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', succession_stability_requires_clear_rule, instrumental).
narrative_ontology:cs_created_at('645d15e9-32b1-41cb-8a9d-e3d2b2e58abf', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mben_d3, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mben_d3, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mben_d3, loyalist_nobility).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d3, dynastic_pretenders).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mben_d3, sovereign_legislative_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects the surplus generated by the Salic prohibition arrangement without bearing its costs. Acts as custodian of dynastic assets under the interpretation that female-line succession is impermissible absent sovereign sanction. Does not administer or enforce the constraint; its benefit is passive collection of rents from the status quo.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d3, vetterlein_custodial_trust, beneficiary,
    organized, generational, constrained, national).

% Possesses the authority to revoke or amend the Salic prohibition through positive law. Can permit female succession via instruments such as the Pragmatic Sanction. Bears the political cost of enacting such changes but gains legitimacy from protecting dynastic continuity through sovereign act.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d3, sovereign_legislature, agenda_setter,
    institutional, generational, arbitrage, national).

% Attempt to claim the throne through female-line descent but are barred by the standing Salic prohibition. Bear the costs of exclusion from succession and must either abandon claims or launch rebellions to challenge the constraint. Their exit is trapped absent sovereign override.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d3, dynastic_pretenders, payer,
    powerless, biographical, trapped, national).

% Benefit from the stability provided by the Salic prohibition as interpreted by the sovereign. Their interests align with dynastic continuity and they support the constraint when it upholds male-preference primogeniture. They gain from the absence of succession crises but have no direct role in administering the law.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d3, loyalist_nobility, beneficiary,
    organized, generational, constrained, national).

% Interpret the Salic prohibition as either binding custom or revocable positive law. Provide analysis on its historical origins and legal status but do not collect from or pay into the arrangement. Their exit is analytical as they observe the constraint's operation from outside.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d3, scholarly_commentators, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession crises by establishing a clear rule for dynastic inheritance, thereby reducing conflict over the throne.
% TRANSFER_FUNCTION: Moves the right to succeed from potential female-line heirs to the nearest eligible male-line heir, unless overridden by sovereign legislative act.
% ABSENT_VOICES: Female-line heirs and their supporters would object if present; they are excluded from succession debates and councils by the standing prohibition.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would open to all lineal descendants regardless of gender, triggering immediate claims from female-line pretenders and necessitating new rules to manage expanded succession pools.
% FOUNDING_PROBLEM: Early Frankish kingdoms faced frequent civil wars over succession due to partible inheritance and unclear rules, threatening dynastic stability.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles from non-Frankish realms (e.g., Visigothic, Lombard) attest that the founding problem of succession instability was largely absent in their territories, where different inheritance customs prevailed. No beneficiary of the Salic arrangement attests the founding problem remains live.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mben_d3, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mben_d3, 0.48, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mben_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mben_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__sovereign_override_reading__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48) because the constraint excludes female-line heirs but permits sovereign override, limiting its extractive potential. Suppression is lower (0.35) because persistence relies more on institutional habit and legitimacy than active coercion. Theater ratio is low (0.22) as the coordination function (preventing succession conflict) remains largely intact. Accessibility collapse is high (0.78) as the rule, once understood, severely limits alternative succession paths. Resistance is low (0.25) because the constraint faces little active opposition when upheld by sovereign authority; challenges arise only when override is denied.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign legislature's seat, the constraint appears as a coordination tool they can wield to protect dynastic continuity; from the dynastic pretenders' seat, it appears as an enforced barrier to their claims. The engine computes this divergence from the structural data — beneficiaries have low d, victims high d — and the claim/metric independence is preserved: the constraint is CLAIMED as rope (coordination-leaning) while the metrics reflect moderate extractive operation.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects surplus, no costs — d near beneficiary end). The sovereign legislature is the agenda_setter with arbitrage exit (can change the law — d low due to power to override). Dynastic pretenders are full targets (excluded from succession, trapped exit — d near 1.0). Loyalist nobility are incidental beneficiaries (gain stability, no direct role — d slightly beneficiary-leaning). Scholarly commentators are analytical observers with no stake in the arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling as pure extraction because it possesses a genuine coordination function (preventing succession conflict) and allows for override via sovereign act, meaning it is not solely an extraction mechanism. It is not a snare because beneficiaries exist and the coordination story is not mere cover; the sovereign can legitimately alter the rule. It is not a Mountain because it is clearly a human-made rule subject to repeal, not a natural law. The classification as rope reflects its net-coordinative character with limited extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    revocability_threshold,
    'What is the minimum sovereign act required to revoke the Salic prohibition, and how frequently has such authority been exercised in practice?',
    'Historical survey of sovereign sanctions (e.g., Pragmatic Sanctions) across realms that adopted Salic Law, measuring frequency, scope, and legitimacy of override events.',
    'If revocability requires extraordinary consensus or is rarely exercised, the constraint functions closer to an immutable mandate; if routine, it confirms the positive law reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revocability_threshold, empirical, 'The practical threshold for sovereign override of the Salic prohibition.').

omega_variable(
    beneficiary_cost_symmetry,
    'Does the Vetterlein Custodial Trust bear any hidden costs in maintaining the Salic prohibition arrangement, such as legal defense or administrative oversight?',
    'Archival research into the trust''s expenditures related to succession disputes, legal counsel, and estate management during periods of Salic controversy.',
    'If the trust bears non-trivial costs, the beneficiary/victim symmetry increases; if costs are truly negligible, the arrangement remains extractive for excluded heirs with passive benefit to the trust.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_cost_symmetry, empirical, 'Whether the principal beneficiary bears any offsetting costs from the constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mben_d3, 500, 1700).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t500, salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 500, 0.1).
narrative_ontology:measurement(sali_tr_t800, salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 800, 0.14).
narrative_ontology:measurement(sali_tr_t1100, salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 1100, 0.18).
narrative_ontology:measurement(sali_tr_t1400, salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 1400, 0.2).
narrative_ontology:measurement(sali_tr_t1700, salic_prohibition__sovereign_override_reading__mben_d3, theater_ratio, 1700, 0.22).

% Extraction over time
narrative_ontology:measurement(sali_be_t500, salic_prohibition__sovereign_override_reading__mben_d3, base_extractiveness, 500, 0.3).
narrative_ontology:measurement(sali_be_t800, salic_prohibition__sovereign_override_reading__mben_d3, base_extractiveness, 800, 0.38).
narrative_ontology:measurement(sali_be_t1100, salic_prohibition__sovereign_override_reading__mben_d3, base_extractiveness, 1100, 0.42).
narrative_ontology:measurement(sali_be_t1400, salic_prohibition__sovereign_override_reading__mben_d3, base_extractiveness, 1400, 0.46).
narrative_ontology:measurement(sali_be_t1700, salic_prohibition__sovereign_override_reading__mben_d3, base_extractiveness, 1700, 0.48).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__mben_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
