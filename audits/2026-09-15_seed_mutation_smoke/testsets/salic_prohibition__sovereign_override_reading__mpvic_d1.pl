% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mpvic_d1, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mpvic_d1
 *   human_readable: Salic Prohibition as Sovereign-Override Positive Law
 *   domain: constitutional_law/political_history
 *
 * SUMMARY:
 *   Salic Law, originating as Frankish custom forbidding female succession,
 *   is read here as revocable positive law subject to sovereign legislative
 *   authority via Pragmatic Sanction. The reigning sovereign can override the
 *   prohibition to secure dynastic continuity, benefiting the chosen line
 *   while extracting legitimacy costs from excluded cadet branches. This
 *   reading treats the constraint as a coordination device (preventing
 *   succession conflict) with asymmetric extraction (sovereign gains
 *   stability, cadet branches lose inheritance rights). The kernel context
 *   specifies this as one reading of the Salic prohibition kernel, distinct
 *   from immutable mandate and cognatic reversion readings.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d1, 0.68).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mpvic_d1, 0.72).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mpvic_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d1, extractiveness, 0.68).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d1, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d1, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mpvic_d1, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mpvic_d1, "Salic Prohibition as Sovereign-Override Positive Law").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mpvic_d1, "constitutional_law/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__mpvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mpvic_d1, '1e00530d-5ae5-48ee-a0df-b1c72245d61a').
narrative_ontology:cs_kernel_codification('1e00530d-5ae5-48ee-a0df-b1c72245d61a', fixed_text).
narrative_ontology:cs_authority_grounding('1e00530d-5ae5-48ee-a0df-b1c72245d61a', lineage).
narrative_ontology:cs_interpretation_layer_present('1e00530d-5ae5-48ee-a0df-b1c72245d61a').
narrative_ontology:cs_reading_relation('1e00530d-5ae5-48ee-a0df-b1c72245d61a', salic_prohibition__immutable_mandate_reading__mpvic_d1, forecloses).
narrative_ontology:cs_reading_relation('1e00530d-5ae5-48ee-a0df-b1c72245d61a', salic_prohibition__cognatic_reversion_reading__mpvic_d1, influences).
narrative_ontology:cs_axiom('1e00530d-5ae5-48ee-a0df-b1c72245d61a', foundational, sovereign_can_modify_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_can_modify_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('1e00530d-5ae5-48ee-a0df-b1c72245d61a', sovereign_can_modify_succession_rules, conventional).
narrative_ontology:cs_axiom('1e00530d-5ae5-48ee-a0df-b1c72245d61a', foundational, dynastic_continuity_justifies_sovereign_discretion).
narrative_ontology:cs_axiom_status(dynastic_continuity_justifies_sovereign_discretion, holdable).
narrative_ontology:cs_axiom_grounding('1e00530d-5ae5-48ee-a0df-b1c72245d61a', dynastic_continuity_justifies_sovereign_discretion, deontological).
narrative_ontology:cs_reference_frame('1e00530d-5ae5-48ee-a0df-b1c72245d61a', strict_salic_exclusion_as_customary_law).
narrative_ontology:cs_drift_state('1e00530d-5ae5-48ee-a0df-b1c72245d61a', post_pragmatic_sanction_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1e00530d-5ae5-48ee-a0df-b1c72245d61a', '2026-06-11T10:30:00Z').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mpvic_d1, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d1, reigning_sovereign).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d1, legitimate_dynasty_line).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mpvic_d1, cadet_branches_excluded_by_pragmatic_sanction).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mpvic_d1, dynastic_continuity_principle).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mpvic_d1, sovereign_prerogative_in_succession).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Possesses legislative authority to enact Pragmatic Sanctions overriding Salic Law; benefits from secured dynastic continuity through chosen heir; faces rebellion if override lacks legitimacy.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d1, reigning_sovereign, agenda_setter,
    institutional, generational, constrained, national).

% The royal line whose succession is secured by sovereign override; gains stable inheritance but depends on sovereign's continued authority for legitimacy.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d1, legitimate_dynasty_line, beneficiary,
    institutional, generational, constrained, national).

% Royal cadet branches whose succession rights are extinguished by override; bear loss of inheritance and status; cannot exit their dynastic identity despite exclusion.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d1, cadet_branches_excluded_by_pragmatic_sanction, payer,
    moderate, biographical, identity_locked, national).

% Claims based on pre-Salic or cognatic succession; excluded from consideration; would object if admitted but lack standing.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d1, dynastic_pretenders, excluded,
    powerless, biographical, trapped, national).

% Representative bodies that may ratify or resist sovereign overrides; analyze legitimacy but lack initiative to enforce Salic Law independently.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d1, estates_general_parliament, observer,
    organized, generational, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Secures undisputed dynastic succession by preventing competing claims through female-line exclusion, reducing civil war over inheritance.
% TRANSFER_FUNCTION: Moves the expectation of inheritance from cadet branches to the sovereign's chosen line via legislative act, concentrating succession privilege in fewer hands.
% ABSENT_VOICES: Cadet branches and cognatic heirs would object if admitted; they are excluded by the very mechanism (Pragmatic Sanction) that resolves succession disputes.
% DISAPPEARANCE_RATIONALE: If the sovereign's authority to override Salic Law vanished, succession would revert to strict Salic exclusion, potentially triggering dynastic conflicts over female-line claims and requiring re-evaluation of all prior Pragmatic Sanctions.
% FOUNDING_PROBLEM: Frankish kingdoms needed a clear rule to prevent partition of lands among male heirs and ensure military cohesion under a single ruler.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers (e.g., Widukind of Corvey) attest the original problem was preventing partible inheritance; modern historians outside nationalist traditions confirm Salic Law addressed Frankish-specific concerns, not universal succession principles.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mpvic_d1, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mpvic_d1, 0.68, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mpvic_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__sovereign_override_reading__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is substantial (0.68) because the override transfers inheritance expectations from cadet branches to the sovereign's line, creating asymmetric benefits. Suppression is high (0.72) because overriding Salic Law requires active enforcement to suppress cadet branch claims and prevent rebellion. Theater ratio is low (0.25) as the coordination function (dynastic stability) remains genuine, though enforcement increasingly serves sovereign interest. Measurements show gradual increase in extractiveness and suppression as sovereigns used overrides more routinely, hardening the arrangement.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign's seat, the constraint appears as legitimate coordination securing dynastic peace. From the cadet branches' seat, it appears as extractive suppression of their birthright. The engine computes this divergence from structural data — sovereign as agenda_setter with constrained exit, cadet branches as payer with identity_locked exit.
 *
 * DIRECTIONALITY LOGIC:
 *   The sovereign is the structural beneficiary (sets rules, gains stability — d near beneficiary end). The legitimate dynasty line benefits indirectly but depends on sovereign's will. Cadet branches are identity-locked targets (cannot exit dynastic identity, bear costs of exclusion — d near target end). Pretenders are trapped by lack of standing. Estates have mobile exit as they can shift allegiance based on legitimacy assessments.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy: the founding problem (preventing Frankish partible inheritance) is dead, yet the arrangement persists via sovereign override. It persists not because it solves the original problem, but because it serves the coordination function of preventing succession conflict while allowing sovereign discretion — a hybrid that risks becoming extractive if overrides become routine without legitimacy checks.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_legitimacy_threshold,
    'What level of legitimacy (e.g., estates consent, hereditary custom) is required for a Pragmatic Sanction to override Salic Law without triggering successful rebellion?',
    'Comparative analysis of historical overrides: success rates correlated with estates ratification, contemporaneous acceptance, and absence of foreign-backed cadet branch invasions.',
    'If legitimacy thresholds are low, the constraint risks becoming a snare where sovereigns extract freely; if high, it remains a tangled rope requiring coordination for stability.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_legitimacy_threshold, empirical, 'Legitimacy conditions for valid sovereign override of succession rules.').

omega_variable(
    dynastic_identity_persistence,
    'To what extent do excluded cadet branches retain dynastic identity and claims despite legal extinction of their succession rights?',
    'Historical tracing of cadet branch marriages, titles, and pretender movements post-exclusion; measurement of lingering symbolic or political influence.',
    'If identity persists strongly, suppression is underestimated as identity-locked targets bear costs beyond legal exclusion; if weak, the constraint coordinates more cleanly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dynastic_identity_persistence, empirical, 'Whether dynastic identity survives legal disinheritance, affecting exit_options realism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mpvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t0, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 0, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t10, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 10, 0.15).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t20, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 20, 0.18).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t30, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 30, 0.2).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t40, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 40, 0.22).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_tr_t50, salic_prohibition__sovereign_override_reading__mpvic_d1, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t0, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t10, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t20, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t30, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 30, 0.62).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t40, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 40, 0.65).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_be_t50, salic_prohibition__sovereign_override_reading__mpvic_d1, base_extractiveness, 50, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t0, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t10, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t20, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t30, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 30, 0.65).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t40, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d1_su_t50, salic_prohibition__sovereign_override_reading__mpvic_d1, suppression_requirement, 50, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
