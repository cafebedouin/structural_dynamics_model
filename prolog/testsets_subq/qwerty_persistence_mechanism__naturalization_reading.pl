% ============================================================================
% CONSTRAINT STORY: qwerty_persistence_mechanism__naturalization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence_mechanism__naturalization_reading, []).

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
 *   constraint_id: qwerty_persistence_mechanism__naturalization_reading
 *   human_readable: QWERTY Keyboard Standard Persistence
 *   domain: economic_history/technology_studies
 *
 * SUMMARY:
 *   The QWERTY arrangement is the de facto character layout of Latin-script
 *   keyboards. This story is the naturalization reading of the
 *   qwerty_persistence_mechanism kernel: the layout became standard through
 *   ordinary competition among typewriter makers and typists, and it persists
 *   because it is adequate, because touch-typing skill is a real investment,
 *   and because a shared arrangement delivers interoperability that no
 *   participant could capture alone. On this reading no seat systematically
 *   captures a rent, though many participate in the standard's ordinary
 *   benefits, and there is no victim class that pays for it; the Dvorak
 *   layout's supposed superiority rests on contested trials and
 *   counterfactual assumptions. The sibling readings are different
 *   constraints, not different angles on this one: lock_in_reading treats
 *   persistence as path-dependent coordination failure despite inferiority,
 *   and beneficiary_extraction_reading treats it as incumbent maintenance.
 *   They are linked in network.affects_constraints. The interval is a
 *   normalized 0-40 index over the postwar period to the contemporary
 *   empirical reassessment; measurement points are evenly spaced and every
 *   tracked metric is authored on the shared grid. The claim is rope; the
 *   metrics are authored independently and describe a low-extraction,
 *   low-suppression standard with real but bounded switching friction.
 *
 * KEY AGENTS:
 *   - touch_typists: primary beneficiary (moderate/constrained) - capture interoperability and trained-skill compatibility
 *   - keyboard_manufacturers: beneficiary (organized/constrained) - gain from a large common market and predictable tooling
 *   - typing_instruction_providers: beneficiary (moderate/constrained) - supply instruction built around the standard
 *   - platform_software_vendors: beneficiary and default-setter (institutional/arbitrage) - shape uptake through defaults without blocking alternatives
 *   - alternative_layout_users: cost-bearer (powerless/constrained) - choose a minority arrangement and absorb conversion costs
 *   - keyboard_standards_committees: agenda setter (institutional/constrained) - codify the inherited arrangement
 *   - repetitive_strain_sufferers: excluded (powerless/constrained) - affected by ergonomics but absent from the process
 *   - empirical_economists: analytical observer (analytical/analytical) - dispute the explanation of persistence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence_mechanism__naturalization_reading, 0.12).
domain_priors:suppression_score(qwerty_persistence_mechanism__naturalization_reading, 0.08).
domain_priors:theater_ratio(qwerty_persistence_mechanism__naturalization_reading, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__naturalization_reading, extractiveness, 0.12).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__naturalization_reading, suppression_requirement, 0.08).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__naturalization_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__naturalization_reading, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence_mechanism__naturalization_reading, rope).
narrative_ontology:human_readable(qwerty_persistence_mechanism__naturalization_reading, "QWERTY Keyboard Standard Persistence").
narrative_ontology:topic_domain(qwerty_persistence_mechanism__naturalization_reading, "economic_history/technology_studies").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence_mechanism__naturalization_reading, '286546eb-e12a-4107-978c-03ea0185ab46').
narrative_ontology:cs_kernel_codification('286546eb-e12a-4107-978c-03ea0185ab46', implicit).
narrative_ontology:cs_authority_grounding('286546eb-e12a-4107-978c-03ea0185ab46', practice).
narrative_ontology:cs_reading_relation('286546eb-e12a-4107-978c-03ea0185ab46', qwerty_persistence_mechanism__lock_in_reading, forecloses).
narrative_ontology:cs_reading_relation('286546eb-e12a-4107-978c-03ea0185ab46', qwerty_persistence_mechanism__beneficiary_extraction_reading, influences).
narrative_ontology:cs_axiom('286546eb-e12a-4107-978c-03ea0185ab46', foundational, switching_costs_are_genuine_skill_investment).
narrative_ontology:cs_axiom_status(switching_costs_are_genuine_skill_investment, holdable).
narrative_ontology:cs_axiom_grounding('286546eb-e12a-4107-978c-03ea0185ab46', switching_costs_are_genuine_skill_investment, empirically_contingent).
narrative_ontology:cs_axiom('286546eb-e12a-4107-978c-03ea0185ab46', foundational, no_systematic_extraction_from_qwerty_persistence).
narrative_ontology:cs_axiom_status(no_systematic_extraction_from_qwerty_persistence, holdable).
narrative_ontology:cs_axiom_grounding('286546eb-e12a-4107-978c-03ea0185ab46', no_systematic_extraction_from_qwerty_persistence, empirically_contingent).
narrative_ontology:cs_axiom('286546eb-e12a-4107-978c-03ea0185ab46', secondary, dvorak_advantage_is_empirically_contested).
narrative_ontology:cs_axiom_status(dvorak_advantage_is_empirically_contested, holdable).
narrative_ontology:cs_axiom_grounding('286546eb-e12a-4107-978c-03ea0185ab46', dvorak_advantage_is_empirically_contested, empirically_contingent).
narrative_ontology:cs_reference_frame('286546eb-e12a-4107-978c-03ea0185ab46', competitive_selection_equilibrium).
narrative_ontology:cs_drift_state('286546eb-e12a-4107-978c-03ea0185ab46', contemporary_empirical_literature, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('286546eb-e12a-4107-978c-03ea0185ab46', '').
narrative_ontology:cs_kernel_id(qwerty_persistence_mechanism__naturalization_reading, qwerty_persistence_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__naturalization_reading, touch_typists).
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__naturalization_reading, keyboard_manufacturers).
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__naturalization_reading, typing_instruction_providers).
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__naturalization_reading, platform_software_vendors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__naturalization_reading, alternative_layout_users).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Type on the standard arrangement every day. Their trained motor patterns work on nearly every keyboard, and employers, schools, and software assume the same positions. Relearning another layout means a period of slower, error-prone work, so they stay with the arrangement they know even when they are curious about alternatives.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, touch_typists, beneficiary,
    moderate, biographical, constrained, global).

% Build key caps, switches, and assembly lines around the standard arrangement. A large common market makes tooling predictable, and alternative layouts sell in small volumes. They could produce other arrangements, but they treat the standard as the commercially safe default.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, keyboard_manufacturers, beneficiary,
    organized, generational, constrained, global).

% Teach and certify typing on the standard arrangement. Curricula, drills, and tests are written around the existing key positions; a change would invalidate materials and require retraining instructors. They have a stake in continuity even though their service is ordinary instruction.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, typing_instruction_providers, beneficiary,
    moderate, biographical, constrained, national).

% Ship the operating-system and application defaults most users meet. Offering an alternative layout costs almost nothing technically, but the default shapes what people learn. Their influence comes from setting defaults more than from blocking alternatives.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, platform_software_vendors, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_mechanism__naturalization_reading, platform_software_vendors, agenda_setter).

% Use a minority arrangement and carry the conversion costs: remapping software, custom key caps, slower performance while relearning, and awkwardness on shared machines. Nothing bars the choice, but the installed base makes it expensive. Their experience is where the arrangement's costs land most visibly.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, alternative_layout_users, payer,
    powerless, biographical, constrained, global).

% Maintain the physical and encoding standards that products and software reference. They inherit the arrangement rather than invent it. They could specify alternatives, but adoption is driven by typists' installed skill and the market, so their authority is to codify rather than to direct.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, keyboard_standards_committees, agenda_setter,
    institutional, generational, constrained, global).

% Experience pain or injury from prolonged typing. They have an interest in ergonomic layouts and work practices, but they are not seated in the standards or platform-default process; their case enters mainly through medical and ergonomic research.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, repetitive_strain_sufferers, excluded,
    powerless, biographical, constrained, global).

% Study whether the standard's persistence reflects efficient selection, path dependence, or incumbent capture. They reanalyze old productivity trials, model counterfactual switching, and disagree with one another. They neither collect from nor pay for the arrangement.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__naturalization_reading, empirical_economists, observer,
    analytical, biographical, analytical, global).

narrative_ontology:fixing_cost_class(qwerty_persistence_mechanism__naturalization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared character arrangement so that typists, instructors, employers, and equipment makers can interoperate without relearning positions for each device; the layout is an information standard whose value is common knowledge of where the keys are.
% TRANSFER_FUNCTION: Moves trained motor skill and interoperability across users, employers, and equipment generations. Under this reading it does not move a rent to a concentrated class: manufacturers earn competitive returns, trainers sell instruction, and users capture the coordination benefit.
% ABSENT_VOICES: People with repetitive-strain injuries and would-be alternative-layout users are not seated where defaults and standards are maintained. They would press for ergonomic arrangements; the defenders answer that alternatives remain available and that superior-layout evidence is weak.
% DISAPPEARANCE_RATIONALE: Trained motor patterns, manufacturing tooling, instruction curricula, and software defaults are all organized around the arrangement. If it vanished overnight, typists would lose fluency, manufacturers would retool, and training would be rewritten; the coordination problem would be solved again, but the world would visibly rearrange.
% FOUNDING_PROBLEM: Mechanical typewriters jammed when adjacent typebars collided. A key arrangement that separated common letter pairs improved throughput and then became the learned standard for touch typing.
% FOUNDING_PROBLEM_CORROBORATION: Typewriter historians attest the mechanical-jam origin from outside the standard's beneficiaries. Whether the problem is dead or superseded is disputed: naturalization researchers (econometric reanalyses associated with Liebowitz and Margolis) argue the layout proved adequate and alternatives lost on merit, while path-dependence researchers (David and successors) argue the original problem is dead and persistence is lock-in. Independent typing studies attest that the Dvorak advantage is not clearly established.
narrative_ontology:disappearance_verdict(qwerty_persistence_mechanism__naturalization_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence_mechanism__naturalization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence_mechanism__naturalization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence_mechanism__naturalization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence_mechanism__naturalization_reading, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence_mechanism__naturalization_reading_tests).
:- end_tests(qwerty_persistence_mechanism__naturalization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is rope because a keyboard layout is a pure information standard: it solves a coordination problem (where is each character?) and its persistence is overdetermined by interoperability and learned skill. The metrics are authored from this reading's view of the arrangement, not tuned to produce that type. Extractiveness is 0.12: manufacturers and trainers earn competitive returns, but no seat is shown to capture a rent from trapped users. Suppression is 0.08: alternative layouts are legal, sold, and supported by remapping; the constraint operates through ordinary network effects, not coercion. Accessibility collapse is 0.30: alternatives are reachable at a cost, and mobile soft keyboards show that layout can change when the hardware context changes. Resistance is 0.25: alternative-layout advocates and ergonomic researchers push back, but the pushback is a minority position with contested evidence. Theater is 0.18: some standardization and ergonomic marketing is performative, but the coordination function is real. The measurement series on the shared grid show extraction near-flat with a mild decline and a small end uptick, and theater rising mildly as the standard's original mechanical rationale recedes. suppression_requirement is not tracked because this reading describes no enforcement-capacity change. fixing_cost is prohibitive because converting the installed base would strand trained skill and tooling, even though this reading denies that the arrangement extracts rents.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats the arrangement is a seamless standard: typists type, manufacturers produce, trainers teach. From the alternative-layout seat the same arrangement is a friction field: conversion costs, remapping, slower performance. From the standards committee the arrangement is inherited codification with little directive power. The engine computes per-seat classifications from the power and exit data; the fact that the alternative-layout seat is powerless while the platform seat is institutional is the structural asymmetry, not an authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   No victim group is declared, so the derivation should place the named beneficiaries toward the low-d end and leave the voluntary cost-bearer near the middle. Alternative-layout users are not targets of extraction: they chose a minority layout and bear ordinary conversion costs. This is why no directionality overrides are authored; a power-atom override would be too coarse to distinguish the several moderate-power agents, and the structural declarations already carry the real asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The original mechanical rationale (typebar jams) is gone, which could look like mandatrophy. But the R5 interview is contested rather than dead: this reading holds that the arrangement acquired a live coordination function, while the lock-in reading holds that persistence is inertial. The classification prevents mislabeling coordination as extraction by requiring a named victim and active enforcement for the extraction side; here neither is present. It also prevents the opposite error of calling the arrangement a pure rope if the lock-in evidence were stronger: the omega variables record that the kernel is not settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the qwerty_persistence_mechanism kernel is correct: naturalization (adequate standard, fair competition), lock-in (path-dependent coordination failure), or beneficiary extraction (incumbent maintenance)?',
    'Comparative historical analysis of the typewriter and keyboard market with matched productivity data, archival evidence of manufacturer conduct, and measurement of switching costs; assessed against the sibling readings.',
    'If lock-in or extraction is correct, extractiveness rises and a victim class appears; if this reading is correct, extractiveness stays near ordinary coordination cost and no victim class exists.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, empirical, 'This story is the naturalization reading; the kernel''s other readings would change the extraction and beneficiary structure.').

omega_variable(
    dvorak_advantage_magnitude,
    'Does the Dvorak layout deliver a real speed or error advantage under matched training and conditions?',
    'Randomized longitudinal training studies with equal practice hours and objective speed and error measures; meta-analysis of the wartime and postwar speed trials that the lock-in literature relies on.',
    'A large verified advantage would strengthen the lock-in and extraction readings; a null or small advantage supports this reading''s claim that alternatives lapsed on merit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dvorak_advantage_magnitude, empirical, 'Whether the Dvorak advantage is real, and how large.').

omega_variable(
    switching_cost_composition,
    'Are switching costs mainly genuine retraining investment or artificial incompatibility maintained by manufacturers?',
    'Decomposition of conversion costs into human-capital relearning, hardware tooling, and software remapping; comparison with other standard transitions that succeeded or failed.',
    'If human capital dominates, the naturalization account holds; if artificial incompatibility dominates, the extraction reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(switching_cost_composition, empirical, 'What the switching costs are made of.').

omega_variable(
    adequacy_benchmark,
    'What benchmark decides whether QWERTY is adequate: current typist performance, achievable performance under an alternative, or the alternatives available when the standard was set?',
    'Pre-register a welfare benchmark (average speed, error rate, injury incidence, distributional access) and evaluate layouts against it.',
    'A demanding benchmark makes the naturalization reading look like satisficing under path dependence; a modest benchmark makes it look efficient.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adequacy_benchmark, conceptual, 'The normative benchmark hidden in the word adequate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence_mechanism__naturalization_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t0, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(qwer_tr_t8, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 8, 0.12).
narrative_ontology:measurement(qwer_tr_t16, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 16, 0.14).
narrative_ontology:measurement(qwer_tr_t24, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 24, 0.16).
narrative_ontology:measurement(qwer_tr_t32, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 32, 0.17).
narrative_ontology:measurement(qwer_tr_t40, qwerty_persistence_mechanism__naturalization_reading, theater_ratio, 40, 0.18).

% Extraction over time
narrative_ontology:measurement(qwer_be_t0, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(qwer_be_t8, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 8, 0.13).
narrative_ontology:measurement(qwer_be_t16, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 16, 0.12).
narrative_ontology:measurement(qwer_be_t24, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 24, 0.11).
narrative_ontology:measurement(qwer_be_t32, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 32, 0.11).
narrative_ontology:measurement(qwer_be_t40, qwerty_persistence_mechanism__naturalization_reading, base_extractiveness, 40, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(qwerty_persistence_mechanism__naturalization_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence_mechanism__naturalization_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__naturalization_reading, qwerty_persistence_mechanism__lock_in_reading).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__naturalization_reading, qwerty_persistence_mechanism__beneficiary_extraction_reading).

% DUAL FORMULATION NOTE:
% The qwerty_persistence_mechanism kernel is decomposed into three readings: lock_in_reading, beneficiary_extraction_reading, and this naturalization_reading. They share the same historical referent but author different extractiveness and beneficiary structure; each is a separate constraint story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
