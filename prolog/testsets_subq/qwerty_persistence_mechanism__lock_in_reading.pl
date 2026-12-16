% ============================================================================
% CONSTRAINT STORY: qwerty_persistence_mechanism__lock_in_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence_mechanism__lock_in_reading, []).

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
    narrative_ontology:coordination_type/2,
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
 *   constraint_id: qwerty_persistence_mechanism__lock_in_reading
 *   human_readable: QWERTY Keyboard Layout Lock-In
 *   domain: economic_history/technology_studies/path_dependence
 *
 * SUMMARY:
 *   QWERTY is the canonical path-dependence case: a key arrangement devised
 *   for mechanical typewriters persists long after the mechanical constraint
 *   disappeared, while rival layouts remain marginal. This story is the
 *   lock_in_reading of the qwerty_persistence_mechanism kernel. It treats
 *   persistence as a coordination failure: individual switching is
 *   unrewarding because the standard's value is the installed base, so the
 *   collective cost of the inferior layout persists without any concentrated
 *   seat capturing it. The interval 0-150 is read as years since the layout's
 *   initial commercial adoption. The claimed type is piton because the
 *   original mandate is dead, administration continues by inertia, and no
 *   seat profits enough to maintain the arrangement while no seat bears
 *   enough cost to fix it; the metrics are authored independently from that
 *   claim.
 *
 * KEY AGENTS:
 *   - keyboard_layout_administrators: agenda setter (institutional/constrained) â administers the standard without capturing its social cost
 *   - hardware_and_software_vendors: compatibility beneficiary (organized/mobile) â avoids retooling, does not collect the inefficiency
 *   - touch_typists: primary payer (moderate/constrained) â bear retraining and ergonomic costs
 *   - alternative_layout_developers: secondary payer (moderate/constrained) â face network disadvantage
 *   - training_and_certification_institutions: secondary agenda setter (organized/constrained) â reproduce the standard through curricula and hiring
 *   - ergonomic_research_community: analytical observer (analytical/analytical) â measures costs without authority
 *   - disabled_and_ergonomic_typists: excluded voice (powerless/constrained) â carry consequences without a seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence_mechanism__lock_in_reading, 0.28).
domain_priors:suppression_score(qwerty_persistence_mechanism__lock_in_reading, 0.22).
domain_priors:theater_ratio(qwerty_persistence_mechanism__lock_in_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__lock_in_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__lock_in_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__lock_in_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(qwerty_persistence_mechanism__lock_in_reading, resistance, 0.34).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence_mechanism__lock_in_reading, piton).
narrative_ontology:human_readable(qwerty_persistence_mechanism__lock_in_reading, "QWERTY Keyboard Layout Lock-In").
narrative_ontology:topic_domain(qwerty_persistence_mechanism__lock_in_reading, "economic_history/technology_studies/path_dependence").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence_mechanism__lock_in_reading, '72de3dfa-6807-41f0-bad1-4ae49f742200').
narrative_ontology:cs_kernel_codification('72de3dfa-6807-41f0-bad1-4ae49f742200', formalized).
narrative_ontology:cs_authority_grounding('72de3dfa-6807-41f0-bad1-4ae49f742200', distributed).
narrative_ontology:cs_reading_relation('72de3dfa-6807-41f0-bad1-4ae49f742200', qwerty_persistence_mechanism__naturalization_reading, forecloses).
narrative_ontology:cs_reading_relation('72de3dfa-6807-41f0-bad1-4ae49f742200', qwerty_persistence_mechanism__beneficiary_extraction_reading, influences).
narrative_ontology:cs_axiom('72de3dfa-6807-41f0-bad1-4ae49f742200', foundational, coordination_lock_in_without_concentrated_capture).
narrative_ontology:cs_axiom_status(coordination_lock_in_without_concentrated_capture, holdable).
narrative_ontology:cs_axiom_grounding('72de3dfa-6807-41f0-bad1-4ae49f742200', coordination_lock_in_without_concentrated_capture, empirically_contingent).
narrative_ontology:cs_axiom('72de3dfa-6807-41f0-bad1-4ae49f742200', foundational, collective_switching_cost_exceeds_private_switching_benefit).
narrative_ontology:cs_axiom_status(collective_switching_cost_exceeds_private_switching_benefit, holdable).
narrative_ontology:cs_axiom_grounding('72de3dfa-6807-41f0-bad1-4ae49f742200', collective_switching_cost_exceeds_private_switching_benefit, instrumental).
narrative_ontology:cs_reference_frame('72de3dfa-6807-41f0-bad1-4ae49f742200', qwerty_as_mechanical_efficiency_optimum).
narrative_ontology:cs_drift_state('72de3dfa-6807-41f0-bad1-4ae49f742200', contemporary_path_dependence_analysis, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('72de3dfa-6807-41f0-bad1-4ae49f742200', '').
narrative_ontology:cs_kernel_id(qwerty_persistence_mechanism__lock_in_reading, qwerty_persistence_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence_mechanism__lock_in_reading, hardware_and_software_vendors).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__lock_in_reading, touch_typists).
narrative_ontology:constraint_victim(qwerty_persistence_mechanism__lock_in_reading, alternative_layout_developers).
narrative_ontology:constraint_vindicates(qwerty_persistence_mechanism__lock_in_reading, path_dependence_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the published key mappings and compatibility profiles that hardware and operating systems implement. It has the formal ability to revise the standard but does not control the installed base of keyboards, typing curricula, or user habit; changing the mapping would impose coordination costs on everyone else. It receives no share of the social cost it administers.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, keyboard_layout_administrators, agenda_setter,
    institutional, generational, constrained, global).

% Builds keycaps, switches, operating-system defaults, and input methods around the existing mapping. Stability lets it avoid retooling and preserves compatibility with what users already know; it does not collect the inefficiency borne by typists, and its position would not improve by switching unless the rest of the ecosystem moved first.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, hardware_and_software_vendors, beneficiary,
    organized, biographical, mobile, global).

% Invest years of practice in the existing key positions and then carry the ergonomic and speed costs of using them. They gain compatibility with nearly every machine and training program, but switching individually would require retraining while losing access to the shared standard. Their exit is constrained rather than blocked by force.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, touch_typists, payer,
    moderate, biographical, constrained, global).

% Design and promote rival mappings that may reduce finger travel or error rates. They can use their layouts privately, but the value of a layout rises with the number of other users, so they face a network disadvantage that no single adopter can overcome. They bear development and advocacy costs without controlling procurement or standards.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, alternative_layout_developers, payer,
    moderate, biographical, constrained, global).

% Teach and certify typing on the existing layout, and employers screen for it. They reproduce the standard through curricula, tests, and hiring expectations; changing would require rewriting materials and retraining instructors, while the current arrangement costs them little.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, training_and_certification_institutions, agenda_setter,
    organized, generational, constrained, national).

% Measures typing speed, error rates, and musculoskeletal outcomes across layouts. It has no authority over standards or procurement; its findings enter the public dispute as evidence that the existing arrangement may impose avoidable costs.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, ergonomic_research_community, observer,
    analytical, biographical, analytical, global).

% Live with the practical consequences of a layout not designed around their needs. They would have reason to contest the standard's adequacy but are not seated in the standards bodies, procurement decisions, or training systems that reproduce it; their exit options are especially constrained.
narrative_ontology:constraint_stakeholder(qwerty_persistence_mechanism__lock_in_reading, disabled_and_ergonomic_typists, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence_mechanism__lock_in_reading, diffuse).
narrative_ontology:fixing_cost_class(qwerty_persistence_mechanism__lock_in_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the genuine collective-action problem of agreeing on one key-to-character mapping so that hardware, software, training, and touch typing interoperate.
% TRANSFER_FUNCTION: Moves compatibility and training investment across generations: the installed base supplies a shared convention, newcomers supply retraining and adaptation, and the resulting frictions are borne diffusely rather than transferred to a capturing seat.
% ABSENT_VOICES: Ergonomic and disabled typists, and alternative-layout communities, would contest the adequacy of the standard but are not seated in the standards and procurement decisions that reproduce it.
% DISAPPEARANCE_RATIONALE: If QWERTY vanished overnight, keyboard hardware, operating-system defaults, typing curricula, and muscle-memory investments would all have to be re-coordinated; the typing function would persist, but the arrangement around it would reorganize.
% FOUNDING_PROBLEM: Nineteenth-century mechanical typewriter design needed a key arrangement that reduced typebar collisions and improved mechanical reliability.
% FOUNDING_PROBLEM_CORROBORATION: Historians of technology and typewriter mechanics attest the typebar-collision problem; ergonomics researchers and alternative-layout communities attest that the original mechanical problem no longer constrains electronic keyboards. No party outside the standard's beneficiaries attests that the current arrangement is required by a live mechanical problem.
narrative_ontology:disappearance_verdict(qwerty_persistence_mechanism__lock_in_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence_mechanism__lock_in_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence_mechanism__lock_in_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence_mechanism__lock_in_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence_mechanism__lock_in_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence_mechanism__lock_in_reading_tests).
:- end_tests(qwerty_persistence_mechanism__lock_in_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.28) because the layout imposes diffuse friction rather than a transfer to a capturer; the cost is real but not concentrated. Suppression is low (0.22): there is no coercion, only network effects and retraining costs. Theater is moderate (0.42) because efficiency justifications and training rituals include a performative component that outlasts the mechanical rationale. Accessibility collapse is 0.58: alternatives exist and are usable, but coordinated switching is costly. Resistance is 0.34 from alternative-layout communities and ergonomic researchers. The temporal series runs on one shared grid for both tracked metrics, rising as the installed base and the institutional reproduction of the standard grow.
 *
 * PERSPECTIVAL GAP:
 *   From the administrator and vendor seats, QWERTY looks like stable infrastructure that avoids costly coordination. From the typist and alternative-developer seats, the same arrangement looks like a trap: each would gain from a coordinated switch but cannot profitably switch alone. The engine computes per-seat classifications from power and exit declarations; the authored prose does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   hardware_and_software_vendors are declared beneficiaries and sit near the beneficiary end because they receive compatibility without bearing the layout's inefficiency. touch_typists and alternative_layout_developers are declared victims and sit toward the target end because they bear costs with constrained exit. No directionality override is needed: the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate that produced QWERTY - avoiding typebar collisions - is dead, yet the arrangement persists. The R5 mismatch (dead founding problem with world_rearranges) is the zombie-standard signature, but it does not by itself imply capture. The story is not a snare: no seat captures the social cost, and gain_flow is affirmatively diffuse. It is not a rope: participants do not receive a net coordination benefit that justifies the collective cost. It is a piton: administrators could change it, but the cost to fix is prohibitive relative to what any one seat bears, so inertia and theatrical efficiency justification sustain it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_lock_in,
    'This story instantiates only the lock_in_reading of kernel qwerty_persistence_mechanism; what would the sibling readings change structurally?',
    'Compare the three constraint stories in the family: naturalization_reading tests adequacy and fair selection; beneficiary_extraction_reading traces active maintenance by manufacturers and incumbents; lock_in_reading tests coordination-failure persistence.',
    'If the naturalization reading is correct, the social-cost claim shrinks toward zero; if the extraction reading is correct, gain_flow should name a capturing seat rather than be diffuse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_lock_in, conceptual, 'Kernel-reading provenance: one reading of qwerty_persistence_mechanism; sibling readings are not folded into this constraint.').

omega_variable(
    technical_inferiority_of_qwerty,
    'Is QWERTY technically inferior to alternative layouts in typing speed, error rate, or ergonomics?',
    'Controlled studies with training controls, field data, and meta-analysis across layouts.',
    'If no inferiority is established, the lock-in reading loses its ''despite inferiority'' premise and converges toward the naturalization reading; if inferiority is established, the coordination-failure cost is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(technical_inferiority_of_qwerty, empirical, 'Whether the technical-inferiority premise holds.').

omega_variable(
    concentrated_capture_absence,
    'Does any seat capture the gains from QWERTY''s persistence, or are the costs diffuse?',
    'Trace rents through hardware vendors, training institutions, employers, and standards bodies; if a seat captures, name it in gain_flow.',
    'Capture would shift classification toward snare or tangled_rope; diffuse cost supports the piton reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(concentrated_capture_absence, empirical, 'Whether persistence is captured or diffuse.').

omega_variable(
    switching_cost_resolvability,
    'Are switching costs a genuine collective-action barrier or a solvable coordination problem?',
    'Natural experiments of organizations or regions switching layouts, measuring retraining and interoperability costs.',
    'If switching costs are low, fixing_cost would be cheap and the constraint could be transient neglect rather than a piton; if high, fixing_cost is prohibitive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(switching_cost_resolvability, empirical, 'Whether lock-in is a real barrier or an avoidable coordination failure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence_mechanism__lock_in_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t0, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(qwer_tr_t25, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 25, 0.16).
narrative_ontology:measurement(qwer_tr_t50, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 50, 0.21).
narrative_ontology:measurement(qwer_tr_t75, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 75, 0.27).
narrative_ontology:measurement(qwer_tr_t100, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 100, 0.33).
narrative_ontology:measurement(qwer_tr_t125, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 125, 0.38).
narrative_ontology:measurement(qwer_tr_t150, qwerty_persistence_mechanism__lock_in_reading, theater_ratio, 150, 0.42).

% Extraction over time
narrative_ontology:measurement(qwer_be_t0, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(qwer_be_t25, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 25, 0.09).
narrative_ontology:measurement(qwer_be_t50, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 50, 0.14).
narrative_ontology:measurement(qwer_be_t75, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 75, 0.19).
narrative_ontology:measurement(qwer_be_t100, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 100, 0.23).
narrative_ontology:measurement(qwer_be_t125, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 125, 0.26).
narrative_ontology:measurement(qwer_be_t150, qwerty_persistence_mechanism__lock_in_reading, base_extractiveness, 150, 0.28).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(qwerty_persistence_mechanism__lock_in_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence_mechanism__lock_in_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__lock_in_reading, qwerty_persistence_mechanism__naturalization_reading).
narrative_ontology:affects_constraint(qwerty_persistence_mechanism__lock_in_reading, qwerty_persistence_mechanism__beneficiary_extraction_reading).

% DUAL FORMULATION NOTE:
% This story is the lock_in_reading in the QWERTY constraint family. It is linked to naturalization_reading, which disputes inferiority, and beneficiary_extraction_reading, which locates persistence in incumbent capture. The readings share a kernel but differ in epsilon and beneficiary structure; they are not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
