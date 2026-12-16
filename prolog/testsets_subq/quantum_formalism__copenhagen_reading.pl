% ============================================================================
% CONSTRAINT STORY: quantum_formalism__copenhagen_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quantum_formalism__copenhagen_reading, []).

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
 *   constraint_id: quantum_formalism__copenhagen_reading
 *   human_readable: Copenhagen Reading of the Quantum Formalism: Primitive Measurement as Epistemic Boundary
 *   domain: philosophy/physics/quantum_foundations
 *
 * SUMMARY:
 *   The Copenhagen reading holds that measurement is a primitive,
 *   irreversible process at which the quantum state gives way to a definite
 *   outcome, and that this boundary is an absolute epistemic limit: the
 *   observer and the classical apparatus cannot be eliminated from the
 *   description. The constraint is the institutional and conceptual regime
 *   that maintains this reading as the default account of quantum mechanics.
 *   Its coordination function is real: it supplies the operational language
 *   in which state preparation, evolution, and outcome are stated and checked
 *   against laboratory records. Its extraction is also real: the unresolved
 *   status of the measurement problem is deferred onto students and
 *   foundations researchers, and the reading's authority is reproduced
 *   through curricula, textbooks, and refereeing. The authored metrics
 *   describe this operation, not the truth of the interpretation.
 *
 * KEY AGENTS:
 *   - copenhagen_interpretive_school: agenda setter and primary beneficiary (institutional / identity_locked) - administers the reading through textbooks, curricula, and refereeing
 *   - experimental_physics_community: beneficiary (organized / mobile) - uses the operational language without bearing its interpretive cost
 *   - quantum_foundations_researchers: payer (moderate / constrained) - work on what the postulate leaves unexplained
 *   - physics_graduate_students: payer (powerless / constrained) - must use the postulate and are not asked to justify it
 *   - quantum_information_theorists: analytical observer (organized / analytical) - reformulate measurement information-theoretically
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quantum_formalism__copenhagen_reading, 0.45).
domain_priors:suppression_score(quantum_formalism__copenhagen_reading, 0.45).
domain_priors:theater_ratio(quantum_formalism__copenhagen_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quantum_formalism__copenhagen_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(quantum_formalism__copenhagen_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(quantum_formalism__copenhagen_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quantum_formalism__copenhagen_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(quantum_formalism__copenhagen_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quantum_formalism__copenhagen_reading, tangled_rope).
narrative_ontology:human_readable(quantum_formalism__copenhagen_reading, "Copenhagen Reading of the Quantum Formalism: Primitive Measurement as Epistemic Boundary").
narrative_ontology:topic_domain(quantum_formalism__copenhagen_reading, "philosophy/physics/quantum_foundations").

domain_priors:requires_active_enforcement(quantum_formalism__copenhagen_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quantum_formalism__copenhagen_reading, '0a2fd964-bf6b-4dca-9e07-e16acb4ac659').
narrative_ontology:cs_kernel_codification('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', formalized).
narrative_ontology:cs_authority_grounding('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', lineage).
narrative_ontology:cs_interpretation_layer_present('0a2fd964-bf6b-4dca-9e07-e16acb4ac659').
narrative_ontology:cs_reading_relation('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', quantum_formalism__many_worlds_reading, forecloses).
narrative_ontology:cs_reading_relation('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', quantum_formalism__pilot_wave_reading, coexists_with).
narrative_ontology:cs_axiom('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', foundational, measurement_is_a_primitive_irreversible_process).
narrative_ontology:cs_axiom_status(measurement_is_a_primitive_irreversible_process, holdable).
narrative_ontology:cs_axiom_grounding('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', measurement_is_a_primitive_irreversible_process, conventional).
narrative_ontology:cs_axiom('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', secondary, irreducible_indeterminism_at_measurement).
narrative_ontology:cs_axiom_status(irreducible_indeterminism_at_measurement, holdable).
narrative_ontology:cs_axiom_grounding('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', irreducible_indeterminism_at_measurement, empirically_contingent).
narrative_ontology:cs_reference_frame('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', complementarity_with_primitive_measurement).
narrative_ontology:cs_drift_state('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', post_decoherence_quantum_information_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('0a2fd964-bf6b-4dca-9e07-e16acb4ac659', '').
narrative_ontology:cs_kernel_id(quantum_formalism__copenhagen_reading, quantum_formalism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quantum_formalism__copenhagen_reading, copenhagen_interpretive_school).
narrative_ontology:constraint_beneficiary(quantum_formalism__copenhagen_reading, experimental_physics_community).
narrative_ontology:constraint_victim(quantum_formalism__copenhagen_reading, quantum_foundations_researchers).
narrative_ontology:constraint_victim(quantum_formalism__copenhagen_reading, physics_graduate_students).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Transmits and administers the reading: writes the textbooks, sets the qualifying examinations, referees the journals, and staffs the departments where the measurement postulate is taught as the formalism's basic rule. Collects the authority that comes with being the default account, and the curriculum control that goes with it. Its members' standing as physicists is bound up with the reading, so exit would mean ceasing to be the kind of physicist they are.
narrative_ontology:constraint_stakeholder(quantum_formalism__copenhagen_reading, copenhagen_interpretive_school, agenda_setter,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(quantum_formalism__copenhagen_reading, copenhagen_interpretive_school, beneficiary).

% Uses the reading's operational language to state what was prepared, what was measured, and what was recorded. Gets a shared vocabulary for results without having to settle what a measurement is. Can adopt another interpretive account without changing a single prediction, so its commitment to this reading is practical rather than constitutive.
narrative_ontology:constraint_stakeholder(quantum_formalism__copenhagen_reading, experimental_physics_community, beneficiary,
    organized, biographical, mobile, global).

% Work on what the postulate leaves unexplained: the status of the cut, the reality of the wavefunction, the consistency of collapse. Publish in a subfield smaller and less funded than mainstream quantum science, often reviewed by people who regard the question as settled. Exit would mean leaving the field; most stay and work at the margin.
narrative_ontology:constraint_stakeholder(quantum_formalism__copenhagen_reading, quantum_foundations_researchers, payer,
    moderate, biographical, constrained, global).

% Learn the formalism and the postulate together, through problem sets and qualifying examinations that reward computation and do not ask what a measurement is. Bear the unresolved posit directly: they are expected to use it and not to press it. Have little standing to challenge the curriculum and few visible alternatives inside their own department.
narrative_ontology:constraint_stakeholder(quantum_formalism__copenhagen_reading, physics_graduate_students, payer,
    powerless, biographical, constrained, national).

% Reformulate measurement in information-theoretic terms, treating outcomes as classical records and the Born rule as a probability rule over them. Observe the reading from a neighboring program that neither requires a conscious observer nor accepts the cut as primitive. Their analyses are one of the places where the reading's claims are actually tested.
narrative_ontology:constraint_stakeholder(quantum_formalism__copenhagen_reading, quantum_information_theorists, observer,
    organized, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quantum_formalism__copenhagen_reading, copenhagen_interpretive_school).
narrative_ontology:fixing_cost_class(quantum_formalism__copenhagen_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared operational language in which a quantum state can be prepared, evolved, and measured, and in which an outcome can be recorded and compared across laboratories. It lets a community agree on what counts as a result without first agreeing on what a measurement is.
% TRANSFER_FUNCTION: Moves interpretive debt: the measurement postulate is accepted as primitive, so the burden of making sense of it shifts from the practicing community onto students and foundations researchers, while the operational benefit accrues to everyone who computes with the formalism.
% ABSENT_VOICES: Those who would object to the postulate as primitive are largely not in the room where curricula, textbooks, and hiring decisions are made: students are examined on the postulate rather than on its justification, and foundations researchers sit in smaller, less-funded subfields. Their objection would be that the reading has renamed the measurement problem rather than dissolved it.
% DISAPPEARANCE_RATIONALE: The mathematical predictions would not change, but the shared account of what a result is would have to be rebuilt: textbooks, qualifying examinations, and the everyday laboratory language of 'measurement' all presuppose the reading. Another account would have to fill the pedagogical role, and no other account currently has comparable operational consensus.
% FOUNDING_PROBLEM: How to use a formalism whose evolution is deterministic and continuous while its predictions are probabilistic and its state changes at measurement, without possessing a theory of measurement.
% FOUNDING_PROBLEM_CORROBORATION: The Copenhagen school attests that the problem is dissolved once the classical conditions of description are recognized. Outside the benefiting parties, the foundations literature (Bell's theorem, decoherence, the Everettian and Bohmian programs) attests that the measurement problem remains open; textbook prefaces commonly acknowledge it as unresolved while the body of the text proceeds as if it were settled.
narrative_ontology:disappearance_verdict(quantum_formalism__copenhagen_reading, world_rearranges).
narrative_ontology:founding_problem_status(quantum_formalism__copenhagen_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quantum_formalism__copenhagen_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quantum_formalism__copenhagen_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quantum_formalism__copenhagen_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quantum_formalism__copenhagen_reading_tests).
:- end_tests(quantum_formalism__copenhagen_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metric profile is that of a genuinely hybrid arrangement: extractiveness 0.45 at the end of the interval, suppression 0.45, theater 0.40, with alternatives still visible (accessibility_collapse 0.45) and active dissent (resistance 0.55). The temporal series run on one shared grid of six points across a century. Extractiveness and suppression rise to a mid-century maximum as the reading became orthodoxy, then decline as decoherence, quantum information, and the renewed visibility of rival accounts eroded its monopoly; theater rises monotonically as the doctrine's live philosophical content was replaced by textbook repetition of the postulate. Every metric is authored at every grid point. The receipt of the arrangement's authority lands with the interpretive school, which both administers the reading and collects the standing that comes from its default status.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setting seat the reading is a well-grounded epistemology: it respects the classical conditions of description and keeps physics predictive. From the payer seats the same structure is a prohibition: the question is declared closed by definition, and those who reopen it carry a career cost. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive school is the agenda setter and also collects the authority, so its directionality sits near the beneficiary end despite its administrative role. The experimental community collects the operational benefit without running the arrangement. Foundations researchers and students bear the costs - bracketed inquiry and a postulate they must use but cannot justify - and their constrained, low-power positions place them nearest the target end. Quantum information theorists neither collect nor pay in the same way; they observe from a neighboring program with analytical exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate was to reconcile probabilistic prediction with deterministic wave evolution while keeping physics operational. That problem has not disappeared, but the reading's claim to have dissolved it has lost authority. Modeling the constraint as a hybrid rather than as pure extraction matters: the operational language is a genuine coordinating achievement, and treating it as mere coercion would misdescribe what physicists actually use. Conversely, treating it as pure coordination would hide the interpretive cost shifted onto the least powerful seats.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    copenhagen_kernel_commitment,
    'Which commitment of the quantum formalism does this reading interpret: the predictive structure (state, unitary evolution, Born rule) or the concept of measurement itself?',
    'Test whether the reading''s axioms survive replacement of the measurement postulate by a decoherence-based account. If they survive, the kernel being interpreted is the predictive structure; if they do not, the kernel is the measurement concept.',
    'If the kernel is the measurement concept, this reading''s relations to its siblings are ontological and its axioms carry more weight; if the kernel is the predictive core, the reading is closer to an operational convention and its effective extractiveness is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(copenhagen_kernel_commitment, conceptual, 'Under-determination of which kernel commitment the Copenhagen reading interprets.').

omega_variable(
    sibling_reading_structural_delta,
    'This constraint is one reading of kernel quantum_formalism (copenhagen_reading). What changes structurally under the sibling readings many_worlds_reading and pilot_wave_reading?',
    'Author each sibling as its own epsilon-invariant constraint and compare three structural elements: whether measurement is primitive or derived from decoherence, whether the observer role is eliminable, and whether determinism is abandoned at measurement or restored globally.',
    'The sibling readings are structurally distinct constraints with different beneficiary and victim structures; this reading''s metrics cannot be averaged with theirs, and any family-level statistic must keep the three separate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between the three readings of the quantum formalism kernel.').

omega_variable(
    epistemic_boundary_naturalness,
    'Is the measurement boundary an irreducible feature of quantum description, or an artifact of declining to model the apparatus quantum-mechanically?',
    'Decoherence and quantum-information analyses: if the appearance of a stable classical record can be derived from unitary interaction with an environment, the boundary is a modeling choice; if a single definite outcome cannot be so derived, the boundary is structural.',
    'If the boundary is an artifact, the reading''s coordination function is a convenience rather than a necessity and its extractiveness rises; if structural, the reading sits closer to a natural constraint and its claimed type should move toward mountain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epistemic_boundary_naturalness, empirical, 'Whether the measurement boundary is irreducible or a modeling artifact.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the constraint''s suppression structural (curriculum, funding, refereeing) or internalized (students learn not to press the question)?',
    'Post-training trajectory: if physicists who leave the canon continue to bracket foundations questions even when encouraged to raise them, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, and the reading persists without needing active enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression of foundations inquiry.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quantum_formalism__copenhagen_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(quantum_copenhagen_tr_t0, quantum_formalism__copenhagen_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(quantum_copenhagen_tr_t20, quantum_formalism__copenhagen_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(quantum_copenhagen_tr_t40, quantum_formalism__copenhagen_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(quantum_copenhagen_tr_t60, quantum_formalism__copenhagen_reading, theater_ratio, 60, 0.34).
narrative_ontology:measurement(quantum_copenhagen_tr_t80, quantum_formalism__copenhagen_reading, theater_ratio, 80, 0.38).
narrative_ontology:measurement(quantum_copenhagen_tr_t100, quantum_formalism__copenhagen_reading, theater_ratio, 100, 0.4).

% Extraction over time
narrative_ontology:measurement(quantum_copenhagen_be_t0, quantum_formalism__copenhagen_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(quantum_copenhagen_be_t20, quantum_formalism__copenhagen_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(quantum_copenhagen_be_t40, quantum_formalism__copenhagen_reading, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(quantum_copenhagen_be_t60, quantum_formalism__copenhagen_reading, base_extractiveness, 60, 0.54).
narrative_ontology:measurement(quantum_copenhagen_be_t80, quantum_formalism__copenhagen_reading, base_extractiveness, 80, 0.49).
narrative_ontology:measurement(quantum_copenhagen_be_t100, quantum_formalism__copenhagen_reading, base_extractiveness, 100, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(quantum_copenhagen_su_t0, quantum_formalism__copenhagen_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(quantum_copenhagen_su_t20, quantum_formalism__copenhagen_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(quantum_copenhagen_su_t40, quantum_formalism__copenhagen_reading, suppression_requirement, 40, 0.72).
narrative_ontology:measurement(quantum_copenhagen_su_t60, quantum_formalism__copenhagen_reading, suppression_requirement, 60, 0.64).
narrative_ontology:measurement(quantum_copenhagen_su_t80, quantum_formalism__copenhagen_reading, suppression_requirement, 80, 0.53).
narrative_ontology:measurement(quantum_copenhagen_su_t100, quantum_formalism__copenhagen_reading, suppression_requirement, 100, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quantum_formalism__copenhagen_reading, information_standard).
narrative_ontology:affects_constraint(quantum_formalism__copenhagen_reading, quantum_formalism__many_worlds_reading).
narrative_ontology:affects_constraint(quantum_formalism__copenhagen_reading, quantum_formalism__pilot_wave_reading).

% DUAL FORMULATION NOTE:
% The quantum formalism kernel is decomposed into three readings - copenhagen, many-worlds, pilot-wave - each authored as its own epsilon-invariant constraint with its own beneficiary and victim structure. They are linked as a family rather than averaged into a single story; this note appears in each family member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
