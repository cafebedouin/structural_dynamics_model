% ============================================================================
% CONSTRAINT STORY: quantum_formalism__pilot_wave_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quantum_formalism__pilot_wave_reading, []).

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
 *   constraint_id: quantum_formalism__pilot_wave_reading
 *   human_readable: Pilot-Wave Reading of the Quantum Formalism (de Broglie-Bohm)
 *   domain: philosophy_of_physics/quantum_foundations
 *
 * SUMMARY:
 *   The quantum formalism is one persisting commitment read differently by
 *   different parties; this story is the pilot-wave reading. On this reading
 *   the wavefunction is an ontologically real field on configuration space
 *   whose phase determines a velocity field, and particles always have
 *   definite positions guided by it. Measurement is an ordinary physical
 *   interaction that reveals pre-existing positions; there is no collapse and
 *   no privileged observer, and the fundamental dynamics is deterministic.
 *   The reading buys its ontology with an explicit nonlocality (the guidance
 *   is instantaneous in the particle positions) and with a statistical
 *   postulate, quantum equilibrium, that recovers the Born rule rather than
 *   deriving it from the formalism's structure. It is a minority programme in
 *   a discipline whose pedagogy remains observer-centric, and its costs and
 *   gains are distributed unevenly across the people who maintain it.
 *
 * KEY AGENTS:
 *   - senior_bohmian_theorists: Agenda setter and beneficiary (organized/mobile) - set the programme's standards and hold its interpretive credit
 *   - junior_foundations_researchers: Primary target (powerless/constrained) - bear the career risk of committing to a heterodox interpretation
 *   - philosophers_of_physics: Beneficiary (moderate/mobile) - harvest the reading as a worked example without bearing its costs
 *   - quantum_chemists_trajectory_users: Beneficiary (moderate/mobile) - use the trajectory picture as a computational handle
 *   - copenhagen_quantum_pedagogy: Agenda setter (institutional/mobile) - administers the canon that keeps the reading marginal
 *   - relativistic_qft_theorists: Excluded (organized/constrained) - object to the preferred foliation from outside the programme's agenda
 *   - bell_test_experimentalists: Analytical observer (organized/analytical) - constrain hidden-variable completions without discriminating the readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quantum_formalism__pilot_wave_reading, 0.44).
domain_priors:suppression_score(quantum_formalism__pilot_wave_reading, 0.3).
domain_priors:theater_ratio(quantum_formalism__pilot_wave_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quantum_formalism__pilot_wave_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(quantum_formalism__pilot_wave_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(quantum_formalism__pilot_wave_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quantum_formalism__pilot_wave_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(quantum_formalism__pilot_wave_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quantum_formalism__pilot_wave_reading, tangled_rope).
narrative_ontology:human_readable(quantum_formalism__pilot_wave_reading, "Pilot-Wave Reading of the Quantum Formalism (de Broglie-Bohm)").
narrative_ontology:topic_domain(quantum_formalism__pilot_wave_reading, "philosophy_of_physics/quantum_foundations").

domain_priors:requires_active_enforcement(quantum_formalism__pilot_wave_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quantum_formalism__pilot_wave_reading, 'dfa6f656-33d0-424c-9f76-dc0b73bb166e').
narrative_ontology:cs_kernel_codification('dfa6f656-33d0-424c-9f76-dc0b73bb166e', formalized).
narrative_ontology:cs_authority_grounding('dfa6f656-33d0-424c-9f76-dc0b73bb166e', expertise).
narrative_ontology:cs_interpretation_layer_present('dfa6f656-33d0-424c-9f76-dc0b73bb166e').
narrative_ontology:cs_reading_relation('dfa6f656-33d0-424c-9f76-dc0b73bb166e', quantum_formalism__copenhagen_reading, forecloses).
narrative_ontology:cs_reading_relation('dfa6f656-33d0-424c-9f76-dc0b73bb166e', quantum_formalism__many_worlds_reading, influences).
narrative_ontology:cs_axiom('dfa6f656-33d0-424c-9f76-dc0b73bb166e', foundational, definite_particle_positions_at_all_times).
narrative_ontology:cs_axiom_status(definite_particle_positions_at_all_times, holdable).
narrative_ontology:cs_axiom_grounding('dfa6f656-33d0-424c-9f76-dc0b73bb166e', definite_particle_positions_at_all_times, empirically_contingent).
narrative_ontology:cs_axiom('dfa6f656-33d0-424c-9f76-dc0b73bb166e', secondary, born_rule_as_equilibrium_distribution).
narrative_ontology:cs_axiom_status(born_rule_as_equilibrium_distribution, holdable).
narrative_ontology:cs_axiom_grounding('dfa6f656-33d0-424c-9f76-dc0b73bb166e', born_rule_as_equilibrium_distribution, instrumental).
narrative_ontology:cs_reference_frame('dfa6f656-33d0-424c-9f76-dc0b73bb166e', definite_positions_guided_by_real_wave_field).
narrative_ontology:cs_drift_state('dfa6f656-33d0-424c-9f76-dc0b73bb166e', contemporary_quantum_foundations, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dfa6f656-33d0-424c-9f76-dc0b73bb166e', '').
narrative_ontology:cs_kernel_id(quantum_formalism__pilot_wave_reading, quantum_formalism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quantum_formalism__pilot_wave_reading, senior_bohmian_theorists).
narrative_ontology:constraint_beneficiary(quantum_formalism__pilot_wave_reading, philosophers_of_physics).
narrative_ontology:constraint_beneficiary(quantum_formalism__pilot_wave_reading, quantum_chemists_trajectory_users).
narrative_ontology:constraint_victim(quantum_formalism__pilot_wave_reading, junior_foundations_researchers).
narrative_ontology:constraint_vindicates(quantum_formalism__pilot_wave_reading, hidden_variable_completion_possible).
narrative_ontology:constraint_vindicates(quantum_formalism__pilot_wave_reading, observer_not_fundamental).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the pilot-wave programme's agenda: which extensions count as progress, which objections must be answered, who is admitted as a contributor. They hold the chairs and the interpretive credit, and their own positions do not depend on abandoning the reading, since they can move between foundations groups, philosophy departments, and adjacent fields.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, senior_bohmian_theorists, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(quantum_formalism__pilot_wave_reading, senior_bohmian_theorists, beneficiary).

% Learn the reading's ontology and defend it in a field whose hiring, journals, and textbooks are organized around the observer-centric default. They carry the risk: a dissertation built on a heterodox interpretation is harder to place, and the extra formalism (guidance equation, equilibrium hypothesis, relativistic extensions) must be mastered before they can contribute. Leaving the programme means writing off the training, not just changing a topic.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, junior_foundations_researchers, payer,
    powerless, biographical, constrained, global).

% Use the reading as a worked example of a realist, deterministic interpretation: it supplies a clean case for debates about underdetermination, ontic versus nomological wavefunctions, and the status of the Born rule. They collect interpretive material without bearing the physics programme's career costs, and they can move to other interpretive debates freely.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, philosophers_of_physics, beneficiary,
    moderate, generational, mobile, global).

% Use the trajectory picture computationally: Bohmian-style trajectories give an intuitive handle on reaction pathways and have been folded into quantum-chemistry methods. They get a usable visualization and algorithmic picture without needing to settle the foundational dispute, and they can switch to other trajectory methods at low cost.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, quantum_chemists_trajectory_users, beneficiary,
    moderate, biographical, mobile, global).

% Administers the textbook canon, the qualifying exams, and the review norms that decide what counts as a legitimate question in physics. It does not need to refute the pilot-wave reading; it only needs to keep it filed as philosophy of physics rather than physics. Its authority over hiring and curriculum is what makes the reading's marginal status self-reproducing.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, copenhagen_quantum_pedagogy, agenda_setter,
    institutional, generational, mobile, global).

% Object that any pilot-wave guidance requires a preferred foliation, which sits badly with the Lorentz invariance their field treats as fundamental. They are not seated at the programme's agenda table: the pilot-wave literature treats relativity as an extension problem for later. Their objection is structural rather than hostile; they can ignore the programme, but they cannot adopt it without giving up a symmetry they regard as non-negotiable.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, relativistic_qft_theorists, excluded,
    organized, generational, constrained, global).

% Run the Bell-type and contextuality experiments that constrain what any hidden-variable completion can look like. Their results rule out local hidden variables and therefore shape the pilot-wave reading's nonlocal guidance, but they cannot discriminate between the readings of the formalism, which are empirically equivalent. They supply constraints without settling the interpretive dispute.
narrative_ontology:constraint_stakeholder(quantum_formalism__pilot_wave_reading, bell_test_experimentalists, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quantum_formalism__pilot_wave_reading, senior_bohmian_theorists).
narrative_ontology:fixing_cost_class(quantum_formalism__pilot_wave_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, observer-free ontology for the quantum formalism: particles always have definite positions, the wavefunction is a real field whose phase guides them, and measurement is an ordinary interaction revealing pre-existing positions. It removes the collapse postulate and the measurement boundary, and it grounds trajectory-based methods.
% TRANSFER_FUNCTION: Moves interpretive authority and academic labour: junior researchers' effort and career risk are converted into the programme's philosophical capital and senior positions, while the epistemic goods the reading produces (determinism, realism, a resolved measurement problem) are distributed non-exclusively to anyone who adopts the ontology.
% ABSENT_VOICES: Relativists who object that the guidance structure requires a preferred foliation, and experimentalists who have no measurement that could discriminate the readings, are not seated at the programme's agenda table; internal critics of the quantum-equilibrium postulate are also marginal to its public framing.
% DISAPPEARANCE_RATIONALE: No experiment would change: the reading is empirically equivalent to the other readings of the same formalism. But the foundations landscape would rearrange: the only live deterministic hidden-variable ontology would vanish, the trajectory picture used in quantum chemistry would lose its foundational articulation, and the demonstration that no-go theorems are not absolute would drop out of the field's memory. The rearrangement is intellectual and institutional, not physical.
% FOUNDING_PROBLEM: The measurement problem: the formalism supplies a wavefunction and a linear evolution but no account of definite outcomes, and the observer-centric default leaves the observer unexplained and the collapse unanalyzed. The pilot-wave reading was built to give the formalism a realist, deterministic ontology with definite particles and no privileged measurement process.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the programme by the rival readings themselves: observer-centric and Everettian proponents both agree the measurement problem is the founding problem of quantum foundations, disputing only the solution. Bell's independent advocacy of the pilot-wave theory as a demonstration that the problem is genuine, and the continuing literature on decoherence and the Born rule from physicists who do not adopt Bohmian mechanics, corroborate both the problem and its persistence.
narrative_ontology:disappearance_verdict(quantum_formalism__pilot_wave_reading, world_rearranges).
narrative_ontology:founding_problem_status(quantum_formalism__pilot_wave_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quantum_formalism__pilot_wave_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quantum_formalism__pilot_wave_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quantum_formalism__pilot_wave_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quantum_formalism__pilot_wave_reading_tests).
:- end_tests(quantum_formalism__pilot_wave_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.44 at interval end) because the reading imposes real costs on those who adopt it - an added statistical postulate, an explicit nonlocal ontology, a field living on configuration space - and its programme distributes those costs asymmetrically: juniors absorb the career risk while seniors hold the credit and the chairs. It is not higher because the theory is empirically equivalent to its sibling readings, is voluntarily adopted, and coerces no one. Suppression is low (0.30): the constraint disciplines its own participants and is disciplined by a pedagogical default, but it closes no doors and penalizes no one legally. Theater is moderate (0.35): the 'restores classical ontology' framing does rhetorical work the formalism does not support, since the guidance is nonlocal and the field is configuration-space, though the mathematical content is genuine and not decorative. Accessibility collapse is low (0.30) because nothing about the reading forecloses the alternatives: an inquirer who understands it fully can still adopt any other reading. Resistance is moderate (0.50), from the observer-centric default, from relativity, and from the empirical-equivalence critique. Both tracked metrics run on one shared time grid so each is authored at every examined point; the enforcement picture is static, so suppression is carried by the scalar rather than a temporal series.
 *
 * PERSPECTIVAL GAP:
 *   From the senior Bohmian seat, the arrangement is a genuine solution to the measurement problem with a well-defined ontology and productive mathematics. From the junior seat, the same structure is a transfer of risk: the ontology is adopted, the career exposure is borne, and the credit accrues upward. From the Copenhagen pedagogy seat, it is a curiosity with surplus metaphysical baggage that need not be refuted, only filed elsewhere. From the QFT seat, it is a non-relativistic relic whose central commitment contradicts a symmetry treated as non-negotiable. The engine computes these divergences from the seat data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Senior theorists sit near the beneficiary end: they set the reading's terms and collect its philosophical capital, and their exit is real (they can move to adjacent fields). Philosophers of physics and trajectory-using chemists are beneficiaries with low structural cost: the reading subsidizes their work with a ready-made ontology and a computational picture. Junior researchers are the targets: they pay in career risk and in the extra technical burden, and their exit is constrained because leaving means writing off training. Relativistic QFT theorists are structurally excluded rather than targeted: their objection is not answered inside the programme but is not paid for by it either. The experimentalists occupy an analytical seat: they produce the results that constrain any hidden-variable completion while having no measurement that could adjudicate between the readings.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of this reading, the measurement problem, is live: the competing readings of the same formalism also attest it, so the programme's mandate has not outlived its function and there is no mandatrophic residue at the level of purpose. There is a smaller mandatrophy at the level of framing: the 'restores classical ontology' slogan has outlived its accuracy, since the theory's own practitioners describe it as nonlocal and configuration-space. That residue shows up in the theater ratio, not in a claim that the reading is spent. Because the coordination function is genuine (an observer-free ontology, trajectory methods) and the asymmetry is real (career risk concentrated on juniors, capital on seniors), the structure reads as a hybrid rather than pure extraction; it would flip toward pure extraction only if the ontology did no work beyond decorating a career hierarchy, which the mathematical productivity of the programme argues against. The receipt surface records that the gains land with the senior seat and that fixing is prohibitive: dissolving the reading would not solve the measurement problem, it would only relocate the interpretive work.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly is the disagreement between the readings of this kernel located - in ontology, in epistemology, or in bookkeeping?',
    'Comparative analysis of what each reading takes the wavefunction to refer to and what each says about definite outcomes; check whether any reading can be translated into another without loss of content.',
    'If the disagreement is merely verbal, the extraction attributed to the interpretive programme is overstated; if it is ontological, the readings are genuinely distinct constraints with distinct Îµ values.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings.').

omega_variable(
    wavefunction_ontic_or_nomological,
    'Is the wavefunction a physical field, or a law-like entity that generates the guidance without being an entity in its own right?',
    'Internal analysis of the Bohmian programme: whether the field ontology survives configuration-space arguments or whether a primitive particle ontology makes the wavefunction dispensable as a field.',
    'If nomological, the ''restores classical ontology'' claim weakens further and the theater ratio rises; if ontic, the configuration-space field commitment is a real cost and the extractiveness estimate stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wavefunction_ontic_or_nomological, conceptual, 'Ontic versus nomological status of the pilot wave.').

omega_variable(
    relativistic_extension_cost,
    'Can the pilot-wave reading be extended to a Lorentz-invariant quantum field theory without a preferred foliation?',
    'Bohmian quantum field theory results (lattice formulations, foliation-based constructions) and experimental constraints on Lorentz-symmetry violation.',
    'If no Lorentz-invariant extension exists, the nonlocality cost is higher than this story''s Îµ assumes and the excluded QFT seat is more damaged than authored; if an extension exists, the cost is lower and the exclusion is contingent rather than structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(relativistic_extension_cost, empirical, 'Cost of reconciling nonlocal guidance with relativity.').

omega_variable(
    quantum_equilibrium_justification,
    'Is the quantum-equilibrium distribution derivable within the theory, or is it an added postulate that reproduces the Born rule by assumption?',
    'Proofs of equilibrium relaxation (subquantum H-theorems) versus criticisms that the equilibrium assumption is smuggled in through typicality arguments.',
    'If it is an added postulate, the claim that the reading solves the measurement problem is partial and its theater ratio rises; if derivable, the reading''s adoption cost falls and its extractiveness estimate drops.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(quantum_equilibrium_justification, conceptual, 'Status of the equilibrium hypothesis that recovers the Born rule.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quantum_formalism__pilot_wave_reading, 0, 74).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(quan_tr_t0, quantum_formalism__pilot_wave_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(quan_tr_t15, quantum_formalism__pilot_wave_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(quan_tr_t30, quantum_formalism__pilot_wave_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(quan_tr_t45, quantum_formalism__pilot_wave_reading, theater_ratio, 45, 0.31).
narrative_ontology:measurement(quan_tr_t60, quantum_formalism__pilot_wave_reading, theater_ratio, 60, 0.33).
narrative_ontology:measurement(quan_tr_t74, quantum_formalism__pilot_wave_reading, theater_ratio, 74, 0.35).

% Extraction over time
narrative_ontology:measurement(quan_be_t0, quantum_formalism__pilot_wave_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(quan_be_t15, quantum_formalism__pilot_wave_reading, base_extractiveness, 15, 0.33).
narrative_ontology:measurement(quan_be_t30, quantum_formalism__pilot_wave_reading, base_extractiveness, 30, 0.37).
narrative_ontology:measurement(quan_be_t45, quantum_formalism__pilot_wave_reading, base_extractiveness, 45, 0.4).
narrative_ontology:measurement(quan_be_t60, quantum_formalism__pilot_wave_reading, base_extractiveness, 60, 0.42).
narrative_ontology:measurement(quan_be_t74, quantum_formalism__pilot_wave_reading, base_extractiveness, 74, 0.44).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(quantum_formalism__pilot_wave_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quantum_formalism__pilot_wave_reading, information_standard).
narrative_ontology:affects_constraint(quantum_formalism__pilot_wave_reading, quantum_formalism__copenhagen_reading).
narrative_ontology:affects_constraint(quantum_formalism__pilot_wave_reading, quantum_formalism__many_worlds_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the quantum_formalism kernel family. All readings share the same formalism and the same empirical predictions; they differ in what they take the formalism to represent. Each is authored as its own constraint with its own Îµ, beneficiary/victim structure, and type, per the Îµ-invariance principle: the readings are not one constraint seen from three angles, because their extraction structures differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
