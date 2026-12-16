% ============================================================================
% CONSTRAINT STORY: quantum_formalism__many_worlds_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quantum_formalism__many_worlds_reading, []).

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
 *   constraint_id: quantum_formalism__many_worlds_reading
 *   human_readable: Many-Worlds Reading of the Universal Wavefunction
 *   domain: philosophy_of_physics/quantum_foundations
 *
 * SUMMARY:
 *   The many-worlds reading treats the quantum state of the universe as the
 *   whole ontology: a single wavefunction that evolves deterministically
 *   under a unitary law, with no collapse and no external observer.
 *   Measurement is not a primitive process but a derivative description:
 *   local subsystems become entangled with their environment, decoherence
 *   suppresses interference between the resulting branches, and each branch
 *   looks to its inhabitants like a classical world with definite outcomes.
 *   Every outcome is realized somewhere in the branching structure. This
 *   story models the standing arrangement that maintains that picture: the
 *   senior proponents who defend and administer it, the decoherence and
 *   cosmology communities that depend on its machinery, the students and
 *   instructors who bear its unresolved probability semantics, and the
 *   curriculum institutions that decide how much of the interpretive question
 *   reaches the classroom. The reading is a genuine coordination achievement
 *   for closed-system physics and, at the same time, a structure that
 *   distributes authority toward its architects and interpretive labor toward
 *   its newcomers.
 *
 * KEY AGENTS:
 *   - everettian_proponents: agenda setters (institutional/constrained) - develop, defend, and administer the reading; collect authority and prestige
 *   - decoherence_program_researchers: beneficiaries (organized/mobile) - supply the branching machinery and gain productive research directions without ontological commitment
 *   - quantum_cosmologists: beneficiaries (organized/constrained) - require an observer-free universal wavefunction and gain calculational legitimacy
 *   - early_career_foundations_researchers: payers (powerless/constrained) - bear interpretive labor, opportunity cost, and camp-dependent employment prospects
 *   - instructors_teaching_interpretation: payers (moderate/constrained) - must present an unresolved core as settled calculational procedure
 *   - physics_curriculum_institutions: agenda setters (institutional/constrained) - decide what reaches the syllabus and in what order
 *   - branch_observers_elsewhere: excluded (powerless/trapped) - real on the reading's own account, unable to testify or object
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quantum_formalism__many_worlds_reading, 0.4).
domain_priors:suppression_score(quantum_formalism__many_worlds_reading, 0.25).
domain_priors:theater_ratio(quantum_formalism__many_worlds_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quantum_formalism__many_worlds_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(quantum_formalism__many_worlds_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(quantum_formalism__many_worlds_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quantum_formalism__many_worlds_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(quantum_formalism__many_worlds_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quantum_formalism__many_worlds_reading, tangled_rope).
narrative_ontology:human_readable(quantum_formalism__many_worlds_reading, "Many-Worlds Reading of the Universal Wavefunction").
narrative_ontology:topic_domain(quantum_formalism__many_worlds_reading, "philosophy_of_physics/quantum_foundations").

domain_priors:requires_active_enforcement(quantum_formalism__many_worlds_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quantum_formalism__many_worlds_reading, 'f045b056-0471-469a-b943-9324615eb1d8').
narrative_ontology:cs_kernel_codification('f045b056-0471-469a-b943-9324615eb1d8', formalized).
narrative_ontology:cs_authority_grounding('f045b056-0471-469a-b943-9324615eb1d8', expertise).
narrative_ontology:cs_interpretation_layer_present('f045b056-0471-469a-b943-9324615eb1d8').
narrative_ontology:cs_reading_relation('f045b056-0471-469a-b943-9324615eb1d8', quantum_formalism__copenhagen_reading, forecloses).
narrative_ontology:cs_reading_relation('f045b056-0471-469a-b943-9324615eb1d8', quantum_formalism__pilot_wave_reading, influences).
narrative_ontology:cs_axiom('f045b056-0471-469a-b943-9324615eb1d8', foundational, observer_free_unitary_dynamics).
narrative_ontology:cs_axiom_status(observer_free_unitary_dynamics, holdable).
narrative_ontology:cs_axiom_grounding('f045b056-0471-469a-b943-9324615eb1d8', observer_free_unitary_dynamics, empirically_contingent).
narrative_ontology:cs_axiom('f045b056-0471-469a-b943-9324615eb1d8', foundational, decoherence_derived_branch_structure).
narrative_ontology:cs_axiom_status(decoherence_derived_branch_structure, holdable).
narrative_ontology:cs_axiom_grounding('f045b056-0471-469a-b943-9324615eb1d8', decoherence_derived_branch_structure, empirically_contingent).
narrative_ontology:cs_axiom('f045b056-0471-469a-b943-9324615eb1d8', secondary, naive_branch_counting_probability).
narrative_ontology:cs_axiom_status(naive_branch_counting_probability, overridden).
narrative_ontology:cs_axiom_grounding('f045b056-0471-469a-b943-9324615eb1d8', naive_branch_counting_probability, instrumental).
narrative_ontology:cs_reference_frame('f045b056-0471-469a-b943-9324615eb1d8', everettian_relative_state_ontology).
narrative_ontology:cs_drift_state('f045b056-0471-469a-b943-9324615eb1d8', contemporary_decoherence_and_quantum_information_era, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('f045b056-0471-469a-b943-9324615eb1d8', '').
narrative_ontology:cs_kernel_id(quantum_formalism__many_worlds_reading, quantum_formalism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quantum_formalism__many_worlds_reading, everettian_proponents).
narrative_ontology:constraint_beneficiary(quantum_formalism__many_worlds_reading, decoherence_program_researchers).
narrative_ontology:constraint_beneficiary(quantum_formalism__many_worlds_reading, quantum_cosmologists).
narrative_ontology:constraint_victim(quantum_formalism__many_worlds_reading, early_career_foundations_researchers).
narrative_ontology:constraint_victim(quantum_formalism__many_worlds_reading, instructors_teaching_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Senior physicists and philosophers who develop, defend, and administer the many-worlds reading: they train students, referee papers, organize conferences, and decide which foundational questions are treated as serious. Prestige, grant support, and intellectual authority flow to them from the reading's standing. Exit is constrained because their research programs, students, and reputations are built around the framework.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, everettian_proponents, agenda_setter,
    institutional, generational, constrained, global).

% Working physicists who calculate how environmental entanglement suppresses interference and stabilizes branches. Their results supply the reading's technical machinery, and they gain citations, problems, and funding from it, but they need not adopt its ontology: decoherence is routinely presented as interpretation-neutral. Their skills transfer to open quantum systems and quantum computing, so exit is comparatively open.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, decoherence_program_researchers, beneficiary,
    organized, biographical, mobile, global).

% Researchers who model the early universe, inflation, and the wavefunction of the whole universe. They need a setting in which the universe is a closed quantum system with no external observer, and the reading provides it, giving their calculations legitimacy. Exit is constrained because the alternatives require reinstating a classical boundary observer that their problems do not naturally supply.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, quantum_cosmologists, beneficiary,
    organized, generational, constrained, global).

% Graduate students and postdocs who must master the interpretive literature, choose a camp, and produce novel-looking work on a problem with no empirical resolution. They bear years of opportunity cost and depend on patrons in one camp or another for employment. Exit is constrained: leaving foundations means abandoning their training, while staying means competing in a small, contentious job market.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, early_career_foundations_researchers, payer,
    powerless, biographical, constrained, global).

% Lecturers and textbook authors who teach quantum mechanics to large cohorts while the interpretation remains unsettled. They absorb the labor of presenting an unresolved core as settled calculational procedure and of managing student confusion the syllabus does not resource them to address. Their exit is constrained by standardized syllabi and by the expectation that introductory courses not dwell on foundations.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, instructors_teaching_interpretation, payer,
    moderate, biographical, constrained, national).

% Departments, textbook publishers, and examination bodies that decide what is required knowledge and in what order. They administer the boundary between calculational training and interpretive discussion, and they benefit from a syllabus that can be examined cleanly. Their scope is national because curricula are set within national educational and accreditation systems.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, physics_curriculum_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Observers in branches other than the one this community occupies. On the reading's own account they are as real as anyone here, but no information can pass between branches, so they cannot testify, object, or contribute to the framework that describes them. They are the arrangement's structurally absent voice: included in the ontology, excluded from every conversation.
narrative_ontology:constraint_stakeholder(quantum_formalism__many_worlds_reading, branch_observers_elsewhere, excluded,
    powerless, civilizational, trapped, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quantum_formalism__many_worlds_reading, everettian_proponents).
narrative_ontology:fixing_cost_class(quantum_formalism__many_worlds_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine representational problem: how to apply quantum theory to closed systems with no external observer (the universe, a quantum computer, a black hole interior). It supplies one dynamics instead of two, and it gives decoherence a precise job: identifying when a subsystem's interference is effectively gone so that branch-relative descriptions become stable.
% TRANSFER_FUNCTION: Moves interpretive authority, students, grant money, and prestige toward the community that treats the universal wavefunction as fundamental; moves the cost of an unresolved probability semantics onto those who teach, learn, and must derive within the framework.
% ABSENT_VOICES: Observers in other branches cannot communicate or object; experimentalists have no in-principle measurement that would select among readings; students meet the formalism as settled computation before they learn that its interpretation is contested. The branch observers are the reading's most literal excluded voice.
% DISAPPEARANCE_RATIONALE: No laboratory prediction depends on the reading, so instrumentation and technology would not change. What would rearrange is the justification structure of quantum cosmology, the foundations job market, textbook framing, and the community that holds the reading's ontology. Proponents would say the loss is only interpretive; critics would say nothing would be lost. Hence contested.
% FOUNDING_PROBLEM: The measurement problem: the formalism contains two incompatible dynamics (unitary evolution and collapse) and an observer whose role is undefined, which blocks a realist reading of the theory and makes a quantum treatment of the whole universe incoherent.
% FOUNDING_PROBLEM_CORROBORATION: Decoherence theorists outside the Everettian camp attest that branching structure is calculable and that the measurement problem is real; Born-rule critics attest the probability problem remains unsolved; quantum cosmologists attest the practical need for an observer-free wavefunction. No external source attests that the reading resolves the problem, because no experiment discriminates among readings.
narrative_ontology:disappearance_verdict(quantum_formalism__many_worlds_reading, contested).
narrative_ontology:founding_problem_status(quantum_formalism__many_worlds_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quantum_formalism__many_worlds_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quantum_formalism__many_worlds_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quantum_formalism__many_worlds_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quantum_formalism__many_worlds_reading_tests).
:- end_tests(quantum_formalism__many_worlds_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.40: the arrangement's coordination payoff is real, but it sustains a research economy on an unresolved foundational question (how probability arises in a branching universe) whose cost falls unequally. Suppression is low (0.25) because competing readings remain teachable and publishable; the many-worlds reading does not control the institutions that would be needed to silence them. Accessibility collapse (0.35) is low for the same reason: a student who understands the branching picture can still choose another reading. Resistance (0.45) is moderate because the probability problem invites sustained objection. Theater ratio (0.32) reflects a real performative component: much of the literature restates the ontology or re-derives the Born rule without empirical progress, while the decoherence calculations are genuinely functional. The claim (tangled_rope) and the metrics are authored independently: the claim records what I take to be structurally true (coordination plus asymmetric extraction under active maintenance), while the metrics record how the arrangement actually operates. The temporal series run on one shared grid of seven points spanning the interval: extraction and theatricality rise as the program grows into a funded research area, while suppression requirement falls as the reading moves from professionally risky to respectable.
 *
 * PERSPECTIVAL GAP:
 *   From the proponents' seat the arrangement is a successful research program that dissolved the measurement problem and made quantum cosmology possible; from the early-career seat it is a field with an unresolved core that rewards fluency in its vocabulary and penalizes attempts to leave; from the instructor's seat it is a curriculum constraint that must be taught as computation while the interpretive question is deferred; from the branch observers' seat it is a description they cannot participate in. The engine computes these seat-level differences from power and exit, not from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: everettian_proponents (authority, prestige, students), decoherence_program_researchers (productive problems, transferable skills), quantum_cosmologists (a framework in which the universe is a closed system). Each sits nearer the beneficiary end: the constraint subsidizes their work. Payers: early_career_foundations_researchers and instructors_teaching_interpretation, both constrained in exit and both carrying costs the beneficiaries do not. The mobile decoherence seat moderates toward symmetry because its skills transfer out; the constrained cosmology seat sits further toward the beneficiary end because the alternative is costly for it; the powerless early-career seat sits nearest the target end because the cost is biographical and exit means a career change.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate is the dissolution of the measurement problem. Whether that mandate is live or atrophied is exactly what the classification must not prejudge: if the probability problem is genuinely solved, the arrangement is coordination and the extraction measured here is the ordinary cost of a research community; if the problem is merely renamed, the arrangement is closer to extraction sustained by the authority of its proponents. The tangled_rope claim records that both components are present: real coordination plus real asymmetric cost. The piton alternative was rejected because theater ratio is moderate, not dominant, and the decoherence function is real rather than vestigial.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is the many_worlds_reading of the quantum_formalism kernel; which structural element localizes the disagreement with the sibling readings, and does this reading''s epsilon depend on it?',
    'Compare this story''s beneficiary/victim structure and epsilon against the copenhagen_reading and pilot_wave_reading constraints; if the disagreement sits in the measurement/collapse postulate rather than in the formalism''s coordination function, the readings can carry different classifications without any being misclassified.',
    'If the readings differ only in ontology and not in the arrangement''s coordination/extraction structure, their epsilon values should converge; divergence would indicate that the interpretive contest itself is the extractive mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure: one reading of the quantum_formalism kernel, with the sibling set named.').

omega_variable(
    born_rule_probability_status,
    'Is probability in a branching universe derivable from the wavefunction alone, or is the Born rule an irreducible addition the reading cannot supply?',
    'Assess the soundness of decision-theoretic and self-locating-credence derivations; alternatively, experimental evidence for physical collapse would refute the branching premise.',
    'If irreducible, the reading''s foundational claim is incomplete and the extraction measured here is structural rather than incidental.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(born_rule_probability_status, conceptual, 'The probability problem under branching.').

omega_variable(
    authority_grounding_framing,
    'Does this reading''s authority rest on mathematical expertise (decoherence derivations), on lineage (Everett''s founding text and its transmission), or on distributed negotiation among competing camps?',
    'Trace which arguments actually move practitioners: citation patterns, hiring decisions, and the reception of derivation programs.',
    'The framings yield different commitment-system classifications (expertise vs lineage vs distributed) and different values of interpretation_layer_present; this story declares expertise as the primary framing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Framing under-determination for cs_structure.authority_grounding.').

omega_variable(
    coordination_type_framing,
    'Is the reading''s primary coordination function identity-based (maintaining membership and boundary criteria of a research community) or informational (a representational standard for closed quantum systems)?',
    'Examine what practitioners actually rely on the reading for: shared ontology and camp membership, or calculational conventions for closed systems.',
    'The choice changes the Boltzmann complexity offset and floor (identity_coordination vs information_standard), which changes any excess-extraction verdict.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_type_framing, conceptual, 'Framing under-determination for boltzmann.coordination_type.').

omega_variable(
    branching_ontology_naturalness,
    'Is the branching ontology a discovered feature of nature or a human interpretive construction sustained by a research community?',
    'Macroscopic superposition tests could in principle discriminate collapse from no-collapse; absent that, compare the community''s maintenance costs against the coordination payoff.',
    'If natural, the measured extraction is an artifact of the research economy around a fact; if constructed, the extraction is a property of the arrangement itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(branching_ontology_naturalness, empirical, 'Natural versus constructed status of the branching picture.').

omega_variable(
    suppression_mechanism,
    'Is the suppression in this arrangement structural (institutional norms, curriculum constraints) or internalized (students adopting the framework as the default before encountering alternatives)?',
    'Curriculum analysis: at what point are alternatives presented, and are interpretive questions framed as settled?',
    'If internalized, effective suppression exceeds the structural measure and the target seats carry the constraint with them after any institutional change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression in quantum foundations pedagogy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quantum_formalism__many_worlds_reading, 0, 69).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qfmw_tr_t0, quantum_formalism__many_worlds_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(qfmw_tr_t12, quantum_formalism__many_worlds_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(qfmw_tr_t24, quantum_formalism__many_worlds_reading, theater_ratio, 24, 0.2).
narrative_ontology:measurement(qfmw_tr_t36, quantum_formalism__many_worlds_reading, theater_ratio, 36, 0.24).
narrative_ontology:measurement(qfmw_tr_t48, quantum_formalism__many_worlds_reading, theater_ratio, 48, 0.28).
narrative_ontology:measurement(qfmw_tr_t60, quantum_formalism__many_worlds_reading, theater_ratio, 60, 0.3).
narrative_ontology:measurement(qfmw_tr_t69, quantum_formalism__many_worlds_reading, theater_ratio, 69, 0.32).

% Extraction over time
narrative_ontology:measurement(qfmw_be_t0, quantum_formalism__many_worlds_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(qfmw_be_t12, quantum_formalism__many_worlds_reading, base_extractiveness, 12, 0.22).
narrative_ontology:measurement(qfmw_be_t24, quantum_formalism__many_worlds_reading, base_extractiveness, 24, 0.26).
narrative_ontology:measurement(qfmw_be_t36, quantum_formalism__many_worlds_reading, base_extractiveness, 36, 0.3).
narrative_ontology:measurement(qfmw_be_t48, quantum_formalism__many_worlds_reading, base_extractiveness, 48, 0.34).
narrative_ontology:measurement(qfmw_be_t60, quantum_formalism__many_worlds_reading, base_extractiveness, 60, 0.38).
narrative_ontology:measurement(qfmw_be_t69, quantum_formalism__many_worlds_reading, base_extractiveness, 69, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(qfmw_su_t0, quantum_formalism__many_worlds_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(qfmw_su_t12, quantum_formalism__many_worlds_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(qfmw_su_t24, quantum_formalism__many_worlds_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(qfmw_su_t36, quantum_formalism__many_worlds_reading, suppression_requirement, 36, 0.4).
narrative_ontology:measurement(qfmw_su_t48, quantum_formalism__many_worlds_reading, suppression_requirement, 48, 0.34).
narrative_ontology:measurement(qfmw_su_t60, quantum_formalism__many_worlds_reading, suppression_requirement, 60, 0.28).
narrative_ontology:measurement(qfmw_su_t69, quantum_formalism__many_worlds_reading, suppression_requirement, 69, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quantum_formalism__many_worlds_reading, identity_coordination).
narrative_ontology:affects_constraint(quantum_formalism__many_worlds_reading, quantum_formalism__copenhagen_reading).
narrative_ontology:affects_constraint(quantum_formalism__many_worlds_reading, quantum_formalism__pilot_wave_reading).

% DUAL FORMULATION NOTE:
% The quantum_formalism kernel decomposes into three readings of one formalism: copenhagen_reading, many_worlds_reading, and pilot_wave_reading. They share the mathematical kernel but instantiate structurally distinct constraints with different ontologies, beneficiary structures, and victim sets, so they are linked rather than merged. This story is the many-worlds reading; its epsilon is authored for the standing arrangement under contest as this reading sees it, not for the sibling readings' arrangements.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
