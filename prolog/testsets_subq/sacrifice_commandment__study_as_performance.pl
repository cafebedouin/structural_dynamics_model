% ============================================================================
% CONSTRAINT STORY: sacrifice_commandment__study_as_performance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_commandment__study_as_performance, []).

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
 *   constraint_id: sacrifice_commandment__study_as_performance
 *   human_readable: Study of Sacrificial Law as Performance of the Commandment
 *   domain: religious/halakhic/commitment_system
 *
 * SUMMARY:
 *   The Temple's destruction left the sacrifice commandment without an altar.
 *   This reading holds that the study of the sacrificial order is itself the
 *   exercise of the commandment: the scholar who engages the laws of the
 *   offering stands as one who offers it, and intellectual engagement
 *   discharges the divine obligation. The constraint is a commitment system
 *   rather than an extraction: it coordinates a community's service around a
 *   fixed text and an authoritative chain of interpretation, and its
 *   beneficiary is the scholar-worshipper who receives the merit of the
 *   fulfilled commandment. It is authored as a clean rope; the reading's open
 *   questions are routed to the omega variables rather than folded into the
 *   metrics.
 *
 * KEY AGENTS:
 *   - scholar_worshippers: beneficiary (moderate/identity_locked) â discharges the obligation through study and receives its merit
 *   - rabbinic_academies: agenda setter (institutional/constrained) â transmit the reading and define valid study
 *   - halakhic_decisors: agenda setter (organized/constrained) â rule on when study counts as performance
 *   - women_exempted_from_study: excluded (powerless/constrained) â outside the practice that carries the merit
 *   - academic_historians_of_rabbinics: analytical observer (analytical/analytical) â reconstruct the shift from cult to text
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_commandment__study_as_performance, 0.1).
domain_priors:suppression_score(sacrifice_commandment__study_as_performance, 0.18).
domain_priors:theater_ratio(sacrifice_commandment__study_as_performance, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_commandment__study_as_performance, extractiveness, 0.1).
narrative_ontology:constraint_metric(sacrifice_commandment__study_as_performance, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(sacrifice_commandment__study_as_performance, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_commandment__study_as_performance, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(sacrifice_commandment__study_as_performance, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_commandment__study_as_performance, rope).
narrative_ontology:human_readable(sacrifice_commandment__study_as_performance, "Study of Sacrificial Law as Performance of the Commandment").
narrative_ontology:topic_domain(sacrifice_commandment__study_as_performance, "religious/halakhic/commitment_system").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_commandment__study_as_performance, 'ce4c3976-4087-49fa-aed2-80efb922a99e').
narrative_ontology:cs_kernel_codification('ce4c3976-4087-49fa-aed2-80efb922a99e', fixed_text).
narrative_ontology:cs_authority_grounding('ce4c3976-4087-49fa-aed2-80efb922a99e', lineage).
narrative_ontology:cs_interpretation_layer_present('ce4c3976-4087-49fa-aed2-80efb922a99e').
narrative_ontology:cs_reading_relation('ce4c3976-4087-49fa-aed2-80efb922a99e', sacrifice_commandment__archive_maintenance, coexists_with).
narrative_ontology:cs_reading_relation('ce4c3976-4087-49fa-aed2-80efb922a99e', sacrifice_commandment__performance_only, forecloses).
narrative_ontology:cs_axiom('ce4c3976-4087-49fa-aed2-80efb922a99e', foundational, study_is_the_exercise_of_the_commandment).
narrative_ontology:cs_axiom_status(study_is_the_exercise_of_the_commandment, holdable).
narrative_ontology:cs_axiom_grounding('ce4c3976-4087-49fa-aed2-80efb922a99e', study_is_the_exercise_of_the_commandment, deontological).
narrative_ontology:cs_axiom('ce4c3976-4087-49fa-aed2-80efb922a99e', secondary, present_worship_without_physical_offering).
narrative_ontology:cs_axiom_status(present_worship_without_physical_offering, holdable).
narrative_ontology:cs_axiom_grounding('ce4c3976-4087-49fa-aed2-80efb922a99e', present_worship_without_physical_offering, theological).
narrative_ontology:cs_reference_frame('ce4c3976-4087-49fa-aed2-80efb922a99e', study_as_standing_service).
narrative_ontology:cs_drift_state('ce4c3976-4087-49fa-aed2-80efb922a99e', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ce4c3976-4087-49fa-aed2-80efb922a99e', '').
narrative_ontology:cs_kernel_id(sacrifice_commandment__study_as_performance, sacrifice_commandment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_commandment__study_as_performance, scholar_worshippers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits over the order of sacrifices, reading the laws of the offering as one who stands at the altar. The obligation is discharged in the learning itself: they receive the merit of the fulfilled commandment and the communal standing that follows from it. Exit is not a practical option because the practice is fused with their self-understanding as a servant of God; stopping would abandon an identity, not a role.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__study_as_performance, scholar_worshippers, beneficiary,
    moderate, biographical, identity_locked, universal).

% Set the curriculum, define what counts as valid study, and train the teachers who transmit the reading. They hold the institutional authority that custodianship confers, and their maintenance depends on communal funding and on the continued plausibility of the reading. They could reinterpret or abandon it, but only at the cost of their own standing.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__study_as_performance, rabbinic_academies, agenda_setter,
    institutional, generational, constrained, global).

% Rule on when study counts as performance and when the obligation remains unfulfilled. Their authority derives from the chain of transmission they interpret within; they can extend or narrow the reading by legal decision, but cannot step outside the tradition whose authority they exercise.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__study_as_performance, halakhic_decisors, agenda_setter,
    organized, generational, constrained, global).

% Are exempted from time-bound positive commandments, including the study obligation as classically construed, and so stand outside the practice that carries the reading's merit. They would have standing to contest who counts as performing the commandment, but they are not seated in the interpretive conversation that decides it.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__study_as_performance, women_exempted_from_study, excluded,
    powerless, biographical, constrained, local).

% Reconstruct the post-destruction shift from cult to text, dating the sources that equate study with offering. They neither collect the merit nor bear the obligation; their analysis can corroborate or undermine the reading's own account of its founding problem.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__study_as_performance, academic_historians_of_rabbinics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_commandment__study_as_performance, scholar_worshippers).
narrative_ontology:fixing_cost_class(sacrifice_commandment__study_as_performance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps the sacrificial order obligatory and meaningful when physical performance is impossible: a shared text, a shared interpretive authority, and a shared practice of study coordinate a community's service around a sanctuary that no longer stands.
% TRANSFER_FUNCTION: Moves obligation, merit, and authority: the scholar's intellectual engagement is rendered as the fulfillment of the commandment, the academies convert transmitted learning into communal standing, and the community receives continuity of service in exchange for material support.
% ABSENT_VOICES: Women exempted from the study obligation and laypeople without access to the study-house would object that equating learning with sacrifice places the commandment's performance beyond their reach; they are structurally outside the conversation rather than persuaded by it.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the study of sacrificial law as an act of worship would lose its rationale: yeshiva curricula, the liturgical recitation of the offerings, and the authority of the academies that teach them would reorganize around a different account of what the commandment requires in exile.
% FOUNDING_PROBLEM: The destruction of the Temple left the sacrifice commandment without its physical object, and the community needed an account of how the commandment could remain in force rather than lapse.
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of rabbinics corroborate the problem from outside the benefiting parties by dating the post-destruction shift from cult to text; halakhic decisors of rival schools dispute whether study discharges the obligation or only preserves its knowledge. The academies are the primary attestors of the problem and are not independent of its solution.
narrative_ontology:disappearance_verdict(sacrifice_commandment__study_as_performance, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_commandment__study_as_performance, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_commandment__study_as_performance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_commandment__study_as_performance, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_commandment__study_as_performance, 0.1, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_commandment__study_as_performance_tests).
:- end_tests(sacrifice_commandment__study_as_performance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.10) because the reading distributes obligation and merit rather than material surplus; the residual extraction is the institutional overhead of the academies that transmit it. Suppression is low (0.18) because participation is not coerced by external force, though it is sustained by identity and communal expectation. Theater is low (0.15) because the study is genuine textual engagement rather than ritual display. Accessibility collapse is moderate (0.35): other commandments and modes of service remain available, but the reading's own logic makes the study-house the privileged site of fulfillment. Resistance is low (0.10): the reading meets little active opposition inside the tradition it governs. The measurement series share one time grid and show slow institutional accumulation of extraction and theater as the academies consolidated. The receipt surface records that the primary good distributed is the fulfillment of the obligation, which lands on the scholar-worshipper; institutional capture of authority is flagged as an omega rather than asserted. Fixing cost is prohibitive because the arrangement is woven into liturgy, curriculum, and communal identity.
 *
 * PERSPECTIVAL GAP:
 *   From the scholar's seat the practice is worship that fulfills an obligation and confers merit; from the academy's seat it is also a title to authority and a claim on communal resources. The excluded seat experiences the same reading as a boundary: the more study is the performance, the more those outside the study-house are outside the commandment's fulfillment. The engine computes these seats from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The scholar-worshippers are beneficiaries: the constraint subsidizes them with the fulfillment of the obligation and the merit that follows, and their identity-locked exit keeps them near the beneficiary end rather than making them targets. The academies and decisors set the agenda and are constrained within the tradition they administer, so they sit near the middle with a beneficiary tilt. The excluded seat is a target of the reading's boundary but bears no declared material extraction, so no victim group is authored. No directionality overrides are needed: the derivation from beneficiary declarations and exit options captures the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate is not atrophied: the founding problem (no Temple) is still present, and the practice remains functional rather than theatrical. Whether the academy's custodianship has outlived the coordination it originally provided is a live question, but the low theater ratio and the continuing textual engagement argue against a piton classification. The reading should not be mislabeled as pure extraction: the study is real, and the merit is distributed to the practitioner rather than captured entirely by the institution.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    study_performance_vs_substitution,
    'Does study fulfill the sacrifice commandment itself, or only preserve its knowledge until physical performance is possible again?',
    'Compare how the reading''s proponents treat the legal status of study in the absence of the Temple: if study discharges the obligation, the commandment is active; if it only preserves knowledge, the obligation remains suspended.',
    'If substitution rather than fulfillment, the constraint is a preserving mechanism rather than a performing one, and the sibling reading would describe it better.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(study_performance_vs_substitution, conceptual, 'Whether study is the commandment''s exercise or its archive.').

omega_variable(
    academy_capture_of_merit,
    'Does the academy''s custodianship convert the merit of study into institutional authority that extracts from students and householders?',
    'Trace where the material and status benefits of the practice land: tuition, prestige, communal funding, and the authority to define valid study.',
    'If captured, the constraint is a tangled rope rather than a rope: the scholar''s fulfillment is real, but the surplus accrues to the academy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(academy_capture_of_merit, empirical, 'Whether the transmission institution captures the practice''s gains.').

omega_variable(
    excluded_study_seats,
    'Is the low measured suppression real, or is coercion externalized onto those excluded from the study-house?',
    'Examine the legal exemptions and social access rules; if exclusion is a structural condition of the practice, count it as suppression borne by excluded seats rather than as an absence of suppression.',
    'If externalized, the suppression metric understates the constraint''s coercive footprint and an excluded-seat directionality should be computed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(excluded_study_seats, conceptual, 'Whether suppression is internalized by exclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_commandment__study_as_performance, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_commandment__study_as_performance, theater_ratio, 0, 0.05).
narrative_ontology:measurement(sacr_tr_t6, sacrifice_commandment__study_as_performance, theater_ratio, 6, 0.07).
narrative_ontology:measurement(sacr_tr_t12, sacrifice_commandment__study_as_performance, theater_ratio, 12, 0.09).
narrative_ontology:measurement(sacr_tr_t18, sacrifice_commandment__study_as_performance, theater_ratio, 18, 0.11).
narrative_ontology:measurement(sacr_tr_t24, sacrifice_commandment__study_as_performance, theater_ratio, 24, 0.13).
narrative_ontology:measurement(sacr_tr_t30, sacrifice_commandment__study_as_performance, theater_ratio, 30, 0.15).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_commandment__study_as_performance, base_extractiveness, 0, 0.04).
narrative_ontology:measurement(sacr_be_t6, sacrifice_commandment__study_as_performance, base_extractiveness, 6, 0.05).
narrative_ontology:measurement(sacr_be_t12, sacrifice_commandment__study_as_performance, base_extractiveness, 12, 0.06).
narrative_ontology:measurement(sacr_be_t18, sacrifice_commandment__study_as_performance, base_extractiveness, 18, 0.07).
narrative_ontology:measurement(sacr_be_t24, sacrifice_commandment__study_as_performance, base_extractiveness, 24, 0.09).
narrative_ontology:measurement(sacr_be_t30, sacrifice_commandment__study_as_performance, base_extractiveness, 30, 0.1).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_commandment__study_as_performance, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_commandment__study_as_performance, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_commandment__study_as_performance, sacrifice_commandment__performance_only).
narrative_ontology:affects_constraint(sacrifice_commandment__study_as_performance, sacrifice_commandment__archive_maintenance).

% DUAL FORMULATION NOTE:
% The sacrifice_commandment kernel decomposes into readings that share a referent (the standing sacrificial obligation) but differ in what discharges it: physical performance, preservation of knowledge for restoration, and study as present performance (this reading). The readings are linked as a family; their extractiveness differs because each distributes the obligation differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
