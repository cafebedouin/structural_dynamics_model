% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_commitment__study_as_exercise
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_commitment__study_as_exercise, []).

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
 *   constraint_id: temple_sacrifice_commitment__study_as_exercise
 *   human_readable: Study of Sacrificial Law as Performance of the Divine Command
 *   domain: religious/legal
 *
 * SUMMARY:
 *   This constraint is the arrangement by which study of the sacrificial law
 *   is held to be itself the performance of the divine command. In the
 *   absence of the temple, the study hall treats the sacrificial corpus not
 *   as an archive of a defunct rite but as the material of an ongoing act:
 *   the learner traces the order of offerings, the rules of intention, and
 *   the status of the altar, and the tradition counts that tracing as
 *   occupation of the command. The arrangement is carried by academies that
 *   set curriculum, decisors who define what counts as valid study, a
 *   community that supports and is sustained by the practice, and patrons who
 *   share in its merit. Extraction is negligible: the activity is held to be
 *   intrinsically valuable, its costs are the ordinary costs of learning, and
 *   no victim set is generated.
 *
 * KEY AGENTS:
 *   - studying_community: primary beneficiary (organized/constrained) â maintains covenant fidelity through study
 *   - talmudic_academies: agenda setter (institutional/constrained) â administer curriculum and credentials
 *   - halakhic_decisors: agenda setter (institutional/constrained) â define valid study and practice
 *   - supporters_and_patrons: beneficiary (powerful/mobile) â fund academies and share in merit
 *   - working_members_without_learning_leisure: excluded (powerless/constrained) â support the community without access to sustained study
 *   - academic_scholars_of_judaism: analytical observer (analytical/analytical) â study the tradition from outside its authority claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_commitment__study_as_exercise, 0.05).
domain_priors:suppression_score(temple_sacrifice_commitment__study_as_exercise, 0.08).
domain_priors:theater_ratio(temple_sacrifice_commitment__study_as_exercise, 0.14).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__study_as_exercise, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__study_as_exercise, suppression_requirement, 0.08).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__study_as_exercise, theater_ratio, 0.14).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__study_as_exercise, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__study_as_exercise, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_commitment__study_as_exercise, rope).
narrative_ontology:human_readable(temple_sacrifice_commitment__study_as_exercise, "Study of Sacrificial Law as Performance of the Divine Command").
narrative_ontology:topic_domain(temple_sacrifice_commitment__study_as_exercise, "religious/legal").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_commitment__study_as_exercise, '738ab592-3fe7-4daf-a5ed-72027f712795').
narrative_ontology:cs_kernel_codification('738ab592-3fe7-4daf-a5ed-72027f712795', fixed_text).
narrative_ontology:cs_authority_grounding('738ab592-3fe7-4daf-a5ed-72027f712795', lineage).
narrative_ontology:cs_interpretation_layer_present('738ab592-3fe7-4daf-a5ed-72027f712795').
narrative_ontology:cs_reading_relation('738ab592-3fe7-4daf-a5ed-72027f712795', temple_sacrifice_commitment__performance_only, forecloses).
narrative_ontology:cs_reading_relation('738ab592-3fe7-4daf-a5ed-72027f712795', temple_sacrifice_commitment__hybrid_preparatory, influences).
narrative_ontology:cs_reading_relation('738ab592-3fe7-4daf-a5ed-72027f712795', temple_sacrifice_commitment__symbolic_transformation, coexists_with).
narrative_ontology:cs_axiom('738ab592-3fe7-4daf-a5ed-72027f712795', foundational, study_is_itself_the_divine_command).
narrative_ontology:cs_axiom_status(study_is_itself_the_divine_command, holdable).
narrative_ontology:cs_axiom_grounding('738ab592-3fe7-4daf-a5ed-72027f712795', study_is_itself_the_divine_command, theological).
narrative_ontology:cs_axiom('738ab592-3fe7-4daf-a5ed-72027f712795', secondary, intellectual_engagement_occupies_the_commitment).
narrative_ontology:cs_axiom_status(intellectual_engagement_occupies_the_commitment, holdable).
narrative_ontology:cs_axiom_grounding('738ab592-3fe7-4daf-a5ed-72027f712795', intellectual_engagement_occupies_the_commitment, theological).
narrative_ontology:cs_reference_frame('738ab592-3fe7-4daf-a5ed-72027f712795', talmud_torah_keneged_hakol).
narrative_ontology:cs_drift_state('738ab592-3fe7-4daf-a5ed-72027f712795', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('738ab592-3fe7-4daf-a5ed-72027f712795', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_commitment__study_as_exercise, temple_sacrifice_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__study_as_exercise, studying_community).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__study_as_exercise, supporters_and_patrons).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__study_as_exercise, talmud_torah_keneged_hakol).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Engages the sacrificial corpus as an ongoing act: learns the order of offerings, the rules of intention, and the status of the altar, and understands that engagement as occupying the divine command. Receives a share in the covenant and in the chain of transmission. Leaving the practice is easy; leaving the community that makes the practice meaningful is not.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, studying_community, beneficiary,
    organized, generational, constrained, global).

% Administer the study hall: set curriculum, assign teachers, credential scholars, and decide which texts are central. Depend on the community for students and support and on the decisors for the legitimacy of the curriculum. Their exit is constrained by the tradition they serve and by the institutional infrastructure they have built.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, talmudic_academies, agenda_setter,
    institutional, generational, constrained, global).

% Adjudicate what counts as valid study and how sacrificial law applies in practice; their rulings authorize the curriculum and the merit language around it. They hold institutional authority but are bound by precedent and by communal acceptance; leaving the framework means losing the authority that comes from it.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, halakhic_decisors, agenda_setter,
    institutional, generational, constrained, global).

% Fund academies, scholarships, and buildings, and in return are granted a share in the merit of study and public honor. Their resources are mobile: they can redirect them to other institutions or causes. They do not run the study hall, but they shape its capacity.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, supporters_and_patrons, beneficiary,
    powerful, biographical, mobile, global).

% Support the community with labor, dues, and family obligations while having little or no time for sustained study. They would ask why the capacity to occupy the command is distributed by leisure and access; they are outside the academy's conversation, not party to the curriculum.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, working_members_without_learning_leisure, excluded,
    powerless, biographical, constrained, local).

% Study the tradition from outside its authority claims: historically, philologically, and comparatively. They document the shift from cult to study and analyze the merit economy. They neither collect merit nor bear the costs of the practice; their exit is analytical.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__study_as_exercise, academic_scholars_of_judaism, observer,
    analytical, biographical, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains and transmits the sacrificial legal corpus and its reasoning across generations, synchronizing a dispersed community's calendar, liturgy, and legal practice while the temple service is unavailable.
% TRANSFER_FUNCTION: Moves time, attention, and interpretive labor from learners into the tradition, and returns membership, merit, and standing; supporters move material resources to academies and receive a share in the merit of study.
% ABSENT_VOICES: Members with no leisure for sustained learning, and those historically kept out of the study hall, would ask why the capacity to occupy the commitment is distributed by class, gender, and labor; they are outside the academy, not party to the curriculum.
% DISAPPEARANCE_RATIONALE: If study of the sacrificial law vanished, the halakhic curriculum, the academy economy, the liturgical recitation of the sacrificial order, and the chain of transmission would all reorganize; the community's claim to covenant continuity would lose its central activity and would have to find another occupant.
% FOUNDING_PROBLEM: The temple service could not be performed after the destruction, leaving the community with the law of sacrifice but no altar; the covenant needed a way to remain occupied and transmitted.
% FOUNDING_PROBLEM_CORROBORATION: Attested from within by the rabbinic chain-of-transmission literature (Avot 1:1), the tradition equating Torah study with sacrifice (Menachot 110a), and the daily recitation of the sacrificial order. From outside the benefiting parties, historians of rabbinic Judaism document the post-70 CE shift from cult to study; they corroborate the genealogy but not the theological claim that study is itself divine performance.
narrative_ontology:disappearance_verdict(temple_sacrifice_commitment__study_as_exercise, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_commitment__study_as_exercise, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_commitment__study_as_exercise, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_commitment__study_as_exercise, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_commitment__study_as_exercise, 0.05, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_commitment__study_as_exercise_tests).
:- end_tests(temple_sacrifice_commitment__study_as_exercise_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored near zero (0.05) because the activity is held to be intrinsically valuable and its costs are the ordinary costs of learning, not a transfer to a capturing seat. Suppression is low (0.08): participation is voluntary and exits from the study hall are open, though exit from the community is not. Theater ratio is modest (0.14): the study is real work, but a fraction of institutional activity is credentialing and performance of scholarship rather than engagement with the command. Accessibility collapse is low (0.20) because alternative ways of occupying the commitment (prayer, ethical practice, other study) remain available. Resistance is low but non-zero (0.10), mounted by members excluded from the study economy and by outside critics who read the arrangement as archival. The measurement series run on one shared time grid (70, 300, 600, 1000, 1300, 1600, 1800, 1945, 2020) so every metric is authored at every examined point; the late drop in theater reflects the growth of serious lay and women's study and a post-1945 emphasis on study as continuity rather than institutional display.
 *
 * PERSPECTIVAL GAP:
 *   From the academy's seat the arrangement is transmission of a living command; from the excluded member's seat the same arrangement distributes the capacity to occupy it by leisure and access; from the outside scholar's seat it is a historical transformation of a cult into a textual practice. The engine computes each seat's classification from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The studying community is a beneficiary: the constraint gives it a share in the command and in the chain of transmission, though exit from the community is constrained, placing it near the beneficiary end but not at zero. The academies and decisors set the curriculum and the criteria of valid study; they are agenda setters with institutional power and constrained exit into the tradition they serve. Supporters and patrons are beneficiaries with mobile exit: they can redirect resources elsewhere, which places them nearest the beneficiary end. Members without learning leisure are excluded rather than extracted from: they bear the cost of the distribution but are not the object of a transfer. The outside scholar is analytical with analytical exit.
 *
 * MANDATROPHY ANALYSIS:
 *   Within this reading the mandate is not atrophied: the founding problem (no altar, a law of sacrifice still in force) is still live, and the study hall still does what it was built to do. The mandatrophy risk runs the other way: a practice can survive by inertia, with study of sacrifice becoming an exercise in textual competence rather than occupation of the command. The theater ratio (0.14) tracks that margin. Classifying the arrangement as coordination rather than extraction prevents it from being mislabeled as either pure ritual performance or pure rent-seeking: the extraction metrics are low, and the performative margin is measured rather than assumed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    occupation_vs_commemoration,
    'Does study of the sacrificial law occupy the divine command, or does it commemorate a command that remains unperformed?',
    'Comparison with the performance_only reading of the same kernel: if material instantiation is required for occupation, study is commemoration; if intellectual engagement suffices, it is occupation. Evidence includes the tradition''s normative rulings on whether study discharges sacrificial obligations and the record of communities that resumed material practice when able.',
    'If commemoration, this constraint is a preservation structure with a displaced mandate, and extractiveness would be re-read as the cost of maintaining a defunct practice. If occupation, extraction remains negligible.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(occupation_vs_commemoration, conceptual, 'Kernel-level ambiguity for the study_as_exercise reading: occupation versus commemoration of the temple_sacrifice_commitment.').

omega_variable(
    displaced_cost_onto_excluded_members,
    'Is the measured near-zero extraction real, or is the cost displaced onto members excluded from study (laborers, the unlettered, those historically barred)?',
    'Time-use and access data for the community; interviews with members outside the academy; comparison of learning hours across class and gender.',
    'If costs are displaced, the constraint is a tangled rope for the excluded seats even while it is a rope for the studying community, and the victim set is the excluded membership.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(displaced_cost_onto_excluded_members, empirical, 'Whether zero extraction is distributed zero or merely concentrated benefit.').

omega_variable(
    merit_share_of_supporters,
    'Do supporters and patrons receive a genuine share in the merit of study, or does merit-sharing function as a fundraising device that concentrates status in the academies?',
    'Institutional accounting of donations, honors, and governance rights; testimony from donors and learners about the meaning of the exchange.',
    'If merit-sharing is genuine coordination, supporters are beneficiaries and extraction stays low; if it is a fundraising device, the supporter seat is a payer and the academies capture the gains.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(merit_share_of_supporters, empirical, 'Whether patron merit-sharing is coordination or capture.').

omega_variable(
    absence_framing_vs_transformation_framing,
    'Should this reading be framed as occupying the commitment in the absence of material conditions, or as an authorized transformation of the commitment itself?',
    'Examination of the tradition''s own language: whether study is described as a substitute for a suspended service or as the continuation of the same service.',
    'The absence framing makes the material temple the referent and study derivative; the transformation framing makes study the current instantiation and changes the reference frame, assigning a different drift direction to the reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(absence_framing_vs_transformation_framing, conceptual, 'Framing under-determination: absence versus transformation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_commitment__study_as_exercise, 70, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t70, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 70, 0.02).
narrative_ontology:measurement(temp_tr_t300, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 300, 0.05).
narrative_ontology:measurement(temp_tr_t600, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 600, 0.08).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 1000, 0.12).
narrative_ontology:measurement(temp_tr_t1300, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 1300, 0.15).
narrative_ontology:measurement(temp_tr_t1600, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 1600, 0.18).
narrative_ontology:measurement(temp_tr_t1800, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 1800, 0.2).
narrative_ontology:measurement(temp_tr_t1945, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 1945, 0.16).
narrative_ontology:measurement(temp_tr_t2020, temple_sacrifice_commitment__study_as_exercise, theater_ratio, 2020, 0.14).

% Extraction over time
narrative_ontology:measurement(temp_be_t70, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 70, 0.02).
narrative_ontology:measurement(temp_be_t300, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 300, 0.03).
narrative_ontology:measurement(temp_be_t600, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 600, 0.04).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 1000, 0.05).
narrative_ontology:measurement(temp_be_t1300, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 1300, 0.05).
narrative_ontology:measurement(temp_be_t1600, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 1600, 0.06).
narrative_ontology:measurement(temp_be_t1800, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 1800, 0.06).
narrative_ontology:measurement(temp_be_t1945, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 1945, 0.05).
narrative_ontology:measurement(temp_be_t2020, temple_sacrifice_commitment__study_as_exercise, base_extractiveness, 2020, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_commitment__study_as_exercise, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_commitment__study_as_exercise, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__study_as_exercise, temple_sacrifice_commitment__performance_only).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__study_as_exercise, temple_sacrifice_commitment__hybrid_preparatory).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__study_as_exercise, temple_sacrifice_commitment__symbolic_transformation).

% DUAL FORMULATION NOTE:
% The temple_sacrifice_commitment kernel decomposes into four readings: performance_only, hybrid_preparatory, study_as_exercise, and symbolic_transformation. This story is the study_as_exercise member. The readings are linked because each claims the same kernel and each cites the same post-destruction record as evidence, while differing on whether study occupies, prepares for, merely preserves, or transforms the sacrifice commitment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
