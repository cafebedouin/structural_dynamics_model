% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_kernel__symbolic_archive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_kernel__symbolic_archive_reading, []).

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
 *   constraint_id: sacrifice_obligation_kernel__symbolic_archive_reading
 *   human_readable: Sacrifice Law as Cultural-Historical Archive (Study Without Halakhic Claim)
 *   domain: religious law / halakhic authority / cultural memory
 *
 * SUMMARY:
 *   This story instantiates the symbolic_archive_reading of the
 *   sacrifice-obligation kernel: sacrifice law is treated as a
 *   cultural-historical archive, and study of it preserves identity and
 *   continuity without making a halakhic claim. No binding obligation is
 *   asserted, so no one is a target of enforceable extraction. The agents are
 *   communities and voluntary students who receive continuity, curators who
 *   administer the corpus, historians who analyze it, and obligation-holders
 *   who are bracketed by the reading. It is one of four sibling readings of
 *   the same kernel; the others would structure the same texts around
 *   obligation, exercise, or messianic suspension and would author different
 *   Îµ.
 *
 * KEY AGENTS:
 *   - jewish_communities: organized / constrained â inherit and carry the archive; receive identity continuity without a binding command
 *   - sacrifice_law_students: moderate / mobile â voluntary participants who give time and receive meaning and historical understanding
 *   - archive_curators: organized / constrained â administer and transmit the corpus, with institutional standing but no enforcement power over conscience
 *   - academic_jewish_studies_scholars: analytical / analytical â analyze the corpus historically from outside the study apparatus
 *   - sacrifice_obligation_holders: organized / identity_locked â hold the obligation binding and contest the archive framing; bracketed by this reading
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_kernel__symbolic_archive_reading, 0.12).
domain_priors:suppression_score(sacrifice_obligation_kernel__symbolic_archive_reading, 0.05).
domain_priors:theater_ratio(sacrifice_obligation_kernel__symbolic_archive_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__symbolic_archive_reading, extractiveness, 0.12).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__symbolic_archive_reading, suppression_requirement, 0.05).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__symbolic_archive_reading, accessibility_collapse, 0.1).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__symbolic_archive_reading, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_kernel__symbolic_archive_reading, rope).
narrative_ontology:human_readable(sacrifice_obligation_kernel__symbolic_archive_reading, "Sacrifice Law as Cultural-Historical Archive (Study Without Halakhic Claim)").
narrative_ontology:topic_domain(sacrifice_obligation_kernel__symbolic_archive_reading, "religious law / halakhic authority / cultural memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_kernel__symbolic_archive_reading, '951db386-88f9-4ebd-a0fc-1cad3c60532e').
narrative_ontology:cs_kernel_codification('951db386-88f9-4ebd-a0fc-1cad3c60532e', fixed_text).
narrative_ontology:cs_authority_grounding('951db386-88f9-4ebd-a0fc-1cad3c60532e', practice).
narrative_ontology:cs_interpretation_layer_present('951db386-88f9-4ebd-a0fc-1cad3c60532e').
narrative_ontology:cs_reading_relation('951db386-88f9-4ebd-a0fc-1cad3c60532e', sacrifice_obligation_kernel__study_as_exercise_reading, forecloses).
narrative_ontology:cs_reading_relation('951db386-88f9-4ebd-a0fc-1cad3c60532e', sacrifice_obligation_kernel__performance_only_reading, influences).
narrative_ontology:cs_reading_relation('951db386-88f9-4ebd-a0fc-1cad3c60532e', sacrifice_obligation_kernel__messianic_suspension_reading, coexists_with).
narrative_ontology:cs_axiom('951db386-88f9-4ebd-a0fc-1cad3c60532e', foundational, sacrifice_law_functions_as_cultural_archive).
narrative_ontology:cs_axiom_status(sacrifice_law_functions_as_cultural_archive, holdable).
narrative_ontology:cs_axiom_grounding('951db386-88f9-4ebd-a0fc-1cad3c60532e', sacrifice_law_functions_as_cultural_archive, empirically_contingent).
narrative_ontology:cs_axiom('951db386-88f9-4ebd-a0fc-1cad3c60532e', foundational, archive_study_makes_no_halakhic_claim).
narrative_ontology:cs_axiom_status(archive_study_makes_no_halakhic_claim, holdable).
narrative_ontology:cs_axiom_grounding('951db386-88f9-4ebd-a0fc-1cad3c60532e', archive_study_makes_no_halakhic_claim, conventional).
narrative_ontology:cs_reference_frame('951db386-88f9-4ebd-a0fc-1cad3c60532e', cultural_historical_archive).
narrative_ontology:cs_drift_state('951db386-88f9-4ebd-a0fc-1cad3c60532e', contemporary_halakhic_revival, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('951db386-88f9-4ebd-a0fc-1cad3c60532e', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__symbolic_archive_reading, jewish_communities).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_law_students).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__symbolic_archive_reading, cultural_continuity_through_text_study).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__symbolic_archive_reading, historical_archive_reading_of_sacrifice_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Carry the sacrificial corpus as part of an inherited textual and liturgical life. Through communal study, recitation, and transmission they keep a shared memory and identity continuous across generations. No binding obligation is imposed on them by this reading, but communal institutions, calendars, and educational expectations shape how the corpus is encountered. Leaving the tradition entirely is possible but socially and personally costly, so most remain within a range of observance.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__symbolic_archive_reading, jewish_communities, beneficiary,
    organized, generational, constrained, global).

% Individuals who join study sessions, read the sacrificial tractates, and take part in discussion. They receive meaning, historical understanding, and a sense of continuity; they give time and attention. In this reading they can stop attending without halakhic penalty, and they move between study settings. Their experience ranges from scholarly interest to devotional attachment.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_law_students, beneficiary,
    moderate, biographical, mobile, local).

% Scholars, teachers, and communal institutions that select what is studied, edit curricula, publish editions, and set the tone of interpretation. They administer the archive rather than enforce a commandment. Their standing depends on communal recognition and on preserving the material's perceived value, and they are constrained by budgets and competing communal priorities.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__symbolic_archive_reading, archive_curators, agenda_setter,
    organized, generational, constrained, global).

% Researchers in Jewish studies, history, and comparative religion who treat the sacrificial corpus as evidence of ancient practice, literary development, and cultural memory. They produce the historical analyses the archive reading draws on. They neither administer the study apparatus nor bear its costs; their engagement is analytical and can shift to other corpora.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__symbolic_archive_reading, academic_jewish_studies_scholars, observer,
    analytical, biographical, analytical, global).

% Hold that the sacrificial obligation remains normatively binding in some form and that study must be framed as preparation, exercise, or waiting rather than as a non-halakhic archive. They would object that the archive reading neutralizes a live commandment and redefines devotion as culture. They are not seated in the archive-study frame, which brackets their normative premise, though they remain part of the wider tradition and may study the same texts for different reasons.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_obligation_holders, excluded,
    organized, generational, identity_locked, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_obligation_kernel__symbolic_archive_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits a textual corpus and the collective memory encoded in it; gives a community a shared vocabulary for continuity and historical self-understanding without imposing a binding command.
% TRANSFER_FUNCTION: Moves attention, time, and interpretive labor from study participants and curators into a shared archive of memory, and returns meaning, identity continuity, and historical understanding to participants and communities; no material transfer is enforced in the binding-obligation sense.
% ABSENT_VOICES: Holders of the sacrificial obligation who take it as binding (whether as performance, as study-exercise, or as messianic readiness) would object that the archive reading neutralizes a live commandment. They are bracketed by this reading's frame rather than seated within it, while the wider tradition keeps their claim audible.
% DISAPPEARANCE_RATIONALE: Curricula, study houses, liturgical study practices, and the communal identity work they carry would reorganize around other vehicles. No binding obligation would be violated and no victim would be released, but the specific transmission institutions and habits would change.
% FOUNDING_PROBLEM: How to keep a sacrificial corpus and the identity encoded in it alive after the cult ceased to operate, without either pretending the obligation is fulfilled or declaring the tradition meaningless.
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of Judaism and liturgical scholars attest the preservation function from outside the benefiting institutions; halakhic authorities attest that the normative question remains live. No single seat attests both, which is why the status is contested.
narrative_ontology:disappearance_verdict(sacrifice_obligation_kernel__symbolic_archive_reading, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_kernel__symbolic_archive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_kernel__symbolic_archive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_kernel__symbolic_archive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_kernel__symbolic_archive_reading, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_kernel__symbolic_archive_reading_tests).
:- end_tests(sacrifice_obligation_kernel__symbolic_archive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of this reading's arrangement, independently of the claimed type. Extractiveness is low (0.12) because participation is voluntary and no binding command is enforced; the small residue is time, attention, and institutional resources committed to study. Suppression is near zero (0.05): no one is coerced into or out of study. Accessibility collapse is low (0.10) because alternative readings and alternative identity practices remain available. Resistance is moderate (0.25) because obligation-holders contest the archive framing. Theater ratio is moderate (0.35): much of the study is performative identity maintenance, but in this reading that performance is the function, not a substitute for it. The small extraction is not captured by a single seat: students give time, curators gain standing incidentally, communities receive continuity. gain_flow is authored as diffuse after checking each named seat; the curators' standing is incidental benefit, not receipt of the extraction. Temporal measurements run on one shared grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the student's seat the arrangement is voluntary and meaningful; from the obligation-holder's seat the same arrangement looks like the normalization of a suspended or neglected commandment; from the curator's seat it is a trust to be transmitted; from the community's seat it is continuity. The engine computes these divergences from power and exit rather than from prose labels.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are jewish_communities and sacrifice_law_students; both receive continuity and meaning without bearing enforceable costs, so they derive toward the beneficiary end. No victim group is declared, so no seat derives toward the full-target end from this constraint. Students are mobile, which pushes their d lower still; communities are constrained by communal institutions but remain beneficiaries. Obligation-holders are an excluded seat: their objection is recorded for consensus provenance, but excluded roles never drive classification overrides.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is not whether sacrifice law is 'really' binding but what this reading's arrangement does. If the reading is accurate, labeling the arrangement a snare would be a category error: there is no binding obligation to violate and no victim set. If the obligation is in fact binding, the same low-Îµ profile would understate extraction and a tangled-rope or snare analysis would be warranted. The omegas keep that unresolved: institutional extraction residue, felt-obligation residue, and live-function-versus-inertia. A piton verdict would be correct if the study apparatus were only theatrical maintenance of a defunct cult; the moderate theater ratio and the identity-coordination evidence keep that open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is the symbolic_archive_reading of the sacrifice_obligation_kernel; what would the sibling readings change structurally?',
    'Compare this story against separately generated constraints for study_as_exercise_reading, performance_only_reading, and messianic_suspension_reading.',
    'A binding-obligation sibling would raise Îµ substantially, create a victim set among those bound without exit, and move the claimed type from rope toward tangled_rope or snare; the archive reading keeps Îµ low and the victim set empty.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: one reading among four, with sibling-dependent structural deltas.').

omega_variable(
    halakhic_claim_boundary,
    'Is ''no halakhic claim'' a descriptive finding about how the archive is actually studied or a normative stipulation this reading makes?',
    'Distinguish the sacrificial obligation itself from the institutional obligations of study (attendance, curriculum, teacher authority); examine whether study institutions generate binding expectations even when sacrificial obligation is denied.',
    'If the no-claim stance is stipulative, the zero-extraction profile is a program rather than a measurement and institutional extraction must be assessed separately; if descriptive, Îµ stays low.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(halakhic_claim_boundary, conceptual, 'Whether the no-halakhic-claim boundary is descriptive or stipulative.').

omega_variable(
    institutional_extraction_residue,
    'Does the study apparatus extract through institutional authority, funding, and access even when no sacrificial obligation is enforced?',
    'Measure time, money, and authority flows in study institutions and compare exit costs across participants, teachers, and donors.',
    'Substantial residue would mean the constraint is not zero-extraction and might classify as tangled_rope at the institutional level while remaining rope at the doctrinal level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_extraction_residue, empirical, 'Institutional extraction independent of sacrificial obligation.').

omega_variable(
    felt_obligation_residue,
    'Do participants carry internalized obligation or guilt even when this reading declares no binding obligation?',
    'Post-framing interviews and observation: does felt obligation persist after participants accept the archive reading?',
    'If it persists, suppression is partly internalized and the effective constraint is higher than the doctrinal measure; the suppression-mechanism ambiguity would resolve toward the internalized side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(felt_obligation_residue, empirical, 'Internalized obligation remaining after the halakhic claim is bracketed.').

omega_variable(
    live_function_vs_inertia,
    'Is archive study a live identity-coordination function or an inertial vestige of a defunct cult?',
    'Observe whether communities sustain study without external enforcement and whether participation tracks measurable identity-continuity outcomes.',
    'If inertial, the claimed rope degrades toward piton; if live, rope stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(live_function_vs_inertia, empirical, 'Whether the archive apparatus is functionally live or vestigial.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_kernel__symbolic_archive_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sacr_tr_t6, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(sacr_tr_t12, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(sacr_tr_t18, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(sacr_tr_t24, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(sacr_tr_t30, sacrifice_obligation_kernel__symbolic_archive_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 0, 0.06).
narrative_ontology:measurement(sacr_be_t6, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 6, 0.07).
narrative_ontology:measurement(sacr_be_t12, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 12, 0.08).
narrative_ontology:measurement(sacr_be_t18, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 18, 0.09).
narrative_ontology:measurement(sacr_be_t24, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 24, 0.1).
narrative_ontology:measurement(sacr_be_t30, sacrifice_obligation_kernel__symbolic_archive_reading, base_extractiveness, 30, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_obligation_kernel__symbolic_archive_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_kernel__symbolic_archive_reading, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_obligation_kernel__study_as_exercise_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_obligation_kernel__performance_only_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__symbolic_archive_reading, sacrifice_obligation_kernel__messianic_suspension_reading).

% DUAL FORMULATION NOTE:
% The sacrifice_obligation_kernel decomposes into four readings because the same textual corpus yields different Îµ, victim structures, and claimed types depending on the reading: symbolic archive (near-zero extraction, no victims), study as exercise (moderate extraction as the obligation is occupied through study), performance only (binding obligation with constrained exit), messianic suspension (obligation suspended, readiness maintained). They are linked as one family rather than folded into one constraint because Îµ is reading-indexed and invariant within each reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
