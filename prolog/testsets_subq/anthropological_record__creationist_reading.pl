% ============================================================================
% CONSTRAINT STORY: anthropological_record__creationist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_anthropological_record__creationist_reading, []).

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
 *   constraint_id: anthropological_record__creationist_reading
 *   human_readable: Anthropological Record Interpretive Authority (Creationist Reading)
 *   domain: epistemology/philosophy_of_science/anthropology
 *
 * SUMMARY:
 *   Material records do not interpret themselves. This constraint story is
 *   one reading of the anthropological_record kernel: the
 *   creationist_reading, which holds that the record reveals divine creation
 *   events compatible with scriptural chronology or with designed complexity,
 *   and that scriptural witness and design inference retain adjudicative
 *   standing. The standing arrangement the story is about is the naturalist
 *   adjudication of the record: a credentialed, global community that decides
 *   which descriptions and dates are admissible and whose method treats
 *   divine causation as inadmissible by definition. Assessed by this
 *   reading's own lights, that arrangement is not a neutral procedure. It
 *   coordinates a genuinely shared description of the evidence (stratigraphy,
 *   dating, comparative anatomy), and through the same structure it allocates
 *   interpretive authority asymmetrically: creationist interpreters bear
 *   social, educational, and economic costs for dissenting, and their claims
 *   are routed out of the venues where the record is adjudicated. Per the
 *   epsilon-invariance rule, epsilon is authored for this standing
 *   arrangement, not for the arrangement the reading would install in its
 *   place. The sibling readings (naturalist_reading,
 *   indigenous_epistemology_reading) share the referent and assess it by
 *   their own lights.
 *
 * KEY AGENTS:
 *   - credentialed_origins_researchers: primary beneficiary (institutional/mobile) â administers and receives the record's interpretive authority
 *   - science_education_establishment: beneficiary (organized/constrained) â replicates the account through curricula, museums, and teacher training
 *   - peer_review_funding_gatekeepers: agenda setter (institutional/arbitrage) â sets admission standards for claims about the record
 *   - education_law_courts: analytical observer (institutional/analytical) â adjudicates the public boundary between the accounts
 *   - creationist_faith_communities: primary target (organized/constrained) â bears the social and educational costs of dissent
 *   - creationist_apologetics_institutions: target and counter-agenda-setter (organized/identity_locked) â administers the reading inside its own community
 *   - creationist_scientists: target (moderate/constrained) â credentialed dissenters whose interpretive commitments are inadmissible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(anthropological_record__creationist_reading, 0.7).
domain_priors:suppression_score(anthropological_record__creationist_reading, 0.68).
domain_priors:theater_ratio(anthropological_record__creationist_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(anthropological_record__creationist_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(anthropological_record__creationist_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(anthropological_record__creationist_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(anthropological_record__creationist_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(anthropological_record__creationist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(anthropological_record__creationist_reading, tangled_rope).
narrative_ontology:human_readable(anthropological_record__creationist_reading, "Anthropological Record Interpretive Authority (Creationist Reading)").
narrative_ontology:topic_domain(anthropological_record__creationist_reading, "epistemology/philosophy_of_science/anthropology").

domain_priors:requires_active_enforcement(anthropological_record__creationist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(anthropological_record__creationist_reading, '707e7ad2-1afc-4a8f-9caf-615b2708f3ed').
narrative_ontology:cs_kernel_codification('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', fixed_text).
narrative_ontology:cs_authority_grounding('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', lineage).
narrative_ontology:cs_interpretation_layer_present('707e7ad2-1afc-4a8f-9caf-615b2708f3ed').
narrative_ontology:cs_reading_relation('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', anthropological_record__naturalist_reading, influences).
narrative_ontology:cs_reading_relation('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', anthropological_record__indigenous_epistemology_reading, coexists_with).
narrative_ontology:cs_axiom('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', foundational, divine_causation_required_for_origins).
narrative_ontology:cs_axiom_status(divine_causation_required_for_origins, holdable).
narrative_ontology:cs_axiom_grounding('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', divine_causation_required_for_origins, theological).
narrative_ontology:cs_axiom('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', secondary, design_inference_is_evidentially_valid).
narrative_ontology:cs_axiom_status(design_inference_is_evidentially_valid, holdable).
narrative_ontology:cs_axiom_grounding('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', design_inference_is_evidentially_valid, empirically_contingent).
narrative_ontology:cs_reference_frame('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', scriptural_creation_order).
narrative_ontology:cs_drift_state('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', contemporary_post_darwinian_consensus, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('707e7ad2-1afc-4a8f-9caf-615b2708f3ed', '').
narrative_ontology:cs_kernel_id(anthropological_record__creationist_reading, anthropological_record).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(anthropological_record__creationist_reading, credentialed_origins_researchers).
narrative_ontology:constraint_beneficiary(anthropological_record__creationist_reading, science_education_establishment).
narrative_ontology:constraint_victim(anthropological_record__creationist_reading, creationist_faith_communities).
narrative_ontology:constraint_victim(anthropological_record__creationist_reading, creationist_apologetics_institutions).
narrative_ontology:constraint_victim(anthropological_record__creationist_reading, creationist_scientists).
narrative_ontology:constraint_vindicates(anthropological_record__creationist_reading, methodological_naturalism_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Measure, date, and interpret the material record; their findings carry public authority because their credentials are institutionally certified. They receive the prestige, grant support, and interpretive authority the arrangement allocates. Exit is real but bounded: they can move among universities, museums, and agencies, but only within a field whose evidentiary standards they accept.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, credentialed_origins_researchers, beneficiary,
    institutional, generational, mobile, global).

% Curricula, textbooks, museums, and teacher training present the naturalist account as the default public account of origins. It benefits from the arrangement's stability: its materials, assessments, and professional standards are built around it. It cannot easily withdraw from the legal and political contests the arrangement generates.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, science_education_establishment, beneficiary,
    organized, generational, constrained, national).

% Journals, grant panels, and hiring committees decide which claims about the record enter the literature. They administer the boundary: claims that invoke divine causation are redirected to philosophy or theology, or declined. Their position is arbitrage in the sense that they set, and can shift, the standards by which everyone else's claims are judged.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, peer_review_funding_gatekeepers, agenda_setter,
    institutional, generational, arbitrage, global).

% Adjudicate whether creationist accounts may be taught in publicly funded schools. They hear testimony from both communities and enforce a constitutional boundary, allocating the costs of dissent. They describe themselves as neutral arbiters; in effect their rulings set the terms on which the two accounts meet in public institutions.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, education_law_courts, observer,
    institutional, generational, analytical, national).

% Hold the record to be interpreted under scriptural authority and bear the social cost of the dissent: public ridicule, education conflicts, and limits on professional advancement. They also fund the counter-institutions. Exit is constrained: leaving the community costs standing among family and congregation, while remaining costs standing in the broader society.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, creationist_faith_communities, payer,
    organized, generational, constrained, national).

% Churches, seminaries, and ministries that produce the reading's scholarship, museums, and curricula. They administer the reading inside their own community and bear the exclusion from academic legitimacy. Their identity is the mission: staff and donors are formed by the reading, so abandoning it would dissolve the institution. The contest itself sustains their funding and audience.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, creationist_apologetics_institutions, payer,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(anthropological_record__creationist_reading, creationist_apologetics_institutions, agenda_setter).

% Credentialed researchers who hold the creationist reading. They can work in mainstream settings only by keeping the reading out of their published work, or in creationist institutions at lower pay and narrower audience. Their credentials are real, but their interpretive commitments are not admissible in the venues that certify them.
narrative_ontology:constraint_stakeholder(anthropological_record__creationist_reading, creationist_scientists, payer,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(anthropological_record__creationist_reading, credentialed_origins_researchers).
narrative_ontology:fixing_cost_class(anthropological_record__creationist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared, checkable description of the material record: common stratigraphic and taxonomic vocabulary, dating protocols, and publication standards let a global community index the same objects and contest claims without renegotiating first principles each time.
% TRANSFER_FUNCTION: Moves interpretive authority over origins, together with the prestige, funding, and educational authority that ride on it, from religious traditions to credentialed scientific institutions; the record's uncertainty is converted into the authority of those who administer it.
% ABSENT_VOICES: Non-naturalist interpreters of the record are largely absent from hiring committees, peer review panels, and museum curation. They are not silent: they publish through their own institutions and litigate in public forums. But in the venues where the record's authoritative interpretation is produced they appear mainly as the object of study or as a political threat, not as participants in adjudication.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, the objects would remain but their adjudication would not: multiple communities would read the same record under different authorities, journals, funding streams, curricula, and museum practices would reorganize, and the legal boundary between the accounts would be renegotiated. The material evidence would not change; the question of who may speak for it would.
% FOUNDING_PROBLEM: Assembling a shared account of human origins from material evidence while confessional authority over the record was fragmenting: how to describe and date the same objects across rival religious and national communities without requiring agreement on revelation.
% FOUNDING_PROBLEM_CORROBORATION: The arrangement's beneficiaries attest that the founding problem is live and that the method solves it. Creationist scholars attest that it is displaced: the method that once let rival confessions describe the same objects now decides the origin question in advance. Historians of science who are not part of the creationist reading corroborate the nineteenth-century institutional consolidation of the science/religion boundary and the professional interests that rode on it; they remain divided on whether the resulting adjudication criterion is metaphysically neutral.
narrative_ontology:disappearance_verdict(anthropological_record__creationist_reading, world_rearranges).
narrative_ontology:founding_problem_status(anthropological_record__creationist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(anthropological_record__creationist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(anthropological_record__creationist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(anthropological_record__creationist_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(anthropological_record__creationist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(anthropological_record__creationist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(anthropological_record__creationist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.70) is high because the arrangement converts a contested, uncertain record into the authority of those who administer it: the interpretive surplus is captured by a small credentialed set while dissenters bear the cost of noncompliance. Suppression (0.68) is carried procedurally rather than negotiated: divine causation is not weighed and rejected, it is ruled inadmissible before weighing, and the exclusion is enforced through hiring, funding, publication, and curriculum law. Theater (0.44) is moderate: the evidential work is real (dates, stratigraphy, and taxonomy are reproducible), while a substantial share of public performance is the display of neutrality that the reading denies. Accessibility collapse (0.60) is moderate: alternative readings survive in counter-institutions but are practically unavailable in the venues that certify knowledge. Resistance (0.58) is substantial and organized. The measurement series runs on one shared grid (1859, 1880, 1925, 1950, 1980, 2000, 2026) so every metric is authored at every point; the trajectory tracks consolidation from a contested Victorian field to an institutionally secured one, with a plateau after 1980 as the creationist counter-institutions also institutionalized.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently from the same structure. From the agenda-setter and beneficiary seats the arrangement is a coordination mechanism: shared standards let a global community describe the same objects, and dissent is treated as a claim to be tested. From the payer seats it is extraction: the standards are not neutral with respect to the question at issue, and the costs of dissent are borne by people who are not admitted to the venues where the standards are revised. The divergence is structural rather than temperamental: the beneficiary seats have mobile or arbitrage exit and generational horizons, while the payer seats have constrained or identity-locked exit and bear biographical costs. The engine computes this divergence from the declared role, power, and exit data; this story does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (credentialed_origins_researchers, science_education_establishment) sit near the beneficiary end: the arrangement subsidizes their authority and material support, and their exit is mobile or comfortably constrained. The agenda setter (peer_review_funding_gatekeepers) sits near-symmetric to beneficiary: it administers the standard and can shift institutions. The payers (creationist_faith_communities, creationist_apologetics_institutions, creationist_scientists) sit near the target end: they bear costs, and constrained or identity-locked exit pushes them further toward the full-target end than a mobile dissenter would sit. The courts sit at the analytical end, neither collecting nor paying. No explicit override is used because the derivation from beneficiary/victim declarations plus exit options already captures these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding mandate was to describe a shared record without requiring confessional agreement. The creationist reading holds that this mandate has been inverted: the method now decides the origin question in advance while claiming the authority of neutrality. The tangled_rope classification keeps this from being mislabeled in either direction. Classified as a rope, the asymmetric costs borne by dissenters and the procedural exclusion of their claims would drop out of the account. Classified as a snare, the genuine coordination service (reproducible description of the same objects across the world) would drop out. The genealogy fields carry the mandatrophy question instead of a boolean: founding_problem_status is contested rather than dead, because the parties dispute whether the problem is solved or displaced, and the disappearance verdict is world_rearranges because the arrangement is load-bearing for institutions on both sides.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_commitment_anthropological_record,
    'Which reading of the anthropological_record kernel does this constraint instantiate, and where is the disagreement between readings located?',
    'The reading is fixed by the kernel context (creationist_reading); structural comparison across family members (naturalist_reading, indigenous_epistemology_reading) locates the disagreement.',
    'If the disagreement is located at the adjudication criterion rather than at the evidential base, the readings are competing authority structures over the same evidence, and the per-reading epsilon values measure the same referent from different seats.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_commitment_anthropological_record, conceptual, 'Committer structure: this story is one reading of the anthropological_record kernel.').

omega_variable(
    adjudication_criterion_neutrality,
    'Is methodological naturalism a neutral procedure that admits all parties, or a metaphysical commitment that decides the origin question in advance?',
    'Historical comparison of cases where non-natural causation was admitted or excluded in the record sciences, plus analysis of whether the exclusion is procedural or evidential.',
    'If the criterion is not neutral, suppression is higher than the structural measure suggests and the arrangement moves toward snare; if it is neutral, the arrangement moves toward rope and this reading''s epsilon is overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adjudication_criterion_neutrality, conceptual, 'Whether the exclusion of divine causation is neutral procedure or prior commitment.').

omega_variable(
    design_discrimination,
    'Do the record''s measurable features discriminate divine creation from material processes under an independently specified criterion?',
    'Specify a design-detection criterion without reference to the conclusion, then apply it blind to the record and to known natural and known artifactual cases.',
    'If a criterion discriminates, the naturalist adjudication excludes relevant evidence and extraction is higher; if none does, the creationist reading rests on authority alone and its assessment of the arrangement loses evidential support.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(design_discrimination, empirical, 'Whether the record''s features can evidentially discriminate the readings.').

omega_variable(
    suppression_mechanism,
    'Is the suppression borne by creationist communities structural or internalized?',
    'Post-exit trajectory of members who leave: if distress and constraint persist after the external barrier is removed, the suppression is at least partly internalized.',
    'If internalized, the effective suppression is higher than the structural measure suggests, and the payer seat is also an enforcer of the constraint rather than only a target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression within the payer community.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(anthropological_record__creationist_reading, 1859, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anthropological_record_creationist_tr_t1859, anthropological_record__creationist_reading, theater_ratio, 1859, 0.18).
narrative_ontology:measurement(anthropological_record_creationist_tr_t1880, anthropological_record__creationist_reading, theater_ratio, 1880, 0.23).
narrative_ontology:measurement(anthropological_record_creationist_tr_t1925, anthropological_record__creationist_reading, theater_ratio, 1925, 0.3).
narrative_ontology:measurement(anthropological_record_creationist_tr_t1950, anthropological_record__creationist_reading, theater_ratio, 1950, 0.33).
narrative_ontology:measurement(anthropological_record_creationist_tr_t1980, anthropological_record__creationist_reading, theater_ratio, 1980, 0.38).
narrative_ontology:measurement(anthropological_record_creationist_tr_t2000, anthropological_record__creationist_reading, theater_ratio, 2000, 0.42).
narrative_ontology:measurement(anthropological_record_creationist_tr_t2026, anthropological_record__creationist_reading, theater_ratio, 2026, 0.44).

% Extraction over time
narrative_ontology:measurement(anthropological_record_creationist_be_t1859, anthropological_record__creationist_reading, base_extractiveness, 1859, 0.38).
narrative_ontology:measurement(anthropological_record_creationist_be_t1880, anthropological_record__creationist_reading, base_extractiveness, 1880, 0.48).
narrative_ontology:measurement(anthropological_record_creationist_be_t1925, anthropological_record__creationist_reading, base_extractiveness, 1925, 0.6).
narrative_ontology:measurement(anthropological_record_creationist_be_t1950, anthropological_record__creationist_reading, base_extractiveness, 1950, 0.61).
narrative_ontology:measurement(anthropological_record_creationist_be_t1980, anthropological_record__creationist_reading, base_extractiveness, 1980, 0.64).
narrative_ontology:measurement(anthropological_record_creationist_be_t2000, anthropological_record__creationist_reading, base_extractiveness, 2000, 0.68).
narrative_ontology:measurement(anthropological_record_creationist_be_t2026, anthropological_record__creationist_reading, base_extractiveness, 2026, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(anthropological_record_creationist_su_t1859, anthropological_record__creationist_reading, suppression_requirement, 1859, 0.14).
narrative_ontology:measurement(anthropological_record_creationist_su_t1880, anthropological_record__creationist_reading, suppression_requirement, 1880, 0.28).
narrative_ontology:measurement(anthropological_record_creationist_su_t1925, anthropological_record__creationist_reading, suppression_requirement, 1925, 0.48).
narrative_ontology:measurement(anthropological_record_creationist_su_t1950, anthropological_record__creationist_reading, suppression_requirement, 1950, 0.52).
narrative_ontology:measurement(anthropological_record_creationist_su_t1980, anthropological_record__creationist_reading, suppression_requirement, 1980, 0.57).
narrative_ontology:measurement(anthropological_record_creationist_su_t2000, anthropological_record__creationist_reading, suppression_requirement, 2000, 0.63).
narrative_ontology:measurement(anthropological_record_creationist_su_t2026, anthropological_record__creationist_reading, suppression_requirement, 2026, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(anthropological_record__creationist_reading, information_standard).
narrative_ontology:affects_constraint(anthropological_record__creationist_reading, anthropological_record__naturalist_reading).
narrative_ontology:affects_constraint(anthropological_record__creationist_reading, anthropological_record__indigenous_epistemology_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposed from the anthropological_record kernel per the epsilon-invariance principle: the same material archive supports structurally distinct readings with different adjudication criteria and different epsilon. This story is the creationist reading; it contests the naturalist adjudication directly and coexists with the indigenous epistemology reading as a non-naturalist alternative held by different communities. Each family member authors its own assessment of the shared referent and imports no sibling's epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
