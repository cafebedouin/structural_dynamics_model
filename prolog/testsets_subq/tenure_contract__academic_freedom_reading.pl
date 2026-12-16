% ============================================================================
% CONSTRAINT STORY: tenure_contract__academic_freedom_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tenure_contract__academic_freedom_reading, []).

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
 *   constraint_id: tenure_contract__academic_freedom_reading
 *   human_readable: Tenure as Protection of Inquiry (Academic-Freedom Reading)
 *   domain: higher education governance / labor economics / institutional theory
 *
 * SUMMARY:
 *   Tenure is a property-like employment right held by a minority of
 *   university faculty. This story models the reading that treats it as a
 *   commitment device: by making the dismissal of a tenured researcher a
 *   cause-bound, peer-adjudicated, litigable proceeding, the contract removes
 *   the researcher's survival from the set of instruments available to an
 *   administration or a legislature that dislikes a finding, and so permits
 *   inquiry whose results are politically or institutionally costly. The
 *   interval spans the decades from the codification of the 1940 principles
 *   to the present, in which post-tenure review, statutory tenure
 *   restrictions, and the shrinking share of tenure-track positions have
 *   changed what the protection actually covers. The constraint is claimed as
 *   tangled rope: it coordinates, it is actively enforced, and the protection
 *   it produces is distributed unevenly.
 *
 * KEY AGENTS:
 *   - tenured_faculty: Primary beneficiary (moderate/constrained) â hold the protection and the governance seats that administer it
 *   - external_political_actors: Target (powerful/constrained) â bear the extraction of lost discretion over faculty employment
 *   - pre_tenure_faculty: Secondary target (powerless/constrained) â evaluated under the protection's shadow, hold it only prospectively
 *   - students: Neutral beneficiary (powerless/constrained) â consume the research record, hold no seat in the proceedings
 *   - university_administration: Agenda setter (institutional/constrained) â administer the contract and are bound by it
 *   - disciplinary_peer_community: Agenda setter (organized/mobile) â supply the substantive judgment the protection rests on
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tenure_contract__academic_freedom_reading, 0.38).
domain_priors:suppression_score(tenure_contract__academic_freedom_reading, 0.5).
domain_priors:theater_ratio(tenure_contract__academic_freedom_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tenure_contract__academic_freedom_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(tenure_contract__academic_freedom_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(tenure_contract__academic_freedom_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tenure_contract__academic_freedom_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(tenure_contract__academic_freedom_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tenure_contract__academic_freedom_reading, tangled_rope).
narrative_ontology:human_readable(tenure_contract__academic_freedom_reading, "Tenure as Protection of Inquiry (Academic-Freedom Reading)").
narrative_ontology:topic_domain(tenure_contract__academic_freedom_reading, "higher education governance / labor economics / institutional theory").

domain_priors:requires_active_enforcement(tenure_contract__academic_freedom_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tenure_contract__academic_freedom_reading, 'f1e54832-6bf9-4110-8186-26bfdf63d5e3').
narrative_ontology:cs_kernel_codification('f1e54832-6bf9-4110-8186-26bfdf63d5e3', fixed_text).
narrative_ontology:cs_authority_grounding('f1e54832-6bf9-4110-8186-26bfdf63d5e3', lineage).
narrative_ontology:cs_interpretation_layer_present('f1e54832-6bf9-4110-8186-26bfdf63d5e3').
narrative_ontology:cs_reading_relation('f1e54832-6bf9-4110-8186-26bfdf63d5e3', tenure_contract__institutional_extraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('f1e54832-6bf9-4110-8186-26bfdf63d5e3', tenure_contract__demographic_reproduction_reading, influences).
narrative_ontology:cs_axiom('f1e54832-6bf9-4110-8186-26bfdf63d5e3', foundational, survival_decoupled_from_institutional_displeasure).
narrative_ontology:cs_axiom_status(survival_decoupled_from_institutional_displeasure, holdable).
narrative_ontology:cs_axiom_grounding('f1e54832-6bf9-4110-8186-26bfdf63d5e3', survival_decoupled_from_institutional_displeasure, empirically_contingent).
narrative_ontology:cs_axiom('f1e54832-6bf9-4110-8186-26bfdf63d5e3', foundational, scholarly_judgment_belongs_to_disciplinary_peers).
narrative_ontology:cs_axiom_status(scholarly_judgment_belongs_to_disciplinary_peers, holdable).
narrative_ontology:cs_axiom_grounding('f1e54832-6bf9-4110-8186-26bfdf63d5e3', scholarly_judgment_belongs_to_disciplinary_peers, conventional).
narrative_ontology:cs_reference_frame('f1e54832-6bf9-4110-8186-26bfdf63d5e3', aaup_1940_protection_framework).
narrative_ontology:cs_drift_state('f1e54832-6bf9-4110-8186-26bfdf63d5e3', contemporary_post_tenure_review_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f1e54832-6bf9-4110-8186-26bfdf63d5e3', '').
narrative_ontology:cs_kernel_id(tenure_contract__academic_freedom_reading, tenure_contract).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tenure_contract__academic_freedom_reading, tenured_faculty).
narrative_ontology:constraint_beneficiary(tenure_contract__academic_freedom_reading, students).
narrative_ontology:constraint_victim(tenure_contract__academic_freedom_reading, external_political_actors).
narrative_ontology:constraint_victim(tenure_contract__academic_freedom_reading, pre_tenure_faculty).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tenure_contract__academic_freedom_reading, pre_tenure_faculty).
narrative_ontology:constraint_vindicates(tenure_contract__academic_freedom_reading, academic_freedom_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold property-like rights in their positions. They can pursue unpopular lines of inquiry, sit on the committees that judge peers, and speak publicly without the institution being able to dismiss them for the content of the work; dismissal requires cause, a hearing, and often litigation. Their mobility is real but constrained by pension vesting, two-body problems, and a thin senior market, so the protection binds them to the institution at the same time that it frees their research.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, tenured_faculty, beneficiary,
    moderate, biographical, constrained, national).

% Consume the teaching and the research record that protected faculty produce. They gain from inquiry that is not steered by donors or legislatures, but they sit on the consumer side of the arrangement: they pay tuition, evaluate courses, and have no seat in the proceedings that decide who is protected. Transferring is possible but costly, which is the whole of their exit.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, students, beneficiary,
    powerless, biographical, constrained, local).

% Legislators, governors, and appointed trustees who hold formal authority over public universities' budgets and boards. They can cut appropriations, mandate post-tenure review, restrict tenure by statute, or build rival institutions, but they cannot remove a tenured professor for the content of the scholarship without a cause proceeding that is slow, public, and frequently lost. They bear the cost of that lost discretion directly, and they cannot exit the system they fund.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, external_political_actors, payer,
    powerful, immediate, constrained, national).
narrative_ontology:stakeholder_secondary_role(tenure_contract__academic_freedom_reading, external_political_actors, agenda_setter).

% Research and teach under a fixed clock inside a structure whose protection they will hold only if they clear the bar. They are judged by peers and administrators on output but also on fit and collegiality; they benefit from the norm in prospect while carrying its costs now, and up-or-out means the failure mode is losing the academic career, not merely the job.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, pre_tenure_faculty, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(tenure_contract__academic_freedom_reading, pre_tenure_faculty, beneficiary).

% Deans, provosts, and presidents who run the tenure process: they constitute the committees, choose external reviewers, write the final letters, and then live with the result. They enforce the contract and are bound by it, since a failed dismissal or an overturned denial is expensive and public. Their interest is a process defensible to both faculty and boards, which is why the procedural layer thickens over time.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, university_administration, agenda_setter,
    institutional, biographical, constrained, local).

% External letter writers, editorial boards, and professional societies who adjudicate the substance of a case. They are dispersed, unpaid, and accountable to no political authority; their judgments are the actual source of the protection's legitimacy. They can decline to serve, and their standards move with the discipline rather than with any one institution.
narrative_ontology:constraint_stakeholder(tenure_contract__academic_freedom_reading, disciplinary_peer_community, agenda_setter,
    organized, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tenure_contract__academic_freedom_reading, tenured_faculty).
narrative_ontology:fixing_cost_class(tenure_contract__academic_freedom_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the credible-commitment problem between a scholar's employer and the political authorities that fund and govern it: by making dismissal for scholarly conclusions costly and peer-adjudicated, it lets researchers commit to inquiries whose results may displease the institution or its patrons without staking their livelihood on the outcome.
% TRANSFER_FUNCTION: Moves discretion over what gets investigated from administrators and political authorities to disciplinary peers, and moves the labor of inquiry (junior faculty teaching and research under fixed clocks) into a protected senior class whose output is a public good consumed by students and by the wider research record.
% ABSENT_VOICES: The public that funds the arrangement is present only through trustees and legislators; students sit on the consumer side with no seat in tenure review; the instructors who teach without holding the protection are not in the room where it is allocated. Each would press different terms: more accountability, more teaching, more access.
% DISAPPEARANCE_RATIONALE: If tenure vanished overnight, deans and boards would face immediate pressure to reallocate lines and to sanction controversial work; junior faculty would shift toward safer agendas; external letter writers would lose their adjudicating role; and the research portfolio would reorganize toward donor and legislative priorities within a hiring cycle or two.
% FOUNDING_PROBLEM: American universities of the late nineteenth and early twentieth centuries could dismiss faculty for holding unpopular economic or political views, so the professoriate needed an employment relation independent of the institution's patrons.
% FOUNDING_PROBLEM_CORROBORATION: The AAUP attests it from inside the profession through its 1915 and 1940 statements, and historians of higher education plus the documented dismissal cases (Stanford's Ross, Chicago's economists, the University of Washington) corroborate the founding problem from outside the benefiting faculty. Legislators in states that have restricted tenure attest that the problem is solved or the remedy obsolete, while faculty bodies attest it is live; no party outside the beneficiary set attests that it remains at its original intensity.
narrative_ontology:disappearance_verdict(tenure_contract__academic_freedom_reading, world_rearranges).
narrative_ontology:founding_problem_status(tenure_contract__academic_freedom_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tenure_contract__academic_freedom_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tenure_contract__academic_freedom_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tenure_contract__academic_freedom_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tenure_contract__academic_freedom_reading_tests).
:- end_tests(tenure_contract__academic_freedom_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The reading's claim is protective coordination, but I claim tangled rope rather than rope because the protection is real without being the whole structure. Extractiveness is 0.38: the contract imposes genuine costs on those it governs (a fixed up-or-out clock for the majority of faculty, immobility that is only partly chosen) while leaving a protected core. Suppression is 0.50: the arrangement is backed by enforceable procedure (cause requirements, grievance, arbitration, First Amendment litigation at public institutions) rather than consent alone. Accessibility collapse is 0.42 because alternatives (long-term contracts, at-will research employment, non-academic institutes) remain thinkable; resistance is 0.58 from legislators, boards, and administrators who find the dismissal process unmanageable. Theater is 0.32: the protection is exercised, but a growing share of tenure's administration is file-building and post-tenure review ritual rather than the defense of risky inquiry. The three series share one seven-point grid so no metric is sampled on a different time base than another.
 *
 * PERSPECTIVAL GAP:
 *   From the tenured seat the contract is a shield and the administration a tolerable bureaucracy; from the political-actor seat the same rules appear as an unaccountable veto over budgets the electorate assigned; from the pre-tenure seat the shield is a door that has not yet opened, and the evaluation machinery is the whole experience; from the student seat the arrangement is mostly invisible, experienced only as course quality and tuition. The engine computes these per-seat types from power and exit declarations; the story does not assign them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: tenured_faculty, to whom the protection accrues directly (low d), and students, who receive the research public good without bearing the enforcement cost (low-neutral d). Targets: external_political_actors are powerful yet structurally bound, since tenure removes dismissal from their instrument set and their exit is constrained because they cannot leave the system they fund; this is the most counterintuitive declaration in the story and it is deliberate, because a credible commitment is defined by the cost it imposes on the party with the most formal power. pre_tenure_faculty are targets of the evaluation machinery (high d) while being beneficiaries in prospect, which is why they carry both roles. university_administration administers the constraint and is bound by it, so its seat sits between the two ends rather than at either.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is truth-seeking protection. If post-tenure review and statutory override reduce the cost of dismissal below the point where it deters a determined administration, the protection becomes a formality and the arrangement persists on rents and inertia (a piton) or as pure extraction (a snare). If the protection is functional, the reading's coordination claim is vindicated. Classification separates these by reading declared beneficiaries, victims, exits, and the enforcement requirement rather than by the profession's self-description.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the academic_freedom_reading of the tenure_contract kernel: where is the disagreement with the sibling readings located structurally, and what would a sibling reading change?',
    'Compare the three readings'' structural data on the same referent. This reading locates the contested element in the protection function (faculty as low-extraction beneficiaries, external political actors as high-extraction targets); the institutional_extraction_reading locates it in the rent stream and employment rigidity; the demographic_reproduction_reading locates it in the evaluation criteria that decide admission. Seat-by-seat classification under each reading''s own declarations shows which structural element moves.',
    'If the disagreement is located in the evaluation criteria rather than in the protection function, this reading''s declaration that faculty are net beneficiaries holds only for the post-admission population and cannot be generalized to the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-structure omega: the reading identity and the location of the inter-reading disagreement.').

omega_variable(
    protection_causation,
    'Does the tenure contract cause high-risk inquiry, or does it select researchers whose risk appetite was already low?',
    'Natural experiment from jurisdictions that weakened tenure by statute: compare topic choice, controversy rates, and retractions of protected and unprotected scholars at comparable institutions before and after the change.',
    'If selection dominates, faculty''s low effective extraction is a positional benefit rather than a coordination benefit, and the claimed tangled rope loses its coordination half and moves toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(protection_causation, empirical, 'Whether protection enables inquiry or merely selects for safe inquirers.').

omega_variable(
    post_tenure_review_conversion,
    'Does post-tenure review convert tenure into a renewable appointment, eroding the decoupling this reading claims?',
    'Track post-tenure review outcomes and dismissals across the interval, and test whether review sanctions correlate with controversial speech or research rather than with output.',
    'If post-tenure review is substantively binding, the current form is a scaffold degrading toward a piton rather than the protection described here, and the suppression requirement is higher than the nominal cause standard suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_tenure_review_conversion, empirical, 'Whether the protection is being hollowed out procedurally.').

omega_variable(
    political_extraction_interpretation,
    'Is the cost imposed on external political actors a coordination benefit (insulation of inquiry) or a democratic deficit (unaccountable power over publicly funded institutions)?',
    'Compare research output and public trust across systems with different degrees of faculty governance authority, and examine whether political interventions target contested findings or contested budgets.',
    'If democratic deficit, the high effective extraction declared for political actors should be read as suppression exercised by the constraint rather than coordination achieved by it, and the beneficiary set should be narrowed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(political_extraction_interpretation, preference, 'How to value the discretion extracted from political authorities.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tenure_contract__academic_freedom_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tenu_tr_t0, tenure_contract__academic_freedom_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(tenu_tr_t5, tenure_contract__academic_freedom_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(tenu_tr_t10, tenure_contract__academic_freedom_reading, theater_ratio, 10, 0.19).
narrative_ontology:measurement(tenu_tr_t15, tenure_contract__academic_freedom_reading, theater_ratio, 15, 0.23).
narrative_ontology:measurement(tenu_tr_t20, tenure_contract__academic_freedom_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(tenu_tr_t25, tenure_contract__academic_freedom_reading, theater_ratio, 25, 0.29).
narrative_ontology:measurement(tenu_tr_t30, tenure_contract__academic_freedom_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(tenu_be_t0, tenure_contract__academic_freedom_reading, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(tenu_be_t5, tenure_contract__academic_freedom_reading, base_extractiveness, 5, 0.26).
narrative_ontology:measurement(tenu_be_t10, tenure_contract__academic_freedom_reading, base_extractiveness, 10, 0.28).
narrative_ontology:measurement(tenu_be_t15, tenure_contract__academic_freedom_reading, base_extractiveness, 15, 0.31).
narrative_ontology:measurement(tenu_be_t20, tenure_contract__academic_freedom_reading, base_extractiveness, 20, 0.34).
narrative_ontology:measurement(tenu_be_t25, tenure_contract__academic_freedom_reading, base_extractiveness, 25, 0.36).
narrative_ontology:measurement(tenu_be_t30, tenure_contract__academic_freedom_reading, base_extractiveness, 30, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(tenu_su_t0, tenure_contract__academic_freedom_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(tenu_su_t5, tenure_contract__academic_freedom_reading, suppression_requirement, 5, 0.37).
narrative_ontology:measurement(tenu_su_t10, tenure_contract__academic_freedom_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(tenu_su_t15, tenure_contract__academic_freedom_reading, suppression_requirement, 15, 0.43).
narrative_ontology:measurement(tenu_su_t20, tenure_contract__academic_freedom_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(tenu_su_t25, tenure_contract__academic_freedom_reading, suppression_requirement, 25, 0.48).
narrative_ontology:measurement(tenu_su_t30, tenure_contract__academic_freedom_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tenure_contract__academic_freedom_reading, identity_coordination).
narrative_ontology:affects_constraint(tenure_contract__academic_freedom_reading, tenure_contract__institutional_extraction_reading).
narrative_ontology:affects_constraint(tenure_contract__academic_freedom_reading, tenure_contract__demographic_reproduction_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the tenure_contract kernel family and models the academic-freedom reading's structure only. Sibling members model the extraction and demographic-reproduction readings of the same kernel. The edges exist so contamination propagation can flow across the family; they do not average the readings' epsilon values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
