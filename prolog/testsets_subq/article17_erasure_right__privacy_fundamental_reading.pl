% ============================================================================
% CONSTRAINT STORY: article17_erasure_right__privacy_fundamental_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article17_erasure_right__privacy_fundamental_reading, []).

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
 *   constraint_id: article17_erasure_right__privacy_fundamental_reading
 *   human_readable: Article 17 Erasure Right (Privacy-Fundamental Reading)
 *   domain: technology_governance/data_protection/competition_policy
 *
 * SUMMARY:
 *   Article 17 of the GDPR gives a data subject the right to obtain erasure
 *   of personal data without undue delay, with a one-month response window
 *   for controllers, enumerated exceptions (legal obligation, freedom of
 *   expression, legal claims), and enforcement through supervisory
 *   authorities and courts. This story instantiates the privacy-fundamental
 *   reading: the individual is the primary beneficiary, controllers are the
 *   constrained parties, the erasure obligation is read broadly (including
 *   copies, derived records, and downstream recipients), and the request path
 *   is supposed to carry low epistemic friction for the person making it. The
 *   constraint is claimed as a hybrid: a genuine coordination structure that
 *   also distributes real cost onto controllers and requires active
 *   enforcement to hold. The metrics are authored independently of that claim
 *   and describe a maturing apparatus with real enforcement growth and a
 *   substantial theater component.
 *
 * KEY AGENTS:
 *   - data_subjects: primary beneficiary (powerless/constrained) - holds the erasure right, carries the burden of exercising it
 *   - platform_controllers: constrained party and payer (institutional/constrained) - holds the data, bears deletion and documentation costs
 *   - supervisory_authorities: agenda setter (institutional/constrained) - receives complaints, investigates, fines, guides
 *   - eu_courts: agenda setter (institutional/analytical) - interprets Article 17 against the Charter
 *   - privacy_advocacy_ngos: agenda setter (organized/mobile) - complains, litigates, publicizes
 *   - non_eu_data_subjects: excluded (powerless/trapped) - same data flows, no erasure right
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article17_erasure_right__privacy_fundamental_reading, 0.32).
domain_priors:suppression_score(article17_erasure_right__privacy_fundamental_reading, 0.42).
domain_priors:theater_ratio(article17_erasure_right__privacy_fundamental_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article17_erasure_right__privacy_fundamental_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(article17_erasure_right__privacy_fundamental_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article17_erasure_right__privacy_fundamental_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(article17_erasure_right__privacy_fundamental_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article17_erasure_right__privacy_fundamental_reading, tangled_rope).
narrative_ontology:human_readable(article17_erasure_right__privacy_fundamental_reading, "Article 17 Erasure Right (Privacy-Fundamental Reading)").
narrative_ontology:topic_domain(article17_erasure_right__privacy_fundamental_reading, "technology_governance/data_protection/competition_policy").

domain_priors:requires_active_enforcement(article17_erasure_right__privacy_fundamental_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article17_erasure_right__privacy_fundamental_reading, 'fd89b690-4bcf-43df-aa7f-3e2e81572815').
narrative_ontology:cs_kernel_codification('fd89b690-4bcf-43df-aa7f-3e2e81572815', fixed_text).
narrative_ontology:cs_authority_grounding('fd89b690-4bcf-43df-aa7f-3e2e81572815', lineage).
narrative_ontology:cs_interpretation_layer_present('fd89b690-4bcf-43df-aa7f-3e2e81572815').
narrative_ontology:cs_reading_relation('fd89b690-4bcf-43df-aa7f-3e2e81572815', article17_erasure_right__censorship_mechanism_reading, coexists_with).
narrative_ontology:cs_reading_relation('fd89b690-4bcf-43df-aa7f-3e2e81572815', article17_erasure_right__competitive_moat_reading, influences).
narrative_ontology:cs_axiom('fd89b690-4bcf-43df-aa7f-3e2e81572815', foundational, data_sovereignty_is_fundamental_right).
narrative_ontology:cs_axiom_status(data_sovereignty_is_fundamental_right, holdable).
narrative_ontology:cs_axiom_grounding('fd89b690-4bcf-43df-aa7f-3e2e81572815', data_sovereignty_is_fundamental_right, deontological).
narrative_ontology:cs_axiom('fd89b690-4bcf-43df-aa7f-3e2e81572815', secondary, erasure_scope_favors_data_subject).
narrative_ontology:cs_axiom_status(erasure_scope_favors_data_subject, holdable).
narrative_ontology:cs_axiom_grounding('fd89b690-4bcf-43df-aa7f-3e2e81572815', erasure_scope_favors_data_subject, conventional).
narrative_ontology:cs_reference_frame('fd89b690-4bcf-43df-aa7f-3e2e81572815', charter_anchored_data_sovereignty).
narrative_ontology:cs_drift_state('fd89b690-4bcf-43df-aa7f-3e2e81572815', contemporary_enforcement_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fd89b690-4bcf-43df-aa7f-3e2e81572815', '').
narrative_ontology:cs_kernel_id(article17_erasure_right__privacy_fundamental_reading, article17_erasure_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article17_erasure_right__privacy_fundamental_reading, data_subjects).
narrative_ontology:constraint_victim(article17_erasure_right__privacy_fundamental_reading, platform_controllers).
narrative_ontology:constraint_vindicates(article17_erasure_right__privacy_fundamental_reading, data_sovereignty_as_fundamental_right).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the erasure right. Can ask a controller to delete their data, must usually prove identity to do so, receives a written answer within a month, and can escalate to a supervisory authority or a court. The benefit is real and non-excludable, but the work of exercising it (knowing the right exists, identifying the controller, documenting the request, persisting through silence) falls on each person individually, and leaving a service does not erase what was already collected across other controllers.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, data_subjects, beneficiary,
    powerless, biographical, constrained, continental).

% Operates the systems that hold the data. Must locate and delete records across production stores, backups, logs, and derived datasets on request, verify identity without collecting more than necessary, justify refusals under the enumerated exceptions, notify recipients, and document the handling. Bears engineering, legal, and support costs, and shapes the practical meaning of the right through how it implements, contests, and lobbies over it. Cannot leave the regime while serving the market.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, platform_controllers, payer,
    institutional, generational, constrained, global).

% Receive complaints, investigate, fine, and issue guidance. Capacity is limited relative to the volume of controllers and complaints, decisions vary across member states, and the one-stop-shop arrangement concentrates many decisions in a lead authority. They decide in practice how much of the right becomes enforcement and how much remains paper.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, supervisory_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Interpret Article 17 against the Charter. Their rulings determine whether the erasure obligation reaches search results, copies, and downstream recipients, and where it yields to expression and other rights. The same text supports a broad sovereignty guarantee or a narrow procedural duty depending on how they read it.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, eu_courts, agenda_setter,
    institutional, generational, analytical, continental).

% File complaints and strategic litigation on behalf of data subjects, publish enforcement analysis, and pressure authorities to act. Their leverage depends on an authority willing to decide and a court willing to interpret; they collect mission and reputational gains without bearing the deletion costs themselves.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, privacy_advocacy_ngos, agenda_setter,
    organized, biographical, mobile, continental).

% Their data sits on the same global platforms, but the erasure right does not reach them; they depend on another jurisdiction's regime or on nothing. They would have the most to say about the right's actual reach and are not in the room where deletion decisions are made.
narrative_ontology:constraint_stakeholder(article17_erasure_right__privacy_fundamental_reading, non_eu_data_subjects, excluded,
    powerless, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article17_erasure_right__privacy_fundamental_reading, diffuse).
narrative_ontology:fixing_cost_class(article17_erasure_right__privacy_fundamental_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes the withdrawal of personal data. It defines a common procedure (who may ask, what must be deleted, how quickly, on what grounds a controller may refuse) across thousands of controllers who would otherwise each set their own retention terms. It addresses a collective-action problem individuals cannot solve by contract, because they cannot know what is held about them or bargain over retention, and it gives controllers a single rule to build against.
% TRANSFER_FUNCTION: Moves discretion over retained personal data from controllers to the data subject: deletion of records, notification of recipients, and a justification burden flow to the controller. The compliance cost (engineering, legal review, identity verification, support) flows from controllers into the compliance apparatus. The protected good is non-excludable and spreads across all data subjects; no concentrated rent is transferred.
% ABSENT_VOICES: People outside the GDPR's territorial scope whose data sits on the same global platforms, and people inside it who lack the literacy, language, or time to file a request, would have the most to say about the right's actual reach, and they are not in the room where deletion decisions are implemented. Enforcement discretion sits with authorities the individual rarely meets.
% DISAPPEARANCE_RATIONALE: If Article 17 vanished overnight, retention defaults would immediately favor controllers: personal data would persist indefinitely unless another law required deletion, data subjects would lose the legal lever to compel deletion, and businesses built on retention (brokerage, profiling, ad targeting) would expand rather than contract. Controllers' deletion engineering would decay and supervisory erasure dockets would empty. The protection is not self-enforcing, so the rearrangement would be quick and visible.
% FOUNDING_PROBLEM: By the 2010s, personal data was retained indefinitely by default and individuals had no practical means to compel deletion; retention decisions were entirely on the controller's side and were invisible to the person concerned.
% FOUNDING_PROBLEM_CORROBORATION: Supervisory authority decisions and CJEU case law attest that uncontrolled retention remains a live problem; platforms and their trade bodies attest it is largely solved by existing processes. Independent academic audits of erasure-request handling, outside the benefiting parties, show partial implementation consistent with a live problem rather than a solved one.
narrative_ontology:disappearance_verdict(article17_erasure_right__privacy_fundamental_reading, world_rearranges).
narrative_ontology:founding_problem_status(article17_erasure_right__privacy_fundamental_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article17_erasure_right__privacy_fundamental_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article17_erasure_right__privacy_fundamental_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article17_erasure_right__privacy_fundamental_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article17_erasure_right__privacy_fundamental_reading_tests).
:- end_tests(article17_erasure_right__privacy_fundamental_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement (the erasure right as enacted and enforced), assessed from this reading's seat. Extractiveness is moderate (0.32 at the end of the interval): the constraint imposes real deletion, documentation, and identity-verification costs on controllers, but it transfers no rent to a capturer. Suppression (0.42) measures the legal compulsion on controllers, not coercion of data subjects; it is moderate because enforcement is real but capacity-limited. Theater (0.42) is substantial: templated responses, opaque refusal grounds, and thin erasure-specific enforcement coexist with genuine deletion. Accessibility collapse (0.45) and resistance (0.50) are mid-range: alternatives exist for both sides (individuals can leave services or rely on other legal bases; controllers can contest scope), and controllers actively resist through exceptions, litigation, and lobbying. The temporal series runs on one shared grid (t=0 is May 2018 application; each unit is one year) so every metric is authored at every point; the inflection around t=6 reflects the enforcement wave of major fines and the spread of automated request handling. Gain flow is authored as diffuse: no named seat captures the constraint's extraction as rent; the protective good is non-excludable across data subjects. Fixing cost is authored as cheap: the enforcement and interpretive fixes available to the authorities and the legislature are modest relative to the benefit.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats (a supervisory authority or a court) Article 17 looks like a functioning legal standard whose problem is capacity and interpretive disagreement. From the platform seat it looks like an open-ended obligation whose scope is fixed after the fact by a request and an authority's reading, with the cost borne by the controller. From the data-subject seat it looks like a right that requires knowing the law, proving identity, and persisting through silence; the benefit is real but the exercise cost is individual. These are not disagreements about the facts but structural differences in position: the same deletion event is a protection for one seat, a cost for another, and a caseload for a third.
 *
 * DIRECTIONALITY LOGIC:
 *   data_subjects are the primary beneficiary: the protective good flows to them and they bear no legal obligation (d low). platform_controllers are the target: they bear deletion, documentation, and response duties, and their exit is constrained by market-access conditions (d high). supervisory_authorities and eu_courts administer and interpret the constraint rather than paying or collecting (intermediate). privacy_advocacy_ngos collect mission and reputational gains while doing enforcement work (near the beneficiary end). non_eu_data_subjects sit outside the protection entirely: excluded, not a seat in the transfer. No directionality override is authored: the override key is the power atom, and 'institutional' covers the platforms, the authorities, and the courts at once, so any single value would be wrong for at least two of the three.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (default indefinite retention with no individual lever) is still live, so mandatrophy is not declared: the arrangement has not outlived its mandate. The relevant classification risk runs the other way: reading the compliance apparatus as pure extraction because its costs are visible, while its coordination benefit is diffuse and hard to see. The seat structure is the check: no seat concentrates the gains. If one did, the same metrics would describe a covered extraction. The theater ratio (0.42) is authored as a symptom, not a verdict; the test for a degraded arrangement is the cost asymmetry of fixing it, and here the fix (enforcement capacity, interpretive clarity) is cheap relative to the benefit, which is why 'cheap' is authored as the fixing cost class rather than 'prohibitive'.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_within_kernel,
    'Which element of Article 17 is the kernel this reading commits to: the individual''s sovereignty claim, the controller''s compliance burden, or the moderation surface created by erasure requests?',
    'Compare the seat structures generated by each reading of the same text. If one reading yields an individual-beneficiary structure and another yields an incumbent-beneficiary or speech-suppression structure from identical statutory language, the readings differ in where they locate the kernel rather than in the underlying facts.',
    'If the compliance-cost surface is the better location, this story''s beneficiary structure and diffuse gain flow would need to move toward the competitive-moat reading; if the moderation surface is better, toward the censorship reading. This file authors the sovereignty location.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_within_kernel, conceptual, 'This constraint is one reading (privacy_fundamental_reading) of kernel article17_erasure_right; sibling readings competitive_moat_reading and censorship_mechanism_reading locate the same text differently.').

omega_variable(
    request_friction_versus_broad_interpretation,
    'Does the request path actually carry low epistemic friction, or do identity verification, opaque response handling, and exception refusals reintroduce it?',
    'Request-level audit data across controllers of different sizes: verification demands, time-to-response, refusal reasons, and escalation rates.',
    'High friction would move data_subjects from beneficiary toward payer and raise measured extractiveness; low friction supports the reading''s broad, low-friction interpretation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(request_friction_versus_broad_interpretation, empirical, 'Whether the right is exercised easily or only by those with capacity.').

omega_variable(
    scope_of_erasure_for_derived_data,
    'Does broad erasure interpretation reach derived and inferred data (profiles, model artifacts, backups) or only stored raw records?',
    'CJEU and EDPB guidance plus storage-layer audits of deletion in inference-based services.',
    'If confined to raw records, the coordination benefit is largely formal for inference-based businesses and the theater ratio should be read as higher than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scope_of_erasure_for_derived_data, conceptual, 'The technical reach of the erasure obligation.').

omega_variable(
    distribution_of_protection_across_subjects,
    'Do data subjects benefit uniformly, or do literacy, language, time, and legal resources concentrate the protection on those already advantaged?',
    'Request and complaint data disaggregated by population compared against the overall population.',
    'Concentrated benefit would make the beneficiary group internally stratified and could justify a payer seat for low-capacity subjects.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distribution_of_protection_across_subjects, empirical, 'Whether the right is uniformly protective or capacity-filtered.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article17_erasure_right__privacy_fundamental_reading, 0, 8).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(art17_privacy_tr_t0, article17_erasure_right__privacy_fundamental_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(art17_privacy_tr_t2, article17_erasure_right__privacy_fundamental_reading, theater_ratio, 2, 0.33).
narrative_ontology:measurement(art17_privacy_tr_t4, article17_erasure_right__privacy_fundamental_reading, theater_ratio, 4, 0.36).
narrative_ontology:measurement(art17_privacy_tr_t6, article17_erasure_right__privacy_fundamental_reading, theater_ratio, 6, 0.39).
narrative_ontology:measurement(art17_privacy_tr_t8, article17_erasure_right__privacy_fundamental_reading, theater_ratio, 8, 0.42).

% Extraction over time
narrative_ontology:measurement(art17_privacy_be_t0, article17_erasure_right__privacy_fundamental_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(art17_privacy_be_t2, article17_erasure_right__privacy_fundamental_reading, base_extractiveness, 2, 0.23).
narrative_ontology:measurement(art17_privacy_be_t4, article17_erasure_right__privacy_fundamental_reading, base_extractiveness, 4, 0.26).
narrative_ontology:measurement(art17_privacy_be_t6, article17_erasure_right__privacy_fundamental_reading, base_extractiveness, 6, 0.29).
narrative_ontology:measurement(art17_privacy_be_t8, article17_erasure_right__privacy_fundamental_reading, base_extractiveness, 8, 0.32).

% Suppression requirement over time
narrative_ontology:measurement(art17_privacy_su_t0, article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(art17_privacy_su_t2, article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 2, 0.31).
narrative_ontology:measurement(art17_privacy_su_t4, article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 4, 0.34).
narrative_ontology:measurement(art17_privacy_su_t6, article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 6, 0.39).
narrative_ontology:measurement(art17_privacy_su_t8, article17_erasure_right__privacy_fundamental_reading, suppression_requirement, 8, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article17_erasure_right__privacy_fundamental_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article17_erasure_right__privacy_fundamental_reading, article17_erasure_right__censorship_mechanism_reading).
narrative_ontology:affects_constraint(article17_erasure_right__privacy_fundamental_reading, article17_erasure_right__competitive_moat_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel article17_erasure_right: the same statutory text supports structurally distinct constraints. This story (privacy_fundamental_reading) has the individual as primary beneficiary, controllers as constrained parties, and a diffuse gain flow; the sibling readings relocate the kernel to speech moderation and to compliance-cost asymmetry respectively. They are linked so contamination analysis can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
