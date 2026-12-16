% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_continuity__performance_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_continuity__performance_only, []).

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
 *   constraint_id: sacrifice_obligation_continuity__performance_only
 *   human_readable: Sacrificial Obligation as Performance-Only: Study Prepares for Restoration, It Does Not Fulfill
 *   domain: religious_law/ritual_studies/textual_tradition
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel
 *   sacrifice_obligation_continuity: after the Temple's destruction, does the
 *   obligation to sacrifice persist, and in what mode? The performance_only
 *   reading answers that the obligation is fully in force but can be
 *   discharged only by the physical act, so study of the sacrificial law is
 *   preparation for a future restoration and not fulfillment. The constraint
 *   family decomposes the kernel into structurally distinct constraints
 *   because the readings do not share an epsilon: archival_preservation
 *   removes normative force entirely (low extraction), messianic_suspension
 *   makes the obligation dormant rather than violated (moderate extraction,
 *   guilt deferred), study_as_performance makes the current generation's
 *   study satisfactive (low extraction for the current generation, which
 *   leaves the victim set), and performance_only leaves the current
 *   generation bound to an unperformable act (high extraction, guilt without
 *   remedy). Same referent (the standing obligation), different structural
 *   claims about discharge; each gets its own story, and this file
 *   instantiates only the performance_only reading.
 *
 * KEY AGENTS:
 *   - rabbinic_legal_authorities: agenda setter (institutional / constrained) â administer the rule that study does not discharge
 *   - current_generation_observant: primary target (powerless / identity-locked) â bound to an unperformable act
 *   - priestly_lineage_kohanim: beneficiary (organized / constrained) â hereditary status maintained by non-performance
 *   - yeshiva_study_communities: mixed seat (moderate / constrained) â study without satisfaction
 *   - temple_restoration_movements: beneficiary with secondary agenda-setting (organized / constrained)
 *   - proponents_of_study_as_fulfillment: excluded seat (moderate / mobile) â the doctrinally overruled reading
 *   - comparative_ritual_scholars: analytical observer (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_continuity__performance_only, 0.72).
domain_priors:suppression_score(sacrifice_obligation_continuity__performance_only, 0.55).
domain_priors:theater_ratio(sacrifice_obligation_continuity__performance_only, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__performance_only, extractiveness, 0.72).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__performance_only, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__performance_only, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__performance_only, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__performance_only, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_continuity__performance_only, tangled_rope).
narrative_ontology:human_readable(sacrifice_obligation_continuity__performance_only, "Sacrificial Obligation as Performance-Only: Study Prepares for Restoration, It Does Not Fulfill").
narrative_ontology:topic_domain(sacrifice_obligation_continuity__performance_only, "religious_law/ritual_studies/textual_tradition").

domain_priors:requires_active_enforcement(sacrifice_obligation_continuity__performance_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_continuity__performance_only, '04246a8c-b6cf-4c3f-837c-a3e5802c732e').
narrative_ontology:cs_kernel_codification('04246a8c-b6cf-4c3f-837c-a3e5802c732e', fixed_text).
narrative_ontology:cs_authority_grounding('04246a8c-b6cf-4c3f-837c-a3e5802c732e', lineage).
narrative_ontology:cs_interpretation_layer_present('04246a8c-b6cf-4c3f-837c-a3e5802c732e').
narrative_ontology:cs_reading_relation('04246a8c-b6cf-4c3f-837c-a3e5802c732e', sacrifice_obligation_continuity__study_as_performance, forecloses).
narrative_ontology:cs_reading_relation('04246a8c-b6cf-4c3f-837c-a3e5802c732e', sacrifice_obligation_continuity__messianic_suspension, influences).
narrative_ontology:cs_reading_relation('04246a8c-b6cf-4c3f-837c-a3e5802c732e', sacrifice_obligation_continuity__archival_preservation, forecloses).
narrative_ontology:cs_axiom('04246a8c-b6cf-4c3f-837c-a3e5802c732e', foundational, physical_performance_is_the_only_discharge).
narrative_ontology:cs_axiom_status(physical_performance_is_the_only_discharge, holdable).
narrative_ontology:cs_axiom_grounding('04246a8c-b6cf-4c3f-837c-a3e5802c732e', physical_performance_is_the_only_discharge, deontological).
narrative_ontology:cs_axiom('04246a8c-b6cf-4c3f-837c-a3e5802c732e', foundational, study_prepares_without_satisfying).
narrative_ontology:cs_axiom_status(study_prepares_without_satisfying, holdable).
narrative_ontology:cs_axiom_grounding('04246a8c-b6cf-4c3f-837c-a3e5802c732e', study_prepares_without_satisfying, conventional).
narrative_ontology:cs_reference_frame('04246a8c-b6cf-4c3f-837c-a3e5802c732e', performed_cult_as_normative_state).
narrative_ontology:cs_drift_state('04246a8c-b6cf-4c3f-837c-a3e5802c732e', contemporary_post_destruction_diaspora, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('04246a8c-b6cf-4c3f-837c-a3e5802c732e', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_continuity__performance_only, sacrifice_obligation_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__performance_only, rabbinic_legal_authorities).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__performance_only, priestly_lineage_kohanim).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__performance_only, temple_restoration_movements).
narrative_ontology:constraint_victim(sacrifice_obligation_continuity__performance_only, current_generation_observant).
narrative_ontology:constraint_victim(sacrifice_obligation_continuity__performance_only, yeshiva_study_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__performance_only, yeshiva_study_communities).
narrative_ontology:constraint_vindicates(sacrifice_obligation_continuity__performance_only, sacrificial_obligation_remains_binding).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Codify and adjudicate the sacrificial law, rule on what counts as fulfillment, and teach that study prepares for restoration without discharging the obligation. Their standing rests on the obligation remaining outstanding and on their office as its authorized interpreters: they receive the deference, funding, and communal jurisdiction that flow from administering an undischargeable debt.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, rabbinic_legal_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Hold hereditary status and ritual privileges (priestly blessing, first-born redemption, portions, marriage restrictions) that exist only because the sacrificial service is still owed and expected to return. They cannot perform the service that defines them, and their status is preserved precisely by its non-fulfillment; a discharge of the obligation would make the caste a ceremonial relic.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, priestly_lineage_kohanim, beneficiary,
    organized, generational, constrained, global).

% Bound by an obligation they cannot discharge: the act requires a Temple, a purified priesthood, and a sanctified place that do not exist. They confess it, pray daily for its restoration, and stand as those who have not done what is required. Exit would mean leaving the framework that defines their family, community, and self-conception.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, current_generation_observant, payer,
    powerless, biographical, identity_locked, global).

% Spend years mastering the laws of sacrifice under a reading that denies their study the status of fulfillment. They gain mastery, status, and communal purpose from the work; they also bear the labor and the doctrinal assurance that the labor does not discharge the debt it prepares for.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, yeshiva_study_communities, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_continuity__performance_only, yeshiva_study_communities, beneficiary).

% Train priests, reconstruct vessels, breed candidate animals, and press for the political conditions of rebuilding. The reading that only performance counts is their warrant and their constituency: the longer the obligation stays unfulfilled, the more central their project becomes.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, temple_restoration_movements, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_continuity__performance_only, temple_restoration_movements, agenda_setter).

% Hold the sibling reading that the study of sacrificial law is itself the commanded service in exile. They are doctrinally overruled by the administered reading and treated as a leniency at best, a deviation at worst, though they work from the same texts and often remain inside the same practice.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, proponents_of_study_as_fulfillment, excluded,
    moderate, biographical, mobile, global).

% Examine the obligation-continuity system from outside any party's commitment: comparing it with other suspended-cult traditions, tracing how textual study functions as a retention technology, and testing whether the guilt-without-remedy structure is a general property of normatively continuous ritual systems.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__performance_only, comparative_ritual_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_obligation_continuity__performance_only, rabbinic_legal_authorities).
narrative_ontology:fixing_cost_class(sacrifice_obligation_continuity__performance_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a continuous, transmissible legal-ritual order for atonement and divine service: it preserves the operative knowledge, the personnel (priestly lineage), the calendrical and purity disciplines, and the communal identity that would be needed for the cult to resume, and it gives a dispersed community a shared account of what is still owed.
% TRANSFER_FUNCTION: Moves labor, funding, deference, and biographical time from the observant laity and study communities to the institutions that administer the sacrificial law and priestly status; it also moves the moral burden of an undischargeable obligation onto individuals, who carry the guilt while the administration holds the authority.
% ABSENT_VOICES: The proponents of study-as-fulfillment, whose reading is doctrinally excluded; secularized descendants, who inherit the culture without the obligation; and the animals a restored cult would consume, which have no voice in the textual tradition at all.
% DISAPPEARANCE_RATIONALE: If the obligation were declared discharged or void overnight, the authority of its interpreters, the hereditary privileges of the priesthood, the yeshiva curriculum centered on sacrificial law, and the restoration project would all lose their warrant at once; the community would have to re-found its atonement account on something else.
% FOUNDING_PROBLEM: How to keep the divine service and its atonement account intact after the Temple's destruction, when the central act can no longer be performed but the community can neither abandon the obligation nor discharge it.
% FOUNDING_PROBLEM_CORROBORATION: The administering authorities attest that the problem is still live and only the Temple's absence stands in the way. Historians and comparative ritual scholars outside the beneficiary set attest that the preservation apparatus has outgrown the original problem and now sustains itself. The study-as-fulfillment camp attests that the problem was already answered by the shift to study and prayer. No party attests that nothing is owed.
narrative_ontology:disappearance_verdict(sacrifice_obligation_continuity__performance_only, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_continuity__performance_only, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_continuity__performance_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_continuity__performance_only, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_continuity__performance_only, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_continuity__performance_only_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sacrifice_obligation_continuity__performance_only, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sacrifice_obligation_continuity__performance_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what this reading asserts about the obligation, not from any target classification. Extractiveness is high (0.72) because the obligation is declared outstanding and undischargeable: the community pays in labor, funding, biographical time, and standing guilt while receiving no completion. Suppression (0.55) is doctrinal and communal rather than physical: the rival reading is excluded from the authorized curriculum and, historically, subject to communal sanction. Theater (0.48) is high for a religious system because the reading itself defines the central ongoing activity (study, prayer, preparation) as not the thing required; by its own lights the practice is a placeholder. Accessibility collapse (0.68): for the committed, alternatives are doctrinally foreclosed rather than merely unappealing; exit exists but costs family, community, and identity. Resistance (0.42): the reading meets real opposition from study-as-fulfillment traditions, secularization, and historical criticism, but little from those who remain inside. The temporal series share one grid at years 0 (destruction), 300 (Talmudic consolidation), 600 (Geonic), 1000 (Rishonim), 1400 (post-expulsion codification), and 1950 (contemporary) after the destruction; every tracked metric is authored at every point, so no metric is sampled on a grid another does not share. Suppression_requirement rises while rabbinic jurisdiction hardens and falls in modernity as affiliation becomes voluntary; extractiveness never falls because the obligation itself is never discharged.
 *
 * PERSPECTIVAL GAP:
 *   From the administering seat the arrangement is faithful preservation of a divine service awaiting its place. From the payer seat it is an undischargeable debt administered by those who gain from its persistence. From the priestly seat it is a status maintained without duties. From the excluded seat it is a reading imposed when an alternative was textually available. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   rabbinic_legal_authorities sit near the beneficiary end: they administer the rule that keeps the obligation outstanding and receive deference and funding. priestly_lineage_kohanim are beneficiaries of continuity yet constrained by it, unable to exercise their defining function. temple_restoration_movements collect the salience of an unfulfilled obligation. current_generation_observant is the target: powerless, identity-locked, bound to an act they cannot perform, carrying the guilt. yeshiva_study_communities are mixed: they pay labor and time and collect status and mastery, so the derivation should place them nearer the symmetric point. proponents_of_study_as_fulfillment are excluded rather than paying (their reading is not admitted), and comparative_ritual_scholars are an analytical seat outside the flow.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with extraction (tangled rope), extraction wearing coordination's clothes (snare), or an atrophied institution running on inertia (piton). The coordination function is real: the system preserved operative knowledge, personnel, and a shared atonement account for a community that would otherwise have lost continuity at the destruction. The extraction is real too: the reading refuses the one textually available discharge (study) and thereby keeps the obligation, and the institutions built on it, permanently outstanding. Tangled_rope rather than snare keeps the coordination credit visible; tangled_rope rather than piton records that concentrated beneficiaries exist and actively maintain the arrangement. The R5 interview leaves the founding problem contested: if it were dead while arrangements would still rearrange, the capture/zombie flag would fire; the parties genuinely dispute whether the problem is live, so the mismatch is not asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This story is one reading (performance_only) of the kernel sacrifice_obligation_continuity; what would the sibling readings change structurally?',
    'Compare against the sibling constraints: study_as_performance (study discharges the obligation, so the current generation leaves the victim set and extractiveness falls sharply), messianic_suspension (the obligation is dormant rather than violated, lowering the guilt component), archival_preservation (the law is not binding, removing normative extraction entirely).',
    'If study_as_performance were the operative reading, current_generation_observant would leave the victim set and the extractiveness estimate would fall by a large margin; the disagreement is located at the efficacy of study, the structural element the readings differ on.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'The kernel is read differently by different parties; this story instantiates only the performance_only reading.').

omega_variable(
    victim_set_boundary_consent,
    'Does the current generation count as a victim of the obligation when it affirms the obligation as devotion rather than experiencing it as a burden?',
    'Survey and ethnographic evidence on how the obligation is experienced (burden, guilt, meaning, identity) across the community, plus post-exit trajectories of those who leave.',
    'If it is experienced as constitutive devotion, directionality for the payer seats moves toward symmetric and effective extraction falls; if it is experienced as guilt without remedy, the target end is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_boundary_consent, empirical, 'Whether identity-locked participation is harm or freely affirmed identity.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression this reading exerts structural (doctrinal exclusion of rival readings, communal sanctions) or internalized (the obligation is carried as personal guilt)?',
    'Post-exit suppression trajectory: if guilt and ritual anxiety persist after leaving the community, the suppression is partly internalized; if they end with the departure and the social sanctions, it was structural.',
    'If internalized, effective suppression is higher than the structural measure suggests and the constraint is more extractive than the scalar indicates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression mechanism.').

omega_variable(
    cs_kernel_framing_underdetermination,
    'Is the kernel the written sacrificial commandment, the rabbinic interpretive tradition that administers it, or the enacted cult practice?',
    'Compare cs_structure classifications under each framing: fixed text with lineage authority, administered rule with extraction grounding, or practice-based tradition.',
    'Under the text framing, authority grounds in lineage and interpretation protects the kernel; under the administrative framing, authority grounds in extraction and the reading is a rent-preserving device. Whether the constraint is coordination-plus-extraction or extraction alone depends on the framing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_kernel_framing_underdetermination, conceptual, 'Which layer of the tradition counts as the kernel.').

omega_variable(
    restoration_counterfactual,
    'If the Temple were rebuilt, would the performance_only reading be vindicated and the extraction resolve, or would the institution find a new unfulfillable requirement?',
    'Observe communities where sacrificial practice has been partially restored or where a sanctuary exists (e.g. Samaritan Passover sacrifice), and see whether the obligation framework settles or reopens.',
    'If performance resolves the guilt, the extraction is transitional and the constraint is closer to a scaffold; if new conditions (purity, red heifer, priesthood) perpetuate unfulfillability, the extraction is structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(restoration_counterfactual, empirical, 'Whether fulfillment ends the extraction or relocates the barrier.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_continuity__performance_only, 0, 1950).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_continuity__performance_only, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sacr_tr_t300, sacrifice_obligation_continuity__performance_only, theater_ratio, 300, 0.28).
narrative_ontology:measurement(sacr_tr_t600, sacrifice_obligation_continuity__performance_only, theater_ratio, 600, 0.34).
narrative_ontology:measurement(sacr_tr_t1000, sacrifice_obligation_continuity__performance_only, theater_ratio, 1000, 0.39).
narrative_ontology:measurement(sacr_tr_t1400, sacrifice_obligation_continuity__performance_only, theater_ratio, 1400, 0.44).
narrative_ontology:measurement(sacr_tr_t1950, sacrifice_obligation_continuity__performance_only, theater_ratio, 1950, 0.48).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_continuity__performance_only, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(sacr_be_t300, sacrifice_obligation_continuity__performance_only, base_extractiveness, 300, 0.6).
narrative_ontology:measurement(sacr_be_t600, sacrifice_obligation_continuity__performance_only, base_extractiveness, 600, 0.65).
narrative_ontology:measurement(sacr_be_t1000, sacrifice_obligation_continuity__performance_only, base_extractiveness, 1000, 0.69).
narrative_ontology:measurement(sacr_be_t1400, sacrifice_obligation_continuity__performance_only, base_extractiveness, 1400, 0.71).
narrative_ontology:measurement(sacr_be_t1950, sacrifice_obligation_continuity__performance_only, base_extractiveness, 1950, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(sacr_su_t0, sacrifice_obligation_continuity__performance_only, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(sacr_su_t300, sacrifice_obligation_continuity__performance_only, suppression_requirement, 300, 0.54).
narrative_ontology:measurement(sacr_su_t600, sacrifice_obligation_continuity__performance_only, suppression_requirement, 600, 0.64).
narrative_ontology:measurement(sacr_su_t1000, sacrifice_obligation_continuity__performance_only, suppression_requirement, 1000, 0.7).
narrative_ontology:measurement(sacr_su_t1400, sacrifice_obligation_continuity__performance_only, suppression_requirement, 1400, 0.68).
narrative_ontology:measurement(sacr_su_t1950, sacrifice_obligation_continuity__performance_only, suppression_requirement, 1950, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_continuity__performance_only, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__performance_only, sacrifice_obligation_continuity__study_as_performance).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__performance_only, sacrifice_obligation_continuity__messianic_suspension).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__performance_only, sacrifice_obligation_continuity__archival_preservation).

% DUAL FORMULATION NOTE:
% Constraint family sacrifice_obligation_continuity: one kernel, four readings. performance_only asserts the obligation is in force and dischargeable only by performance (current generation in the victim set, high epsilon). study_as_performance asserts study discharges it (current generation largely out of the victim set, low epsilon). messianic_suspension asserts it is dormant pending restoration (moderate epsilon, guilt deferred). archival_preservation asserts it is no longer binding (minimal normative epsilon). The readings share the referent (the standing obligation) but differ on discharge, which changes the victim set and epsilon; they are linked as a family rather than merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
