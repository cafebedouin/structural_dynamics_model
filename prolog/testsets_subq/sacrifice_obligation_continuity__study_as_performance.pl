% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_continuity__study_as_performance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_continuity__study_as_performance, []).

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
 *   constraint_id: sacrifice_obligation_continuity__study_as_performance
 *   human_readable: Study of the Sacrificial Law as Fulfillment of the Commandment
 *   domain: religious_law/ritual_studies/textual_tradition
 *
 * SUMMARY:
 *   The sacrificial order has no altar, but the obligation it encodes is held
 *   to persist. On this reading, sustained study of the sacrificial law is
 *   itself the performance of the commandment: the one who engages the text
 *   of the offerings stands where the one who brought them stood. The
 *   constraint is the arrangement that carries that claim: a fixed text, a
 *   chain of authorized interpretation, and a community whose study is the
 *   operative service. Extraction is low because the fulfillment channel is a
 *   text that anyone who can read may enter; suppression is low because the
 *   practice is not coerced; theater is low because on this reading the study
 *   is the substance rather than a proxy for it. The interval runs from the
 *   early formulation of the doctrine to the consolidated classical era,
 *   indexed in transmission generations.
 *
 * KEY AGENTS:
 *   - students_of_sacrificial_law: primary beneficiary (moderate/mobile) â enter the discharge through textual engagement
 *   - rabbinic_interpretive_authority: agenda setter (institutional/identity_locked) â defines what counts as discharge and transmits the text
 *   - households_of_israel: beneficiary (moderate/constrained) â receive the continuity of the obligation and the merit of study maintained in their name
 *   - temple_cult_priesthood: structurally excluded (organized/constrained) â the hereditary altar service the obligation's language presumes, not the route by which it is now met
 *   - comparative_legal_historian: analytical observer (analytical/analytical) â sees the whole structure without being governed by it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_continuity__study_as_performance, 0.18).
domain_priors:suppression_score(sacrifice_obligation_continuity__study_as_performance, 0.22).
domain_priors:theater_ratio(sacrifice_obligation_continuity__study_as_performance, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__study_as_performance, extractiveness, 0.18).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__study_as_performance, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__study_as_performance, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__study_as_performance, accessibility_collapse, 0.34).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__study_as_performance, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_continuity__study_as_performance, rope).
narrative_ontology:human_readable(sacrifice_obligation_continuity__study_as_performance, "Study of the Sacrificial Law as Fulfillment of the Commandment").
narrative_ontology:topic_domain(sacrifice_obligation_continuity__study_as_performance, "religious_law/ritual_studies/textual_tradition").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_continuity__study_as_performance, '8f84dede-8c11-4d0a-9159-de37b8e23ec3').
narrative_ontology:cs_kernel_codification('8f84dede-8c11-4d0a-9159-de37b8e23ec3', fixed_text).
narrative_ontology:cs_authority_grounding('8f84dede-8c11-4d0a-9159-de37b8e23ec3', lineage).
narrative_ontology:cs_interpretation_layer_present('8f84dede-8c11-4d0a-9159-de37b8e23ec3').
narrative_ontology:cs_reading_relation('8f84dede-8c11-4d0a-9159-de37b8e23ec3', sacrifice_obligation_continuity__archival_preservation, forecloses).
narrative_ontology:cs_reading_relation('8f84dede-8c11-4d0a-9159-de37b8e23ec3', sacrifice_obligation_continuity__performance_only, influences).
narrative_ontology:cs_reading_relation('8f84dede-8c11-4d0a-9159-de37b8e23ec3', sacrifice_obligation_continuity__messianic_suspension, coexists_with).
narrative_ontology:cs_axiom('8f84dede-8c11-4d0a-9159-de37b8e23ec3', foundational, study_discharges_the_obligation).
narrative_ontology:cs_axiom_status(study_discharges_the_obligation, holdable).
narrative_ontology:cs_axiom_grounding('8f84dede-8c11-4d0a-9159-de37b8e23ec3', study_discharges_the_obligation, theological).
narrative_ontology:cs_axiom('8f84dede-8c11-4d0a-9159-de37b8e23ec3', foundational, obligation_persists_without_altar).
narrative_ontology:cs_axiom_status(obligation_persists_without_altar, holdable).
narrative_ontology:cs_axiom_grounding('8f84dede-8c11-4d0a-9159-de37b8e23ec3', obligation_persists_without_altar, deontological).
narrative_ontology:cs_reference_frame('8f84dede-8c11-4d0a-9159-de37b8e23ec3', continuous_cultic_service).
narrative_ontology:cs_drift_state('8f84dede-8c11-4d0a-9159-de37b8e23ec3', post_destruction_rabbinic_consolidation, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('8f84dede-8c11-4d0a-9159-de37b8e23ec3', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_continuity__study_as_performance, sacrifice_obligation_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__study_as_performance, students_of_sacrificial_law).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__study_as_performance, households_of_israel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Study the orders of the offering: the text of Leviticus, the commentary on it, and the legal reasoning that follows from it. On this arrangement their study is the operative service, so what they receive is the discharge of a commandment that has no altar to carry it, together with the standing of those who keep the text alive. Entry requires literacy and leisure but not lineage; leaving means returning to an obligation with no available channel.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__study_as_performance, students_of_sacrificial_law, beneficiary,
    moderate, biographical, mobile, regional).

% Determine what counts as study sufficient to discharge the obligation, which texts are canonical, and who is authorized to teach them. They transmit the law in a chain of teachers and disciples and carry the claim that textual engagement does what the altar once did. Their standing is inseparable from the doctrine they administer, so exiting is not a practical option even though the decision to reinterpret is formally theirs.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__study_as_performance, rabbinic_interpretive_authority, agenda_setter,
    institutional, generational, identity_locked, national).

% Support the study houses with money, food, and the leisure of the scholars, and hold that the merit of that study accrues to the whole community. Their own recitation of the sacrificial passages is a share of the discharge, but they cannot enter the reasoning directly: their access runs through the academy. Leaving would mean standing outside the only available way of discharging the obligation.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__study_as_performance, households_of_israel, beneficiary,
    moderate, biographical, constrained, local).

% The hereditary altar functionaries whose service the sacrificial law presumes. The route by which the obligation is now discharged runs through the text rather than the altar, so they hold their station and their ancestral duties without being the means by which the obligation is met. They can neither perform their former service nor set the criterion for what discharges it; their position is honored and non-operational.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__study_as_performance, temple_cult_priesthood, excluded,
    organized, generational, constrained, national).

% Studies how a community reassigns the performance of a cultic obligation to a textual practice and compares it with similar transfers in other traditions. Not seated in the obligation: neither discharges it nor pays for it. Has access to the texts, the institutional records, and the practitioners' own accounts, and can describe the arrangement without being governed by it.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__study_as_performance, comparative_legal_historian, observer,
    analytical, biographical, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared canonical text, a chain of authorized interpretation, and a common practice of study, so that a community bound to an obligation it can no longer perform physically still agrees on what discharges it and transmits the text intact across generations.
% TRANSFER_FUNCTION: Moves the standing and the merit of the altar service into the study house: material support (time, food, texts, teachers' upkeep) flows from households to the interpretive class, and discharge flows back to whoever studies, with the merit of the scholars' study held to accrue to the whole community.
% ABSENT_VOICES: The hereditary priesthood, whose service the sacrificial law presumes, is not seated in the fulfillment relation and has no route to reopen the altar; the unlettered household cannot enter the reasoning directly and is present only through the academy that studies on its behalf. Both would have something to say about who performs the service, and neither is in the room where the criterion is set.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, the obligation would stand unsatisfied with no available channel: the study houses would lose their authority to declare fulfillment, households would lose the merit they hold to be theirs, and the text would still be recited but with no claim on the obligation. The community's arrangements, not merely its opinions, are built on this constraint.
% FOUNDING_PROBLEM: The cultic service was centralized, hereditary, and tied to a single place. When it was interrupted, a community bound to an obligation it could no longer perform needed a way to keep discharging it and a reason to keep the text and its interpretation alive.
% FOUNDING_PROBLEM_CORROBORATION: The interpretive class attests both the problem and the solution from inside the benefiting structure, which is not corroboration. Outside that structure the historical record attests the problem (the cessation of the cult) and the persistence of sacrificial recitation in communal liturgy; no source outside the benefiting parties attests the solution, that study discharges the obligation. The strongest external statement available is that the community continued to behave as bound, which is consistent with the reading without establishing it.
narrative_ontology:disappearance_verdict(sacrifice_obligation_continuity__study_as_performance, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_continuity__study_as_performance, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_continuity__study_as_performance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_continuity__study_as_performance, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_continuity__study_as_performance, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_continuity__study_as_performance_tests).
:- end_tests(sacrifice_obligation_continuity__study_as_performance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The scores describe the arrangement's actual operation, not its aspiration. Extractiveness is low (0.10 at the start of the interval, 0.18 at its end): the fulfillment channel costs the studier time and the community the support of teachers and texts, but nothing is taken from the participant against their interest and the practice is voluntary. Suppression is low (0.22): the obligation is felt as binding and communal expectation is real, but no one is barred from leaving the practice. Theater ratio is low (0.15 at the end) and rises slowly as recitation formalizes: on this reading the study is the operative service, so most activity is functional rather than performative. Accessibility collapse is moderate (0.34): the cultic route is factually closed while the study route stays open to anyone with literacy and leisure. Resistance is moderate (0.30): the persistence of the obligation's cultic referent and the inertia of the older institution generate friction the study house must work around. The claimed type is rope because the arrangement addresses a real collective problem (continuing a common obligation whose physical vehicle is gone) with low coercive overhead and net benefit to participants; the metrics were authored independently of that claim.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge. The student experiences the arrangement as access: the obligation is discharged by what they already do. The household experiences it as continuity received at second hand, with material support flowing out and merit flowing back. The interpretive authority experiences it as stewardship under constraint: its standing is inseparable from the doctrine it transmits. The priesthood experiences the same arrangement as a station without operation. The engine computes per-seat classifications from power, exit, and directionality; this commentary only describes the asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   The students and households are declared beneficiaries: discharge flows to them without their running the arrangement, so their directionality sits near the beneficiary end. The interpretive authority administers the arrangement and is identity-locked to it: it is neither a target of extraction nor a free beneficiary, and its derived position should sit nearer the middle than either group. The priesthood is not declared a victim: this reading holds the obligation satisfied, so no party is paying through the structure; the priesthood's displacement is a seat-level cost without an extraction relation, and the engine reads that seat off the fallback for its power atom rather than off a victim declaration. No directionality overrides are authored because the beneficiary declarations already carry the structural relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate here is the sacrificial service. A modern observer might read the study practice as an atrophied ritual maintained after its function has gone, which would be a piton reading. The measures distinguish the two: theater ratio is low (0.15), extractiveness is low (0.18), and the participants are net beneficiaries rather than a diffuse set of payers with no concentrated beneficiary. If the study were merely performative maintenance, recitation without engagement would dominate and the theater ratio would climb well past 0.5; it does not. Conversely the arrangement is not a snare: there is no victim set, no suppression apparatus, and exit is available. The classification as coordination is therefore not a cover story for extraction, and the classification as live rather than atrophied rests on the theater measure rather than on the participants' own assurances. The receipt surface (gain_flow, fixing_cost) is deliberately unauthored: whether the gains are captured by the interpretive class or distributed to all studiers is exactly the open question carried by the interpretive_class_capture omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_fulfillment_vehicle,
    'Within the sacrifice_obligation_continuity kernel, is the obligation''s fulfillment vehicle textual engagement (the reading instantiated here), physical performance, suspension pending restoration, or cultural memory?',
    'Halakhic rulings on whether study discharges the sacrifice obligation when the altar is unavailable, read against the Talmudic sources that derive the equivalence from the text (''this is the law of the burnt offering'') and against the responsa literature that applies it.',
    'If textual engagement is not a fulfillment vehicle, this constraint''s beneficiary structure collapses (no one is discharged by study) and it reclassifies toward archival_preservation (memory without normative force) or performance_only (preparation). The sibling readings are separate constraints: performance_only, messianic_suspension, archival_preservation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_fulfillment_vehicle, conceptual, 'Which vehicle satisfies the continuing sacrifice obligation.').

omega_variable(
    interpretive_class_capture,
    'Does the low measured extractiveness understate a transfer of cultic authority to the interpretive class, or is the discharge genuinely distributed to everyone who studies?',
    'Compare access across social strata (literacy, text availability, fees) and check whether merit is held to accrue to the studier or to the institution that certifies the study.',
    'If authority capture dominates, the arrangement reclassifies toward tangled_rope with the supporting households as the paying seat; if discharge is genuinely distributed, the rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_class_capture, empirical, 'Whether the study doctrine distributes fulfillment or concentrates authority.').

omega_variable(
    study_quality_threshold,
    'Does textual engagement discharge the obligation regardless of comprehension, or only when the studier grasps the law''s rationale?',
    'Sources distinguishing recitation from understanding, and practitioners'' own accounts of what study accomplishes.',
    'If comprehension is required, accessibility collapse rises and the benefiting set narrows to the scholarly class; if mere engagement suffices, the low extractiveness and open access stand.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(study_quality_threshold, conceptual, 'Whether the discharge requires understanding or only engagement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_continuity__study_as_performance, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 0, 0.06).
narrative_ontology:measurement(sacr_tr_t10, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 10, 0.08).
narrative_ontology:measurement(sacr_tr_t20, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 20, 0.09).
narrative_ontology:measurement(sacr_tr_t30, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 30, 0.1).
narrative_ontology:measurement(sacr_tr_t40, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 40, 0.12).
narrative_ontology:measurement(sacr_tr_t50, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 50, 0.13).
narrative_ontology:measurement(sacr_tr_t60, sacrifice_obligation_continuity__study_as_performance, theater_ratio, 60, 0.15).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(sacr_be_t10, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 10, 0.12).
narrative_ontology:measurement(sacr_be_t20, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 20, 0.13).
narrative_ontology:measurement(sacr_be_t30, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 30, 0.15).
narrative_ontology:measurement(sacr_be_t40, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 40, 0.16).
narrative_ontology:measurement(sacr_be_t50, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 50, 0.17).
narrative_ontology:measurement(sacr_be_t60, sacrifice_obligation_continuity__study_as_performance, base_extractiveness, 60, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_obligation_continuity__study_as_performance, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_continuity__study_as_performance, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__study_as_performance, sacrifice_obligation_continuity__performance_only).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__study_as_performance, sacrifice_obligation_continuity__messianic_suspension).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__study_as_performance, sacrifice_obligation_continuity__archival_preservation).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
