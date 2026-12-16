% ============================================================================
% CONSTRAINT STORY: kodashim_commandment_status__study_as_performance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_commandment_status__study_as_performance, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: kodashim_commandment_status__study_as_performance
 *   human_readable: Study of the Sacrificial Order as Commandment Performance
 *   domain: religious/halakhic/commitment_system
 *
 * SUMMARY:
 *   This constraint is the halakhic arrangement that treats intellectual
 *   engagement with the laws of the sacrificial order as the performance of
 *   the commandment itself, a principle articulated in the Talmud (Menachot
 *   110a) and elaborated across the tradition: one who engages the law of the
 *   burnt-offering is credited as having offered it. The arrangement does
 *   more than console a community for a lost rite; it assigns full
 *   commandment-force to study and keeps the kernel occupied while the altar
 *   is absent. Its operation has several parts: the legal corpus is
 *   maintained and interpreted, practitioners acquire merit and standing, the
 *   community receives continuity and funds the institutions, and the
 *   interpretive class administers the definition of what counts as study.
 *   The authored claim is rope - a coordination solution to the problem of
 *   sustaining a normative system whose central act is unavailable - while
 *   the metrics describe the arrangement's actual operation, including
 *   genuine interpretive labor, a moderate representational component, and a
 *   modest concentration of authority.
 *
 * KEY AGENTS:
 *   - rabbinic_decisors: agenda setter ([institutional]/[constrained]) - formulates, transmits, and adjudicates the principle; institutional authority accrues here
 *   - kodashim_students: primary beneficiary ([moderate]/[constrained]) - acquire merit, mastery, and communal standing through study
 *   - observant_jewish_community: beneficiary and material supporter ([organized]/[constrained]) - receives continuity and shared merit; funds the institutions
 *   - women_excluded_from_talmudic_study: excluded seat ([powerless]/[constrained]) - would have something to say but is not in the conversation
 *   - comparative_religion_scholars: analytical observer ([analytical]/[analytical]) - studies the arrangement from outside without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_commandment_status__study_as_performance, 0.18).
domain_priors:suppression_score(kodashim_commandment_status__study_as_performance, 0.15).
domain_priors:theater_ratio(kodashim_commandment_status__study_as_performance, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__study_as_performance, extractiveness, 0.18).
narrative_ontology:constraint_metric(kodashim_commandment_status__study_as_performance, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(kodashim_commandment_status__study_as_performance, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__study_as_performance, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(kodashim_commandment_status__study_as_performance, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_commandment_status__study_as_performance, rope).
narrative_ontology:human_readable(kodashim_commandment_status__study_as_performance, "Study of the Sacrificial Order as Commandment Performance").
narrative_ontology:topic_domain(kodashim_commandment_status__study_as_performance, "religious/halakhic/commitment_system").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_commandment_status__study_as_performance, '88c12bd3-eb3a-4a1b-b869-6fadd4719b16').
narrative_ontology:cs_kernel_codification('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', fixed_text).
narrative_ontology:cs_authority_grounding('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', lineage).
narrative_ontology:cs_interpretation_layer_present('88c12bd3-eb3a-4a1b-b869-6fadd4719b16').
narrative_ontology:cs_reading_relation('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', kodashim_commandment_status__performance_only, forecloses).
narrative_ontology:cs_reading_relation('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', kodashim_commandment_status__messianic_deferral, influences).
narrative_ontology:cs_axiom('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', foundational, study_is_the_performance).
narrative_ontology:cs_axiom_status(study_is_the_performance, holdable).
narrative_ontology:cs_axiom_grounding('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', study_is_the_performance, theological).
narrative_ontology:cs_axiom('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', secondary, kernel_occupied_without_altar).
narrative_ontology:cs_axiom_status(kernel_occupied_without_altar, holdable).
narrative_ontology:cs_axiom_grounding('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', kernel_occupied_without_altar, conventional).
narrative_ontology:cs_reference_frame('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', study_as_avodah).
narrative_ontology:cs_drift_state('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', contemporary_secular_critical_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('88c12bd3-eb3a-4a1b-b869-6fadd4719b16', '').
narrative_ontology:cs_kernel_id(kodashim_commandment_status__study_as_performance, kodashim_commandment_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__study_as_performance, kodashim_students).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__study_as_performance, observant_jewish_community).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__study_as_performance, rabbinic_decisors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(kodashim_commandment_status__study_as_performance, observant_jewish_community).
narrative_ontology:constraint_vindicates(kodashim_commandment_status__study_as_performance, study_as_avodah_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Formulate, transmit, and adjudicate the principle that engaging the sacrificial laws counts as their performance. They define the curriculum that determines what counts as study, settle disputes about its scope, and administer the institutions through which the merit is distributed. Deference, communal support, and authority flow to them as administrators of the arrangement, and they carry the cost of maintaining an interpretive chain they cannot step outside without ceasing to hold office.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__study_as_performance, rabbinic_decisors, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_commandment_status__study_as_performance, rabbinic_decisors, beneficiary).

% Spend years mastering the order of sacrifices, acquiring legal expertise, communal standing, and the merit the principle assigns to their engagement. The arrangement gives their intellectual labor the standing of an offering. They can change topics or leave the study house, but the merit economy and the identity they have invested in do not transfer to another setting.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__study_as_performance, kodashim_students, beneficiary,
    moderate, biographical, constrained, global).

% Receives continuity, liturgy, and a share in the merit the study generates, and sustains the institutions through donations, communal levies, and deference. It bears the material cost of the arrangement and depends on the scholars for access to the performance route. Leaving means abandoning the normative world the arrangement holds together.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__study_as_performance, observant_jewish_community, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_commandment_status__study_as_performance, observant_jewish_community, payer).

% Are obligated in the commandments but, in the traditional institutions that administer this reading, are not admitted to the talmudic curriculum in which the performance is located. They would have something to say about a performance route defined by gatekeepers who exclude them; they are not in the conversation that defines it. The exclusion is enforced by the same institutions that distribute the merit.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__study_as_performance, women_excluded_from_talmudic_study, excluded,
    powerless, biographical, constrained, global).

% Study the arrangement from outside, comparing it with substitution and ritual-compensation practices in other traditions and with theories of how normative systems persist without their central institutions. They collect neither merit nor material support from it; their access is interpretive, and their findings feed the story's unresolved questions rather than the practice.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__study_as_performance, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_commandment_status__study_as_performance, rabbinic_decisors).
narrative_ontology:fixing_cost_class(kodashim_commandment_status__study_as_performance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains the sacrificial commandment as a live normative object during the Temple's absence: it keeps the legal corpus interpreted and transmitted, sustains practitioners' orientation toward the Temple service, and gives a dispersed community a shared, actionable definition of what fulfilling the commandment means now.
% TRANSFER_FUNCTION: Converts study labor into commandment-fulfillment merit, and channels communal resources, deference, and authority toward the institutions and scholars that administer the conversion; the community receives continuity and a share in the merit in return.
% ABSENT_VOICES: Those who hold that the commandment cannot be fulfilled without the altar would object that study is not the offering; they are outside this reading's conversation because its premise already treats the kernel as occupied. Also absent are those barred from the study curriculum by institutional gatekeeping, and the unlearned who depend on vicarious merit without access to the performative route; the conversation is conducted by the scholarly class that defines it.
% DISAPPEARANCE_RATIONALE: If the principle vanished overnight, the order of Kodashim would lose its status as performative engagement: study institutions would reorganize, the merit economy around them would shift, communal funding and deference would be reallocated, and the commandment would revert to an unoccupied or deferred sense. The sacrificial rite itself would not change (there is still no altar), but the normative world organized around it would rearrange.
% FOUNDING_PROBLEM: The Temple's destruction left a central, textually elaborated commandment without its performative vehicle; the tradition needed a way to keep the commandment active, the corpus transmitted, and a dispersed community oriented to a service it could not enact.
% FOUNDING_PROBLEM_CORROBORATION: The Talmudic formulation itself and the continuing practice of the study houses attest the problem. Independent attestation that the problem is real comes from the historical record of the Temple's absence and from observers outside the benefiting set - historians of Judaism and comparative scholars - who describe the study-substitution as a response to that absence. No source outside the tradition attests that study literally performs the offering; that claim rests on the tradition's own authority.
narrative_ontology:disappearance_verdict(kodashim_commandment_status__study_as_performance, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_commandment_status__study_as_performance, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_commandment_status__study_as_performance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_commandment_status__study_as_performance, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_commandment_status__study_as_performance, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_commandment_status__study_as_performance_tests).
:- end_tests(kodashim_commandment_status__study_as_performance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.18) because participants study willingly, communal support is largely voluntary, and the merit the tradition assigns is not zero-sum; the residual extraction is the authority and material support that accrue to those who administer the definition of study. Suppression is low (0.15): the principle is normative rather than coercive, and alternatives - neglect of study, or other construals of the commandment's status - remain available, even though the halakhic frame is authoritative for insiders. Theater ratio is moderate (0.35): the study of inapplicable sacrifice law is partly representational, but the legal analysis is genuine and the corpus is actually used. Accessibility collapse (0.30) is doctrinal rather than infrastructural, and resistance (0.30) comes from rival construals of the commandment's status and from critical scholarship. Claim and metrics are authored independently; the engine computes seat types from these structures. The measurement grid is shared across both tracked metrics and spans a fifty-year interval of institutional expansion and digital dissemination; the final values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally rather than in their nominal power. From the student's seat the arrangement is a live performance route with real merit; from the community's seat it is continuity received at a material price; from the decisor's seat it is stewardship that constitutes authority; from the excluded seat it is a closed door administered by others; from the comparative scholar's seat it is a post-destruction substitution with a long comparative history. The engine derives each seat's directionality from beneficiary/victim declarations and exit options, so the same principle can sit on the beneficiary side for the student and nearer the symmetric point for the community that funds it.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations pull d toward the beneficiary end for the seats that collect from the arrangement: kodashim_students (merit and standing), observant_jewish_community (continuity and shared merit), and rabbinic_decisors (interpretive authority and communal support). No victims are declared: the reading's structural delta holds that the performance gap harms no one, and no agent's situation in this story establishes a victim of the arrangement. The excluded seat is neither beneficiary nor victim; it is recorded on the stakeholder surface and routed to the exclusion omega rather than into d. The community's material support is the one asymmetric cost, so the organized atom is overridden to 0.40 (near symmetric) - without the override a purely beneficiary derivation would understate what it bears. No other override is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy asks whether the arrangement's mandate has outlived its function. The founding problem - the absence of the performative vehicle - is still live, so the arrangement is not obviously mandatrophic. The real risk runs the other way: if study earns only merit and does not fulfill the commandment, the arrangement's mandate is a compensation that could persist by inertia long after its claim lost force, which is exactly the persistence question recorded in the study-versus-fulfillment omega. Classifying the arrangement as rope rather than snare prevents the inverse error of reading an interpretive coordination practice as pure extraction merely because authority accrues to its administrators. The mandatrophy_resolved flag is not set because the mandate has not been shown to outlive its problem.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'The kernel kodashim_commandment_status persists as a commitment that different parties read differently: is the sacrificial commandment fulfilled through study (this reading), suspended as a husk without the altar (sibling reading performance_only), or preserved in deferral for messianic restoration (sibling reading messianic_deferral)? This story instantiates only the study_as_performance reading.',
    'Close reading of the Talmudic sources (Menachot 110a and parallels), the medieval and modern halakhic literature for and against the substitution claim, and comparison of the practices each reading licenses.',
    'If performance_only is correct, this constraint is a compensatory ritual rather than a performance, and its theater ratio and extractiveness rise; if messianic_deferral is correct, the commandment''s force is readiness rather than fulfillment, changing the beneficiary set toward the restoration project.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which reading of the kernel''s status is correct is not settled by the available evidence; this story is one reading.').

omega_variable(
    study_substitution_or_fulfillment,
    'Does studying the sacrificial laws fulfill the commandment itself, or does it earn merit in the absence of performance while the commandment remains unperformed?',
    'Analysis of the tradition''s own distinction between ''as if he offered'' (substitution or credit) and actual fulfillment; examination of whether the principle is grounded in a scriptural verse''s plain sense or in rabbinic enactment.',
    'If it is only merit, the arrangement is a compensation mechanism with a larger performance gap, raising the theater ratio and making the claim of zero performance-gap extraction less secure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(study_substitution_or_fulfillment, conceptual, 'Whether study is performance or credit for non-performance.').

omega_variable(
    authority_concentration_effect,
    'Does the arrangement concentrate interpretive authority and communal resources in the scholarly class that administers it, rather than distributing its benefits broadly?',
    'Empirical study of communal funding, honors, and decision rights across study institutions; comparison with communities that administer study differently.',
    'If concentrated, the directionality of the community seat rises toward the target end and the extraction reading increases; if distributed, the coordination reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_concentration_effect, empirical, 'Whether study-as-performance is a coordination mechanism or an authority-concentration device.').

omega_variable(
    exclusion_from_the_performance_route,
    'Do those institutionally barred from the talmudic curriculum (notably women in traditional settings) bear a cost that the reading''s account of an empty victim set misses, and is that cost attributable to this constraint or to the surrounding halakhic institutions?',
    'Separate the principle (study counts as performance) from the gatekeeping institutions that determine who may study; examine whether a reading that admits all obligated persons to the study route changes the victim set.',
    'If attributable, the victim set becomes non-empty and the constraint moves toward tangled rope; if it belongs to the surrounding institutions, this constraint''s victim set stays empty and the exclusion is recorded as a contextual fact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_from_the_performance_route, conceptual, 'Whether exclusion from study is a cost of this constraint or of adjacent institutions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_commandment_status__study_as_performance, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_commandment_status__study_as_performance, theater_ratio, 0, 0.24).
narrative_ontology:measurement(koda_tr_t10, kodashim_commandment_status__study_as_performance, theater_ratio, 10, 0.27).
narrative_ontology:measurement(koda_tr_t20, kodashim_commandment_status__study_as_performance, theater_ratio, 20, 0.29).
narrative_ontology:measurement(koda_tr_t30, kodashim_commandment_status__study_as_performance, theater_ratio, 30, 0.32).
narrative_ontology:measurement(koda_tr_t40, kodashim_commandment_status__study_as_performance, theater_ratio, 40, 0.34).
narrative_ontology:measurement(koda_tr_t50, kodashim_commandment_status__study_as_performance, theater_ratio, 50, 0.35).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_commandment_status__study_as_performance, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(koda_be_t10, kodashim_commandment_status__study_as_performance, base_extractiveness, 10, 0.12).
narrative_ontology:measurement(koda_be_t20, kodashim_commandment_status__study_as_performance, base_extractiveness, 20, 0.13).
narrative_ontology:measurement(koda_be_t30, kodashim_commandment_status__study_as_performance, base_extractiveness, 30, 0.15).
narrative_ontology:measurement(koda_be_t40, kodashim_commandment_status__study_as_performance, base_extractiveness, 40, 0.17).
narrative_ontology:measurement(koda_be_t50, kodashim_commandment_status__study_as_performance, base_extractiveness, 50, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(kodashim_commandment_status__study_as_performance, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_commandment_status__study_as_performance, identity_coordination).
narrative_ontology:affects_constraint(kodashim_commandment_status__study_as_performance, kodashim_commandment_status__performance_only).
narrative_ontology:affects_constraint(kodashim_commandment_status__study_as_performance, kodashim_commandment_status__messianic_deferral).

% DUAL FORMULATION NOTE:
% Decomposition of the kodashim_commandment_status kernel: each reading is a separate constraint with its own extractiveness, beneficiary structure, and stakeholder surface. Edges link the readings for contamination-propagation analysis; they do not merge their classifications.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(kodashim_commandment_status__study_as_performance, organized, 0.4).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
