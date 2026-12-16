% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_continuity__archival_preservation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_continuity__archival_preservation, []).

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
 *   constraint_id: sacrifice_obligation_continuity__archival_preservation
 *   human_readable: Sacrificial Corpus as Cultural Archive: Study Without Normative Force
 *   domain: religious/legal/textual
 *
 * SUMMARY:
 *   A normative corpus that once governed animal sacrifice survives in Jewish
 *   practice as a studied text: the sacrificial tractates are taught in
 *   seminaries and universities, recited in liturgy, exhibited in museums,
 *   and edited by scholars, without anyone being bound to perform them. This
 *   story models that arrangement as the archival_preservation reading of the
 *   sacrifice_obligation_continuity kernel: the obligation has exited
 *   constraint space, and what remains is a cultural-memory practice
 *   coordinating the transmission of a textual tradition. The agents are the
 *   institutions that administer the archive, the scholars and worshipers who
 *   draw meaning and livelihood from it, the funders who shape what is
 *   preserved, and the restorationist movements whose claim that the law
 *   still binds is not admitted to the conversation. The interval spans
 *   roughly seven decades of institutionalization, during which the archive
 *   became professionalized and musealized while its performative component
 *   grew faster than its extractive one.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_continuity__archival_preservation, 0.14).
domain_priors:suppression_score(sacrifice_obligation_continuity__archival_preservation, 0.1).
domain_priors:theater_ratio(sacrifice_obligation_continuity__archival_preservation, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__archival_preservation, extractiveness, 0.14).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__archival_preservation, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__archival_preservation, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__archival_preservation, accessibility_collapse, 0.22).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__archival_preservation, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_continuity__archival_preservation, rope).
narrative_ontology:human_readable(sacrifice_obligation_continuity__archival_preservation, "Sacrificial Corpus as Cultural Archive: Study Without Normative Force").
narrative_ontology:topic_domain(sacrifice_obligation_continuity__archival_preservation, "religious/legal/textual").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_continuity__archival_preservation, 'c6038536-9112-4fdf-947c-a818c507413f').
narrative_ontology:cs_kernel_codification('c6038536-9112-4fdf-947c-a818c507413f', fixed_text).
narrative_ontology:cs_authority_grounding('c6038536-9112-4fdf-947c-a818c507413f', expertise).
narrative_ontology:cs_interpretation_layer_present('c6038536-9112-4fdf-947c-a818c507413f').
narrative_ontology:cs_reading_relation('c6038536-9112-4fdf-947c-a818c507413f', sacrifice_obligation_continuity__study_as_performance, forecloses).
narrative_ontology:cs_reading_relation('c6038536-9112-4fdf-947c-a818c507413f', sacrifice_obligation_continuity__performance_only, influences).
narrative_ontology:cs_reading_relation('c6038536-9112-4fdf-947c-a818c507413f', sacrifice_obligation_continuity__messianic_suspension, coexists_with).
narrative_ontology:cs_axiom('c6038536-9112-4fdf-947c-a818c507413f', foundational, obligation_exits_constraint_space).
narrative_ontology:cs_axiom_status(obligation_exits_constraint_space, holdable).
narrative_ontology:cs_axiom_grounding('c6038536-9112-4fdf-947c-a818c507413f', obligation_exits_constraint_space, conventional).
narrative_ontology:cs_axiom('c6038536-9112-4fdf-947c-a818c507413f', secondary, memory_preservation_suffices_without_normative_claim).
narrative_ontology:cs_axiom_status(memory_preservation_suffices_without_normative_claim, holdable).
narrative_ontology:cs_axiom_grounding('c6038536-9112-4fdf-947c-a818c507413f', memory_preservation_suffices_without_normative_claim, instrumental).
narrative_ontology:cs_reference_frame('c6038536-9112-4fdf-947c-a818c507413f', study_as_cultural_memory_practice).
narrative_ontology:cs_drift_state('c6038536-9112-4fdf-947c-a818c507413f', contemporary_museal_academic_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c6038536-9112-4fdf-947c-a818c507413f', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_continuity__archival_preservation, sacrifice_obligation_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__archival_preservation, academic_jewish_studies).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__archival_preservation, liturgical_congregations).
narrative_ontology:constraint_vindicates(sacrifice_obligation_continuity__archival_preservation, historical_conditioning_of_ritual_law).
narrative_ontology:constraint_vindicates(sacrifice_obligation_continuity__archival_preservation, cultural_transmission_without_normative_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own the curricula, ordination standards, and manuscript libraries through which the sacrificial corpus is transmitted. Under the prevailing settlement they teach it as inherited literature and liturgical memory rather than as a code to be executed, and they decide which genres of engagement count as legitimate study. Their standing does not depend on the rite being performed; the unperformed rite keeps the text in their custody. Exit would mean ceding custody of the corpus to universities, museums, or restorationist groups.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, rabbinic_seminaries, agenda_setter,
    institutional, generational, constrained, global).

% Philologists, historians, and Talmudists in universities and research institutes who work on the sacrificial tractates, ancient Israelite cult, and their reception. They receive salaries, grants, chairs, journals, and students from the preserved corpus, and they can move between institutions and between religious and secular settings. Their work keeps the text legible across generations, and they are not bound by the norms the text once carried.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, academic_jewish_studies, beneficiary,
    organized, generational, mobile, global).

% Worshipers who recite the sacrificial passages in the daily and festival liturgy. They receive continuity, consolation, and communal identity from the recitation, and they pay dues, volunteer time, and maintain buildings to keep it going. Leaving means losing a dense social and liturgical world rather than escaping a legal burden, so exit is constrained even though no rite imposes one.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, liturgical_congregations, beneficiary,
    organized, biographical, constrained, national).

% Movements that hold the obligation to be live and prepare vessels, genealogies, and priestly training for its restoration. The prevailing settlement treats them as a curiosity inside the archive rather than as participants in its interpretation, and their claim that the law binds is not admitted to the scholarly-liturgical conversation. They are blocked less by the text than by political authority and by the institutions that administer the archive.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, temple_restoration_advocates, excluded,
    organized, generational, constrained, national).

% Family foundations, federations, and private donors who endow chairs, museums, digitization projects, and liturgical publishing. They shape which portions of the tradition are preserved, displayed, and taught, and they redirect their giving when priorities change. They collect prestige and influence rather than ritual authority, and they bear little cost from the arrangement.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, philanthropic_foundations, agenda_setter,
    powerful, generational, mobile, global).

% Researchers who compare how traditions handle a central rite that can no longer be performed: the Jewish sacrificial corpus, Vedic sacrifice in post-Vedic India, Shinto renewal rites, Catholic reinterpretation of the Mass. They neither collect from nor pay into the arrangement; they describe how the archive functions and whether preservation without obligation is stable across cases.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__archival_preservation, comparative_religion_scholars, observer,
    moderate, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_obligation_continuity__archival_preservation, rabbinic_seminaries).
narrative_ontology:fixing_cost_class(sacrifice_obligation_continuity__archival_preservation, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a normative text coherent and transmissible after its performative context disappears: it solves the problem of how a community can hold a law it no longer executes without either discarding the text or imposing it.
% TRANSFER_FUNCTION: Moves labor, attention, money, and interpretive authority from congregations, students, and donors to seminaries, universities, foundations, and heritage institutions, while moving the text itself across generations; no ritual obligation is transferred because none is declared.
% ABSENT_VOICES: Restorationist movements and communities for whom the sacrificial law remains binding would object that the archive has quietly replaced obligation with memory; the ancient performers are absent by historical distance. Restorationists are present in the polity but excluded from the interpretive conversation.
% DISAPPEARANCE_RATIONALE: The texts would survive in libraries, but the liturgical recitation, seminary curricula, scholarly fields, and funding structures organized around them would reorganize within a generation: worship would lose a core memory practice, seminaries would reallocate chairs, and restorationist movements would lose the archive they interpret against. No legal obligation would be violated because none is in force under this reading.
% FOUNDING_PROBLEM: After the sacrificial cult could no longer be performed, how does a community keep its central text alive without either pretending to perform it or abandoning it?
% FOUNDING_PROBLEM_CORROBORATION: The administering seminaries and congregations attest that memory-preservation is the live problem and that study solves it. Restorationist movements, outside the beneficiary set, attest instead that the founding problem is unmet performance, not memory. Historians of religion, also outside, note that the corpus remains a living liturgical object rather than a closed archive. The three seats agree the problem persists but not on what it is.
narrative_ontology:disappearance_verdict(sacrifice_obligation_continuity__archival_preservation, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_continuity__archival_preservation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_continuity__archival_preservation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_continuity__archival_preservation, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_continuity__archival_preservation, 0.14, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_continuity__archival_preservation_tests).
:- end_tests(sacrifice_obligation_continuity__archival_preservation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is rope: under this reading the arrangement solves a real transmission problem with little coercive overhead, and no party is coerced into study. Extractiveness is low (0.14 at the end) because the flows involved are institutional overhead (tuition, endowments, salaries), not a normative transfer: the arrangement no longer moves obligation from anyone. Suppression is lower still (0.10) because compliance is voluntary; the exclusion of restorationist readings is real but carried mostly by authority and access rather than force. Theater is moderate and rising (0.12 to 0.35): liturgical recitation, museum display, and reenactment preserve the text's visibility without testing its normative content, and a rising theater ratio is the piton-risk signal to watch. Accessibility collapse is low (0.22) because alternatives (perform, discard, study elsewhere, restore) remain available and only mildly disadvantaged; resistance is moderate (0.30) because traditionalists and restorationists actively dispute the no-normative-force settlement. Suppression is authored as a raw structural scalar and is not scaled by scope; only extractiveness is scaled by directionality and scope in the engine, and no override is needed because the beneficiary declarations already place the seats correctly. All temporal metrics share one grid (0 through 70 in steps of 10) so no series is backfilled from an end state.
 *
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story instantiates the archival_preservation reading of the sacrifice_obligation_continuity kernel. What would a sibling reading change structurally, and where is the disagreement located?',
    'Compile the sibling readings (study_as_performance, performance_only, messianic_suspension) against the same corpus and compare structural fields. The disagreement is located in the normative status assigned to study, not in the textual corpus, the liturgical practices, or the institutions that transmit them.',
    'If the readings differ only in the normative status of study, the family shares one base arrangement and classifications diverge through beneficiary and directionality structure. If a sibling assigns the corpus a different identity (study as actual performance), that sibling is a separate constraint with its own extractiveness rather than a variant of this one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel readings diverge structurally.').

omega_variable(
    archival_framing_authority_effect,
    'Is the settlement that sacrifice law is no longer binding a neutral description of cultural preservation, or does it redistribute interpretive authority toward the scholarly-rabbinic apparatus that administers the archive?',
    'Track resource flows (tuition, endowments, chairs) and decision rights before and after the settlement; test whether excluded restorationist or lay readings lose access to the corpus rather than merely disagreeing with it.',
    'If the settlement entrenches authority, this reading''s low extractiveness understates extraction at the agenda-setting level and the constraint is better modeled as a tangled rope with the seminaries as asymmetric beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(archival_framing_authority_effect, conceptual, 'Whether the non-binding settlement is neutral preservation or authority redistribution.').

omega_variable(
    exclusion_mechanism_structural_or_internalized,
    'Is the exclusion of restorationist readings from the interpretive conversation produced by structural barriers (funding, halakhic authority, political control of contested sites) or by internalized acceptance of the majority framing?',
    'Compare resources and access available to restorationist groups across polities, and observe whether exclusion persists when funding or political control changes.',
    'If exclusion is mostly structural, suppression is higher than the authored scalar suggests and seat divergence for excluded stakeholders is larger; if internalized, the arrangement''s stability does not depend on active enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_mechanism_structural_or_internalized, empirical, 'Structural versus internalized exclusion of restorationist readings.').

omega_variable(
    zero_extraction_feasibility,
    'Can an archival practice carry zero normative extraction, or does preservation always carry residual authority effects that make the low-extractiveness claim optimistic?',
    'Long-run measurement of institutional overhead and exit costs for participants; comparison with other post-ritual archives (Vedic sacrifice, Shinto rites, Catholic liturgy).',
    'If residual extraction is substantial, the claimed type is wrong and the constraint sits closer to tangled rope or piton; if negligible, the claim stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(zero_extraction_feasibility, empirical, 'Whether preservation without normative extraction is achievable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_continuity__archival_preservation, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 0, 0.12).
narrative_ontology:measurement(sacr_tr_t10, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 10, 0.15).
narrative_ontology:measurement(sacr_tr_t20, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 20, 0.19).
narrative_ontology:measurement(sacr_tr_t30, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 30, 0.23).
narrative_ontology:measurement(sacr_tr_t40, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 40, 0.27).
narrative_ontology:measurement(sacr_tr_t50, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 50, 0.3).
narrative_ontology:measurement(sacr_tr_t60, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 60, 0.33).
narrative_ontology:measurement(sacr_tr_t70, sacrifice_obligation_continuity__archival_preservation, theater_ratio, 70, 0.35).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 0, 0.06).
narrative_ontology:measurement(sacr_be_t10, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 10, 0.07).
narrative_ontology:measurement(sacr_be_t20, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 20, 0.09).
narrative_ontology:measurement(sacr_be_t30, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 30, 0.1).
narrative_ontology:measurement(sacr_be_t40, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 40, 0.11).
narrative_ontology:measurement(sacr_be_t50, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 50, 0.12).
narrative_ontology:measurement(sacr_be_t60, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 60, 0.13).
narrative_ontology:measurement(sacr_be_t70, sacrifice_obligation_continuity__archival_preservation, base_extractiveness, 70, 0.14).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_obligation_continuity__archival_preservation, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_continuity__archival_preservation, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__archival_preservation, sacrifice_obligation_continuity__study_as_performance).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__archival_preservation, sacrifice_obligation_continuity__performance_only).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__archival_preservation, sacrifice_obligation_continuity__messianic_suspension).

% DUAL FORMULATION NOTE:
% These are sibling readings of the same kernel, not a decomposition of one claim into different observables: the archival reading treats study as cultural memory without normative force, while the siblings assign study a normative role (fulfillment, preparation, or readiness). The archive supplies the corpus, the liturgical forms, and the institutional legitimacy terrain that every sibling interprets against, which is why this reading is declared upstream in the network even where its normative conclusions are downstream of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
