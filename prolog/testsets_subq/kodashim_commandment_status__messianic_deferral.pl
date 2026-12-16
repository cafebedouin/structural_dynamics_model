% ============================================================================
% CONSTRAINT STORY: kodashim_commandment_status__messianic_deferral
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_commandment_status__messianic_deferral, []).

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
 *   constraint_id: kodashim_commandment_status__messianic_deferral
 *   human_readable: Deferred Sacrificial Commandment Maintained Through Study
 *   domain: religious/halakhic/commitment_system
 *
 * SUMMARY:
 *   The destruction of the Temple in 70 CE left the sacrificial commandments
 *   unperformable, yet the halakhic community did not declare them void.
 *   Under this reading, the commandment is temporally suspended but not
 *   obsolete: the obligation persists in deferred form, and the study of the
 *   sacrificial laws maintains the readiness of the community, the corpus,
 *   and the priestly personnel for restoration. The standing arrangement
 *   under contest is the post-destruction order in which rabbinic authority
 *   administers a suspended commandment, households fund the study of laws
 *   they cannot perform, and restoration preparations draw legitimacy from
 *   the readiness frame. Extractiveness is assessed for that arrangement as
 *   this reading sees it, not for the restored order it anticipates.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: agenda setter (institutional/constrained) â adjudicates the suspended status and administers the study apparatus
 *   - kodashim_students: beneficiary and secondary payer (moderate/constrained) â master the laws, receive support, bear opportunity cost
 *   - observant_households: payer (moderate/constrained) â fund the institutions and subordinate present needs to deferred preparation
 *   - temple_restoration_activists: beneficiary (organized/mobile) â convert the readiness frame into concrete preparation projects
 *   - women_excluded_from_priestly_service: payer and excluded (powerless/trapped) â live under the obligations with no adjudicating seat
 *   - academic_historians_of_judaism: analytical observer (analytical/analytical) â document the formation and drift of the suspension doctrine
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_commandment_status__messianic_deferral, 0.42).
domain_priors:suppression_score(kodashim_commandment_status__messianic_deferral, 0.35).
domain_priors:theater_ratio(kodashim_commandment_status__messianic_deferral, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__messianic_deferral, extractiveness, 0.42).
narrative_ontology:constraint_metric(kodashim_commandment_status__messianic_deferral, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(kodashim_commandment_status__messianic_deferral, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_commandment_status__messianic_deferral, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(kodashim_commandment_status__messianic_deferral, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_commandment_status__messianic_deferral, tangled_rope).
narrative_ontology:human_readable(kodashim_commandment_status__messianic_deferral, "Deferred Sacrificial Commandment Maintained Through Study").
narrative_ontology:topic_domain(kodashim_commandment_status__messianic_deferral, "religious/halakhic/commitment_system").

domain_priors:requires_active_enforcement(kodashim_commandment_status__messianic_deferral).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_commandment_status__messianic_deferral, '64a8d712-561e-4de7-a666-07bdee5fc721').
narrative_ontology:cs_kernel_codification('64a8d712-561e-4de7-a666-07bdee5fc721', fixed_text).
narrative_ontology:cs_authority_grounding('64a8d712-561e-4de7-a666-07bdee5fc721', lineage).
narrative_ontology:cs_interpretation_layer_present('64a8d712-561e-4de7-a666-07bdee5fc721').
narrative_ontology:cs_reading_relation('64a8d712-561e-4de7-a666-07bdee5fc721', kodashim_commandment_status__study_as_performance, coexists_with).
narrative_ontology:cs_reading_relation('64a8d712-561e-4de7-a666-07bdee5fc721', kodashim_commandment_status__performance_only, forecloses).
narrative_ontology:cs_axiom('64a8d712-561e-4de7-a666-07bdee5fc721', foundational, suspension_is_temporal_not_revocation).
narrative_ontology:cs_axiom_status(suspension_is_temporal_not_revocation, holdable).
narrative_ontology:cs_axiom_grounding('64a8d712-561e-4de7-a666-07bdee5fc721', suspension_is_temporal_not_revocation, theological).
narrative_ontology:cs_axiom('64a8d712-561e-4de7-a666-07bdee5fc721', foundational, study_is_restoration_readiness).
narrative_ontology:cs_axiom_status(study_is_restoration_readiness, holdable).
narrative_ontology:cs_axiom_grounding('64a8d712-561e-4de7-a666-07bdee5fc721', study_is_restoration_readiness, instrumental).
narrative_ontology:cs_reference_frame('64a8d712-561e-4de7-a666-07bdee5fc721', deferred_obligation_awaiting_restoration).
narrative_ontology:cs_drift_state('64a8d712-561e-4de7-a666-07bdee5fc721', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('64a8d712-561e-4de7-a666-07bdee5fc721', '').
narrative_ontology:cs_kernel_id(kodashim_commandment_status__messianic_deferral, kodashim_commandment_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__messianic_deferral, rabbinic_authorities).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__messianic_deferral, kodashim_students).
narrative_ontology:constraint_beneficiary(kodashim_commandment_status__messianic_deferral, temple_restoration_activists).
narrative_ontology:constraint_victim(kodashim_commandment_status__messianic_deferral, observant_households).
narrative_ontology:constraint_victim(kodashim_commandment_status__messianic_deferral, women_excluded_from_priestly_service).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(kodashim_commandment_status__messianic_deferral, kodashim_students).
narrative_ontology:constraint_vindicates(kodashim_commandment_status__messianic_deferral, sacrificial_restoration_promise).
narrative_ontology:constraint_vindicates(kodashim_commandment_status__messianic_deferral, priestly_covenant_perpetuity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Settles the status of the sacrificial laws in the absence of the Temple: which remain in force, which are studied, which wait. Administers the academies and courts that teach and adjudicate them. Holds jurisdiction that would be void if the commandment were declared obsolete, and cannot declare the order dead without dissolving its own office.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Spend years mastering the laws of sacrifices, Temple service, and ritual purity. Receive stipends, status, and communal support while giving up earning years and other study. Their mastery has value only if the order is restorable, so they are invested in the deferral reading, and they often staff restoration preparations.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, kodashim_students, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(kodashim_commandment_status__messianic_deferral, kodashim_students, payer).

% Fund the academies through tithes and donations, raise children inside the regime of the suspended commandment, and orient family life toward a future they will not see. Their daily obligations are real while the central rite is unavailable. Leaving the community would cost them their family and social world.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, observant_households, payer,
    moderate, biographical, constrained, national).

% Prepare concrete restoration: priestly genealogical records, ritual vessels, red heifer projects, training for service. Draw legitimacy and recruits from the claim that the commandment is not obsolete and that preparation is meaningful. They are controversial inside the community as well as outside it, and they depend on a rabbinic establishment that often keeps them at arm's length.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, temple_restoration_activists, beneficiary,
    organized, generational, mobile, national).

% Have no part in the Temple service in the inherited order; their share in the sacrificial laws is study and household observance rather than service. A restored order would reproduce an auxiliary role. They have no seat in the bodies that adjudicate the status of the commandment or the shape of restoration, while they live inside the obligations it imposes.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, women_excluded_from_priestly_service, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(kodashim_commandment_status__messianic_deferral, women_excluded_from_priestly_service, excluded).

% Study how the suspension doctrine formed and changed: the shift from sacrifice to prayer and study, the codification of the deferred-obligation frame, the modern denominational split, and the emergence of restoration movements. They document the constructedness of what presents itself as a fixed transmission, and they hold no authority within the community.
narrative_ontology:constraint_stakeholder(kodashim_commandment_status__messianic_deferral, academic_historians_of_judaism, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_commandment_status__messianic_deferral, rabbinic_authorities).
narrative_ontology:fixing_cost_class(kodashim_commandment_status__messianic_deferral, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits the sacrificial legal corpus, the priestly genealogies, and the community's shared normative order during a period when performance is impossible, so that the order remains reconstructible and the community remains one body across exile.
% TRANSFER_FUNCTION: Moves time, money, attention, and status from observant households and present-oriented communal needs to study institutions, rabbinic courts, and restoration projects, in exchange for identity continuity and deferred readiness.
% ABSENT_VOICES: Women excluded from the Temple service would object that a restored order assigns them an auxiliary role and that deferral shields the exclusion from challenge; present-generation dependents whose welfare is subordinated to institutional study would object that the readiness claim is unfalsifiable; the performance_only community would object that readiness sustains institutions on an empty commandment. None of these sits in the bodies that adjudicate the status of the commandment.
% DISAPPEARANCE_RATIONALE: If the deferred-obligation frame vanished overnight, the study institutions, the restoration movements, the priestly-descent apparatus, and rabbinic jurisdiction over Kodashim would reorganize around a different account of the commandment, and households would reallocate their resources. The sacrifices would not thereby be performed, but the normative world organized around their deferral would rearrange.
% FOUNDING_PROBLEM: The destruction of the Temple made the central commandment unperformable while the community still held it as divinely commanded; a framework was needed to preserve the corpus and the community's integrity without either declaring the commandment void or pretending it was being fulfilled.
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of Judaism attest that corpus preservation succeeded and that restoration expectation was institutionalized across the exile; the performance_only community attests that the original problem is settled and the arrangement now serves institutional continuity; the excluded seats attest that the solution was purchased with their costs. The benefiting study institutions attest the problem is still live. Outside the benefiting parties, the corroboration is split between solved and still-live.
narrative_ontology:disappearance_verdict(kodashim_commandment_status__messianic_deferral, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_commandment_status__messianic_deferral, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_commandment_status__messianic_deferral, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_commandment_status__messianic_deferral, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_commandment_status__messianic_deferral, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_commandment_status__messianic_deferral_tests).
:- end_tests(kodashim_commandment_status__messianic_deferral_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42): the arrangement delivers a real normative world and identity to its participants, but funding burdens, opportunity costs, and the exclusion of present needs from adjudication are real transfers, and the extractiveness series rises as the modern economy raises the opportunity cost of study. Suppression peaks in the medieval autonomous community (0.58 around 1000, when excommunication and communal courts were enforceable) and declines with emancipation and voluntary affiliation to 0.35. Theater rises from 0.12 at the destruction to 0.40 today: after two millennia without restoration, part of the readiness activity functions as identity maintenance rather than preparation. Accessibility collapse (0.48) is partial: exits exist but are costly. Resistance (0.28) is modest and mostly external. Coordination type is identity_coordination rather than enforcement_mechanism because the binding force in the contemporary period is membership and identity, not state coercion. All three series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the rabbinic seat the arrangement is stewardship of a corpus and a community. From the householder seat it is a standing claim on present resources against an unrealized future. From the excluded seat it is a deferral that protects an unequal order from challenge. From the student seat it is a livelihood and a source of status as much as a preparation. The engine computes these differences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the arrangement: rabbinic authorities (jurisdiction and resources), kodashim students (status, stipends, mastery), and restoration activists (legitimacy and recruits). Targets are the seats that bear its costs: observant households (funding, opportunity cost, constrained exit) and women excluded from the priestly service (trapped, no adjudicating seat). The institutional override raises rabbinic authorities from the pure-beneficiary floor to 0.3 because their authority depends on the deferral persisting and they carry an unrealizable mandate; derivation from beneficiary plus constrained exit alone would place them near 0.1 and misstate the capture.
 *
 * MANDATROPHY ANALYSIS:
 *   The readiness mandate may have outlived part of its function: the corpus-preservation problem is largely solved, the restoration has not occurred, and a share of the activity is institutional maintenance. But the mandate is not merely theatrical: the corpus, the genealogies, and the legal apparatus are real and reproducible. The tangled rope claim prevents two errors: reading the study alone as pure rope (missing the asymmetric funding and the exclusion) and reading the institutional benefits alone as pure snare (missing the genuine coordination that keeps a normative world intact). Whether the mandate is mandatrophic is routed to the readiness_falsifiability omega rather than settled by a metric.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (messianic_deferral) of the kernel kodashim_commandment_status; where is the disagreement with the sibling readings located structurally, and what would change if another reading were adopted?',
    'Hold the kernel fixed and compare readings on the same structural elements: the residual obligation after suspension, the function assigned to study, and the beneficiary and victim sets. Each reading declares a different residual (none, present fulfillment, deferred preparation).',
    'Adopting performance_only would empty the residual obligation and remove present-generation subordination from the victim set; adopting study_as_performance would relocate the beneficiary to the study community and lower extractiveness by denying the deferral cost. This reading''s extractiveness and victim set are conditional on the deferred-preparation account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel''s readings structurally disagree and what each reading changes.').

omega_variable(
    readiness_falsifiability,
    'Does study actually maintain readiness for restoration, or does it preserve knowledge and institutional continuity while the readiness claim remains unfalsifiable?',
    'Compare communities with intensive kodashim study against those without on independently measurable restoration capacity (priestly genealogical records, trained personnel, ritual-vessel production, adjudicated readiness of the relevant laws) and on the stated function of study in their own institutions.',
    'If readiness is not distinguishable from knowledge preservation, the theater ratio should be read higher and the arrangement is snare-flavored; if readiness is demonstrable, the coordination function is genuine and the tangled rope claim holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(readiness_falsifiability, empirical, 'Whether study maintains readiness or only preserves knowledge and institutions.').

omega_variable(
    voluntariness_of_opportunity_cost,
    'Is the opportunity cost borne by observant households extraction, or a valued sacrifice the households themselves would not want removed?',
    'Elicit households'' own counterfactual preferences (would they prefer smaller study institutions in exchange for present welfare?) and observe exit behavior where alternatives are available.',
    'If the cost is voluntary and valued, the victim set shrinks toward the excluded seats and the effective extraction is coordination cost; if not, the tangled rope is snare-flavored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntariness_of_opportunity_cost, preference, 'Whether household opportunity costs are extraction or valued sacrifice.').

omega_variable(
    restoration_order_inclusion,
    'Would a restored sacrificial order re-entrench or dissolve the exclusion of women from the Temple service?',
    'Examine the halakhic literature on women''s obligations in Temple service and contemporary restoration movements'' proposals for personnel and roles.',
    'If restoration would re-entrench exclusion, the excluded seat is a future victim and the victim set is stable; if restoration movements propose inclusive arrangements, the exclusion is a present-order artifact rather than a property of the deferred commandment.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_order_inclusion, conceptual, 'Whether the restored order would reproduce the present exclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_commandment_status__messianic_deferral, 70, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t70, kodashim_commandment_status__messianic_deferral, theater_ratio, 70, 0.12).
narrative_ontology:measurement(koda_tr_t200, kodashim_commandment_status__messianic_deferral, theater_ratio, 200, 0.15).
narrative_ontology:measurement(koda_tr_t500, kodashim_commandment_status__messianic_deferral, theater_ratio, 500, 0.18).
narrative_ontology:measurement(koda_tr_t1000, kodashim_commandment_status__messianic_deferral, theater_ratio, 1000, 0.22).
narrative_ontology:measurement(koda_tr_t1500, kodashim_commandment_status__messianic_deferral, theater_ratio, 1500, 0.25).
narrative_ontology:measurement(koda_tr_t1900, kodashim_commandment_status__messianic_deferral, theater_ratio, 1900, 0.32).
narrative_ontology:measurement(koda_tr_t2025, kodashim_commandment_status__messianic_deferral, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(koda_be_t70, kodashim_commandment_status__messianic_deferral, base_extractiveness, 70, 0.28).
narrative_ontology:measurement(koda_be_t200, kodashim_commandment_status__messianic_deferral, base_extractiveness, 200, 0.3).
narrative_ontology:measurement(koda_be_t500, kodashim_commandment_status__messianic_deferral, base_extractiveness, 500, 0.33).
narrative_ontology:measurement(koda_be_t1000, kodashim_commandment_status__messianic_deferral, base_extractiveness, 1000, 0.35).
narrative_ontology:measurement(koda_be_t1500, kodashim_commandment_status__messianic_deferral, base_extractiveness, 1500, 0.37).
narrative_ontology:measurement(koda_be_t1900, kodashim_commandment_status__messianic_deferral, base_extractiveness, 1900, 0.4).
narrative_ontology:measurement(koda_be_t2025, kodashim_commandment_status__messianic_deferral, base_extractiveness, 2025, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(koda_su_t70, kodashim_commandment_status__messianic_deferral, suppression_requirement, 70, 0.45).
narrative_ontology:measurement(koda_su_t200, kodashim_commandment_status__messianic_deferral, suppression_requirement, 200, 0.5).
narrative_ontology:measurement(koda_su_t500, kodashim_commandment_status__messianic_deferral, suppression_requirement, 500, 0.55).
narrative_ontology:measurement(koda_su_t1000, kodashim_commandment_status__messianic_deferral, suppression_requirement, 1000, 0.58).
narrative_ontology:measurement(koda_su_t1500, kodashim_commandment_status__messianic_deferral, suppression_requirement, 1500, 0.55).
narrative_ontology:measurement(koda_su_t1900, kodashim_commandment_status__messianic_deferral, suppression_requirement, 1900, 0.42).
narrative_ontology:measurement(koda_su_t2025, kodashim_commandment_status__messianic_deferral, suppression_requirement, 2025, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_commandment_status__messianic_deferral, identity_coordination).
narrative_ontology:affects_constraint(kodashim_commandment_status__messianic_deferral, kodashim_commandment_status__study_as_performance).
narrative_ontology:affects_constraint(kodashim_commandment_status__messianic_deferral, kodashim_commandment_status__performance_only).

% DUAL FORMULATION NOTE:
% The kernel kodashim_commandment_status decomposes into three readings of the suspended sacrificial commandment: messianic_deferral (this story: suspension without obsolescence, study as readiness), study_as_performance (study itself fulfills), and performance_only (contingent husk without an altar). Each reading has its own extractiveness because each locates a different residual obligation; the family is linked so that shifts in the standing of one reading can propagate to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(kodashim_commandment_status__messianic_deferral, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
