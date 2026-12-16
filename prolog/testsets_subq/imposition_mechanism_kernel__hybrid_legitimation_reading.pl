% ============================================================================
% CONSTRAINT STORY: imposition_mechanism_kernel__hybrid_legitimation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_mechanism_kernel__hybrid_legitimation_reading, []).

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
 *   constraint_id: imposition_mechanism_kernel__hybrid_legitimation_reading
 *   human_readable: Imperial Exemplar-and-Preferment Norm Installation
 *   domain: historical_sociology/state_formation/cultural_authority
 *
 * SUMMARY:
 *   This constraint covers the installation of a new normative order by an
 *   imperial center that both exemplifies the order and funds conformity
 *   through office, exemption, and endowment. Legitimacy arrives by symbolic
 *   transfer from an exemplary authority and is stabilized by institutional
 *   incentives, so adoption is stratified across elites and masses rather
 *   than uniformly demanded or uniformly conceded. The interval runs from
 *   promulgation (t=0) to the third decade of bureaucratic routine (t=30),
 *   indexed in years. Assumption stated explicitly: the case is modeled
 *   generically at the level of an imperial polity with a literate
 *   administrative class and heterogeneous local cults, so stakeholder names
 *   are role-types rather than a single historical dynasty.
 *
 * KEY AGENTS:
 *   - imperial_throne: agenda setter and mandate holder (institutional/arbitrage) â authors the exemplar, signs the incentives, collects deference
 *   - imperial_court_aristocracy: primary beneficiary (powerful/identity_locked) â converts proximity into offices, exemptions, and precedence
 *   - credentialed_magistrate_class: beneficiary and administrative executor (organized/constrained) â implements the norm provincially and converts conformity into career
 *   - taxpaying_peasant_households: primary target (powerless/trapped) â bears the fiscal, labor, and ritual obligations
 *   - local_cult_officiants: displaced target (moderate/constrained) â loses ritual franchise, may be co-opted, retreat, or be suppressed
 *   - comparative_historians_of_empire: analytical observer (analytical/analytical) â reads the record the apparatus preserved
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_mechanism_kernel__hybrid_legitimation_reading, 0.52).
domain_priors:suppression_score(imposition_mechanism_kernel__hybrid_legitimation_reading, 0.58).
domain_priors:theater_ratio(imposition_mechanism_kernel__hybrid_legitimation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__hybrid_legitimation_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__hybrid_legitimation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__hybrid_legitimation_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_mechanism_kernel__hybrid_legitimation_reading, tangled_rope).
narrative_ontology:human_readable(imposition_mechanism_kernel__hybrid_legitimation_reading, "Imperial Exemplar-and-Preferment Norm Installation").
narrative_ontology:topic_domain(imposition_mechanism_kernel__hybrid_legitimation_reading, "historical_sociology/state_formation/cultural_authority").

domain_priors:requires_active_enforcement(imposition_mechanism_kernel__hybrid_legitimation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_mechanism_kernel__hybrid_legitimation_reading, '624d71ea-6c5d-47ba-b82d-e81a05503de6').
narrative_ontology:cs_kernel_codification('624d71ea-6c5d-47ba-b82d-e81a05503de6', distributed).
narrative_ontology:cs_authority_grounding('624d71ea-6c5d-47ba-b82d-e81a05503de6', lineage).
narrative_ontology:cs_interpretation_layer_present('624d71ea-6c5d-47ba-b82d-e81a05503de6').
narrative_ontology:cs_reading_relation('624d71ea-6c5d-47ba-b82d-e81a05503de6', imposition_mechanism_kernel__endogenous_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('624d71ea-6c5d-47ba-b82d-e81a05503de6', imposition_mechanism_kernel__exogenous_override_reading, influences).
narrative_ontology:cs_axiom('624d71ea-6c5d-47ba-b82d-e81a05503de6', foundational, exemplary_transfer_and_material_incentive_jointly_constitute_legitimacy).
narrative_ontology:cs_axiom_status(exemplary_transfer_and_material_incentive_jointly_constitute_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('624d71ea-6c5d-47ba-b82d-e81a05503de6', exemplary_transfer_and_material_incentive_jointly_constitute_legitimacy, empirically_contingent).
narrative_ontology:cs_axiom('624d71ea-6c5d-47ba-b82d-e81a05503de6', secondary, stratified_adoption_is_the_normal_path_of_norm_installation).
narrative_ontology:cs_axiom_status(stratified_adoption_is_the_normal_path_of_norm_installation, holdable).
narrative_ontology:cs_axiom_grounding('624d71ea-6c5d-47ba-b82d-e81a05503de6', stratified_adoption_is_the_normal_path_of_norm_installation, instrumental).
narrative_ontology:cs_reference_frame('624d71ea-6c5d-47ba-b82d-e81a05503de6', sage_king_exemplary_governance).
narrative_ontology:cs_drift_state('624d71ea-6c5d-47ba-b82d-e81a05503de6', late_imperial_bureaucratization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('624d71ea-6c5d-47ba-b82d-e81a05503de6', '').
narrative_ontology:cs_kernel_id(imposition_mechanism_kernel__hybrid_legitimation_reading, imposition_mechanism_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__hybrid_legitimation_reading, imperial_court_aristocracy).
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__hybrid_legitimation_reading, credentialed_magistrate_class).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__hybrid_legitimation_reading, taxpaying_peasant_households).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__hybrid_legitimation_reading, local_cult_officiants).
narrative_ontology:constraint_vindicates(imposition_mechanism_kernel__hybrid_legitimation_reading, exemplary_governance_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authors the exemplary conduct that defines the norm and signs the grants, exemptions, and appointments that make conformity worth pursuing. Receives ritual deference and fiscal surplus, and can shift among available normative repertoires (classical rite, Buddhist patronage, legalist administration) more freely than anyone else. Its mandate claim is tied to visible success: a norm that fails to install reads as lost charisma, not merely bad policy.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, imperial_throne, agenda_setter,
    institutional, generational, arbitrage, continental).

% Turns proximity to the exemplary center into offices, tax exemptions, and ritual precedence. Bears the cost of conspicuous conformity (endowments, attendance, ceremonial outlay) but captures the material returns those endowments generate. Rank is constitutive of who they are, so leaving the field means losing not just income but identity.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, imperial_court_aristocracy, beneficiary,
    powerful, generational, identity_locked, national).

% Carries the norm into the provinces: registers households, administers the ritual calendar, adjudicates conformity, and forwards the taxes that fund the apparatus. Career advancement follows successful installation and stalls where heterodox practice persists. Could retire into private scholarship, but that exit forfeits the status the career was built around.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, credentialed_magistrate_class, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(imposition_mechanism_kernel__hybrid_legitimation_reading, credentialed_magistrate_class, agenda_setter).

% Meet the fiscal, labor, and ritual obligations the apparatus converts into endowments and offices. Encounter the norm as calendar, levy, and magistrate. Conformity is largely inescapable, and the same officials who assess taxes also record dissent, so resistance is costly and visible. Their adoption comes late in the process and their consent is recorded only indirectly.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, taxpaying_peasant_households, payer,
    powerless, biographical, trapped, local).

% Hold the prior ritual franchise that the new order displaces or absorbs. May be co-opted into the new hierarchy at lower rank, may retreat to domestic or clandestine practice, or may be suppressed. Their altars, endowments, and congregations are the resources the installation reallocates.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, local_cult_officiants, payer,
    moderate, biographical, constrained, regional).

% Reconstruct the mechanism from administrative archives, inscriptions, and petition fragments. Neither collect the surplus nor bear the obligations, though their view is shaped by what the apparatus chose to preserve.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__hybrid_legitimation_reading, comparative_historians_of_empire, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_mechanism_kernel__hybrid_legitimation_reading, imperial_court_aristocracy).
narrative_ontology:fixing_cost_class(imposition_mechanism_kernel__hybrid_legitimation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Installs a common normative grammar across a polity of heterogeneous local customs so that adjudication, taxation, and ritual participation can be coordinated under shared expectations; the calendar, the codes, and the examination pipeline are all devices for making behavior mutually predictable.
% TRANSFER_FUNCTION: Moves legitimacy from the exemplary center into the norm (symbolic authorization) and moves material surplus from provincial households into court endowments, offices, and exemptions; magistrates convert conformity into career, and the center converts deference into mandate.
% ABSENT_VOICES: Displaced local officiants and illiterate peasant households are absent from the deliberative record; their objections survive only in suppression records and petition fragments. Rival normative communities are excluded by the universal-mandate claim itself.
% DISAPPEARANCE_RATIONALE: Remove the apparatus overnight and the magistrate class's authority, the preferment pipeline, and the fiscal-ritual calendar lose their coordinating center; provincial custom re-localizes and competing normative orders re-emerge around surviving officiant networks. Households would keep some practices, but the institutional landscape would reorganize.
% FOUNDING_PROBLEM: How to make a new normative order binding across a heterogeneous polity without relying solely on coercion or waiting for bottom-up consensus.
% FOUNDING_PROBLEM_CORROBORATION: The throne and court aristocracy attest that the integrative problem is still live, pointing to heterodox cults and frontier commands. Displaced officiants and surviving petition records attest that the order already took hold and the apparatus now persists for the offices and endowments it routes. No neutral contemporary party adjudicates the question; comparative historians reconstruct it from archives outside the beneficiary set.
narrative_ontology:disappearance_verdict(imposition_mechanism_kernel__hybrid_legitimation_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_mechanism_kernel__hybrid_legitimation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_mechanism_kernel__hybrid_legitimation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_mechanism_kernel__hybrid_legitimation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_mechanism_kernel__hybrid_legitimation_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_mechanism_kernel__hybrid_legitimation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imposition_mechanism_kernel__hybrid_legitimation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imposition_mechanism_kernel__hybrid_legitimation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.52: substantial but not overwhelming, because the norm does real coordinating work while routing material returns to a narrow set of seats. Suppression is 0.58: enforcement is moderate (no standing terror), concentrated in the mass-adoption phase, and the temporal series peaks there before declining as the norm routinizes. Theater is 0.45 and rising across the interval: ritual performance increasingly substitutes for the original work of normative integration. Accessibility collapse is 0.50: alternatives (local cult practice, private scholarship, withdrawal) remain available but costly. Resistance is 0.42: heterodox communities and displaced officiants resist, but never as a single coalition. The three temporal series share one time grid (0, 6, 12, 18, 24, 30) so no metric is silently backfilled at an earlier point; suppression_requirement is tracked because the story specifically traces enforcement capacity rising through mass adoption and then decaying. Claim and metrics are independent authored facts: the claimed type is what I take to be structurally true, the metrics describe actual operation, and any divergence between them is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   From the throne's seat the arrangement is coordination it authors and sustains. From the peasant household's seat it is levy and calendar backed by the magistrate's writ. From the magistrate's seat it is a career ladder whose rungs are measured in conformity. From the displaced officiant's seat it is dispossession with the option of demotion. The engine computes these divergences from power and exit; the authored roles do not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared as the court aristocracy and the magistrate class; victims as peasant households and local officiants. Directionality follows from those declarations and from exit. Peasant households (powerless, trapped) sit nearest the full-target end. Officiants (moderate, constrained) are high but below them, because co-optation is a real if humiliating exit. The aristocracy (benefiting but identity-locked) sits toward the beneficiary end yet retains a target component, since rank is a leash as well as a privilege. Magistrates (benefiting but constrained) sit less far toward the beneficiary end because they carry enforcement labor and career risk. The throne, as agenda setter with arbitrage among repertoires, is nearest the beneficiary end, though its mandate is hostage to the norm's success. The historians are analytical: neither. No directionality overrides are authored, because the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The hybrid reading makes the mandate question two-sided. A pure coordination account would take the ritual language at face value and miss the offices and endowments routed to the center. A pure extraction account would miss the genuine problem of normative integration in a heterogeneous polity. The tangled-rope claim holds both, and the contested founding-problem status records that the parties themselves disagree whether the original problem is live or dead. If the R5 mismatch check flags capture, the right response is to inspect the incentive machinery's returns, not to relabel the whole constraint.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of imposition_mechanism_kernel (hybrid_legitimation_reading). The sibling readings locate the mechanism in bottom-up acceptance (endogenous_climb_reading) or coercive override (exogenous_override_reading). Where is the disagreement located, and what would a sibling reading change structurally?',
    'Comparative case analysis with separable measures of elite example, material incentive, coercion, and popular acceptance. A case where the ruler commands but does not exemplify, or exemplifies without commanding, would discriminate the readings.',
    'If symbolic transfer alone is sufficient, this reading collapses toward exogenous_override_reading (charisma as veneer). If incentives alone are sufficient, it collapses toward a rent-collection account. If mass acceptance precedes the mandate, it collapses toward endogenous_climb_reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel-reading under-determination across sibling readings of the same imposition mechanism.').

omega_variable(
    charisma_versus_coercion_residuum,
    'How much of observed conformity is produced by the exemplary center''s symbolic authority versus the coercive apparatus available to magistrates?',
    'Cases where coercion was withdrawn while the exemplar persisted, or vice versa: frontier regions with weak garrisons but strong ritual adoption, or strong garrisons with weak adoption.',
    'If coercion dominates, the legitimacy claim is a cover story and the constraint trends toward pure extraction. If the exemplar dominates, suppression is overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(charisma_versus_coercion_residuum, empirical, 'The unresolved split between symbolic transfer and coercive capacity in producing conformity.').

omega_variable(
    stratified_adoption_internalization,
    'Was mass adoption after elite adoption genuine internalization, or compliance under fiscal and ritual pressure?',
    'Post-imperial survival of the norm: practices that outlive enforcement indicate internalization; those that vanish with the magistrate indicate compliance.',
    'Determines whether the late decline in suppression reflects internalization or merely routinized enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stratified_adoption_internalization, empirical, 'Whether the stratified adoption sequence ends in belief or in habit backed by administration.').

omega_variable(
    incentive_capture_beneficiary_question,
    'Was the institutional incentive machinery a coordination device for norm transmission or a rent-allocation mechanism for the court and magistrate class?',
    'Audit of exemption and office-allocation records against the stated function; compare material returns of conformity to its costs for each seat.',
    'If rents dominate, effective extraction is substantially higher than the authored epsilon and the boundary between inertial maintenance and pure extraction becomes live.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incentive_capture_beneficiary_question, empirical, 'Whether preferment transmitted the norm or captured it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_mechanism_kernel__hybrid_legitimation_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(imposition_hybrid_tr_t0, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(imposition_hybrid_tr_t6, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(imposition_hybrid_tr_t12, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(imposition_hybrid_tr_t18, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(imposition_hybrid_tr_t24, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(imposition_hybrid_tr_t30, imposition_mechanism_kernel__hybrid_legitimation_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(imposition_hybrid_be_t0, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(imposition_hybrid_be_t6, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(imposition_hybrid_be_t12, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 12, 0.41).
narrative_ontology:measurement(imposition_hybrid_be_t18, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(imposition_hybrid_be_t24, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 24, 0.49).
narrative_ontology:measurement(imposition_hybrid_be_t30, imposition_mechanism_kernel__hybrid_legitimation_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(imposition_hybrid_su_t0, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(imposition_hybrid_su_t6, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 6, 0.54).
narrative_ontology:measurement(imposition_hybrid_su_t12, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 12, 0.62).
narrative_ontology:measurement(imposition_hybrid_su_t18, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 18, 0.65).
narrative_ontology:measurement(imposition_hybrid_su_t24, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(imposition_hybrid_su_t30, imposition_mechanism_kernel__hybrid_legitimation_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_mechanism_kernel__hybrid_legitimation_reading, identity_coordination).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__hybrid_legitimation_reading, endogenous_climb_reading).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__hybrid_legitimation_reading, exogenous_override_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three linked readings of imposition_mechanism_kernel; the reading-level under-determination is recorded in omegas rather than folded into this story's values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
