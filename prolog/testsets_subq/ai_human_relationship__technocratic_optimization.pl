% ============================================================================
% CONSTRAINT STORY: ai_human_relationship__technocratic_optimization
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_human_relationship__technocratic_optimization, []).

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
 *   constraint_id: ai_human_relationship__technocratic_optimization
 *   human_readable: Optimization-Score Commensuration of Human Worth
 *   domain: technology_ethics/political_theology/social
 *
 * SUMMARY:
 *   This constraint is the commensuration regime governing the AI-human
 *   relationship when that relationship is read as an optimization relation:
 *   AI as instrument of efficiency maximization, human value operationalized
 *   as productivity and optimization potential. It is not a single technical
 *   standard but the arrangement tying together model operators, the
 *   institutions that deploy scores, the capital that captures the gains, and
 *   the people whose access to livelihood depends on their score. The reading
 *   is technocratic_optimization, ONE reading of the ai_human_relationship
 *   kernel; the sibling readings (instrumental_subsidiarity,
 *   incarnational_humanism) are separate constraints with their own epsilon
 *   and do not enter this story's classification. The expected structural
 *   delta is modeled directly in the stakeholder set: persons enter as data
 *   profiles, 'inefficient' populations are excluded through thresholds
 *   hidden inside models, power concentrates in the gatekeepers who set the
 *   objective function, and work is subordinated to machine pace. The claimed
 *   type (tangled_rope) and the authored metrics are independent facts: the
 *   claim is what I take to be structurally true of the arrangement, the
 *   metrics what I take to be descriptively true of its operation, and where
 *   they diverge the engine's computation is the measurement.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_human_relationship__technocratic_optimization, 0.72).
domain_priors:suppression_score(ai_human_relationship__technocratic_optimization, 0.78).
domain_priors:theater_ratio(ai_human_relationship__technocratic_optimization, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization, extractiveness, 0.72).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(ai_human_relationship__technocratic_optimization, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_human_relationship__technocratic_optimization, tangled_rope).
narrative_ontology:human_readable(ai_human_relationship__technocratic_optimization, "Optimization-Score Commensuration of Human Worth").
narrative_ontology:topic_domain(ai_human_relationship__technocratic_optimization, "technology_ethics/political_theology/social").

domain_priors:requires_active_enforcement(ai_human_relationship__technocratic_optimization).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_human_relationship__technocratic_optimization, '0dab648e-b30a-415c-948f-1e62e8b1325a').
narrative_ontology:cs_kernel_codification('0dab648e-b30a-415c-948f-1e62e8b1325a', distributed).
narrative_ontology:cs_authority_grounding('0dab648e-b30a-415c-948f-1e62e8b1325a', extraction).
narrative_ontology:cs_interpretation_layer_present('0dab648e-b30a-415c-948f-1e62e8b1325a').
narrative_ontology:cs_reading_relation('0dab648e-b30a-415c-948f-1e62e8b1325a', ai_human_relationship__instrumental_subsidiarity, influences).
narrative_ontology:cs_reading_relation('0dab648e-b30a-415c-948f-1e62e8b1325a', ai_human_relationship__incarnational_humanism, forecloses).
narrative_ontology:cs_axiom('0dab648e-b30a-415c-948f-1e62e8b1325a', foundational, optimization_score_is_legitimate_public_measure).
narrative_ontology:cs_axiom_status(optimization_score_is_legitimate_public_measure, holdable).
narrative_ontology:cs_axiom_grounding('0dab648e-b30a-415c-948f-1e62e8b1325a', optimization_score_is_legitimate_public_measure, conventional).
narrative_ontology:cs_axiom('0dab648e-b30a-415c-948f-1e62e8b1325a', secondary, unconstrained_throughput_maximization).
narrative_ontology:cs_axiom_status(unconstrained_throughput_maximization, overridden).
narrative_ontology:cs_axiom_grounding('0dab648e-b30a-415c-948f-1e62e8b1325a', unconstrained_throughput_maximization, instrumental).
narrative_ontology:cs_reference_frame('0dab648e-b30a-415c-948f-1e62e8b1325a', efficiency_as_neutral_arbiter).
narrative_ontology:cs_drift_state('0dab648e-b30a-415c-948f-1e62e8b1325a', contemporary_algorithmic_management, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0dab648e-b30a-415c-948f-1e62e8b1325a', '').
narrative_ontology:cs_kernel_id(ai_human_relationship__technocratic_optimization, ai_human_relationship).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization, optimization_platform_operators).
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization, algorithmic_gatekeepers).
narrative_ontology:constraint_beneficiary(ai_human_relationship__technocratic_optimization, capital_holders_capturing_productivity_gains).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization, algorithmically_managed_workers).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization, excluded_low_score_populations).
narrative_ontology:constraint_victim(ai_human_relationship__technocratic_optimization, unpaid_care_workers).
narrative_ontology:constraint_vindicates(ai_human_relationship__technocratic_optimization, algorithmic_neutrality_doctrine).
narrative_ontology:constraint_vindicates(ai_human_relationship__technocratic_optimization, meritocratic_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own the models, the data pipelines, and the objective functions that turn behavior into scores. They sell prediction and decision services to employers, lenders, insurers, and agencies, and they decide what the score is allowed to mean. Their position gains most from the score being received as a neutral fact rather than a design choice, and they can re-incorporate, relocate, or relicense faster than any regulator can act.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, optimization_platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).

% Deploy the scores in concrete decisions: who is hired, scheduled, promoted, insured, housed, or flagged for a benefits review. They collect the operational gains (lower screening costs, disciplined workforces, priced risk) without owning the metric's design, and they can change vendors, move thresholds, or leave a jurisdiction while the person being scored cannot stop being scored.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, algorithmic_gatekeepers, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(ai_human_relationship__technocratic_optimization, algorithmic_gatekeepers, agenda_setter).

% Receive the productivity gains of the optimization regime as returns: the surplus between what automated coordination produces and what labor is paid. They run none of the systems and bear none of their errors, but their returns depend on the metric continuing to define who is worth employing. Capital moves to whichever jurisdiction or sector prices the metric most favorably.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, capital_holders_capturing_productivity_gains, beneficiary,
    powerful, generational, arbitrage, global).

% Work under pace and targets set by software rather than a supervisor: warehouse pick rates, delivery windows, call handling times, shifts generated by forecast models. The wage depends on scoring well and the score depends on continuously tracked behavior. They can change employers but not the metric, which travels with the sector, and a dispute over a score runs through processes the score itself administers.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, algorithmically_managed_workers, payer,
    moderate, biographical, constrained, national).

% People below thresholds: no credit, no housing application, no interview, reduced benefits, elevated scrutiny, longer queues. They did not choose to be scored and cannot inspect or contest the model that describes them. Leaving the system means leaving the conditions of livelihood, because ordinary economic participation requires a score, so their exposure is not a cost they can weigh against an alternative.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, excluded_low_score_populations, payer,
    powerless, biographical, trapped, national).

% Do the work the metric cannot register: raising children, caring for the ill, disabled, and elderly, holding households and communities together. Because none of it counts as output, it earns no wage and no score, and the allocation system treats them as unproductive dependents. Their labor underwrites the measured productivity of everyone else while they hold the weakest claim on what the system distributes.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, unpaid_care_workers, payer,
    powerless, biographical, trapped, local).

% Speak from traditions (Catholic social teaching, disability rights, human rights law) that deny the person can be reduced to a measurable potential. They have standing in public argument and occasional standing in consultation, but their vocabulary does not enter the specification of the objective function: they argue about the system's limits while the designers argue about its accuracy.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, human_dignity_tradition_advocates, excluded,
    organized, generational, analytical, global).

% Can compel disclosure, levy fines, and in some jurisdictions restrict practices such as automated dismissal or high-risk scoring. They see the legal outline of the arrangement and hear testimony from every other seat, but their horizon is jurisdictional and their enforcement capacity is small relative to the speed at which the systems change.
narrative_ontology:constraint_stakeholder(ai_human_relationship__technocratic_optimization, data_protection_and_labor_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_human_relationship__technocratic_optimization, optimization_platform_operators).
narrative_ontology:fixing_cost_class(ai_human_relationship__technocratic_optimization, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a common commensurating metric so that large organizations and markets can match, rank, schedule, price, and detect fraud at a scale where case-by-case personal knowledge is impossible. Translating heterogeneous behavior into one comparable quantity is a real informational service, independent of who benefits from its use.
% TRANSFER_FUNCTION: Moves surplus labor time, behavioral data, and access to livelihood opportunities from workers, caregivers, and low-scored people toward the firms that own the optimization systems and the capital that captures the productivity gains; it also moves decision authority from the people judged to the institutions doing the judging.
% ABSENT_VOICES: The people the model describes cannot inspect or contest it; caregivers whose work is unmeasurable are not represented in the objective function; traditions that deny commensurability are heard in public argument but not in design. Were they present, they would object that they are being optimized rather than consulted, and that 'inefficient' is a decision dressed as a measurement.
% DISAPPEARANCE_RATIONALE: If the scoring regime vanished overnight, allocation would revert to other criteria (human judgment, credentials, seniority, referral, collateral), which changes the operators' position, the gatekeepers' cost structure, and immediately the constraints on workers, caregivers, and excluded populations. Work organization would lose machine pace-setting, credit access would change shape, and firms whose product is prediction would lose their market. The scale problem would remain and would be solved, better or worse, by other means.
% FOUNDING_PROBLEM: Coordinating large-scale institutions under information overload: who to hire, schedule, match, credit, and audit when organizations are too large for personal knowledge, and reducing arbitrary managerial discretion in those decisions.
% FOUNDING_PROBLEM_CORROBORATION: The operators attest the problem is live, citing throughput and fraud detection. Outside the benefiting parties, labor economists, worker organizations, disability and civil rights groups, and data protection authorities attest that the bias-reduction mandate was not delivered and that the arrangement now persists on the rents it generates. No party outside the beneficiary set attests that the current metric is the appropriate solution to the coordination problem.
narrative_ontology:disappearance_verdict(ai_human_relationship__technocratic_optimization, world_rearranges).
narrative_ontology:founding_problem_status(ai_human_relationship__technocratic_optimization, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_human_relationship__technocratic_optimization, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_human_relationship__technocratic_optimization, 'none', 1).
narrative_ontology:epsilon_provenance(ai_human_relationship__technocratic_optimization, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_human_relationship__technocratic_optimization_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_human_relationship__technocratic_optimization, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_human_relationship__technocratic_optimization_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.72: the metric is decoupled from the value it claims to measure (care work scores zero, compliance scores high) and the surplus it generates is transferred rather than returned. Suppression 0.78: participation in credit, employment, and benefits requires submitting to scoring, and the channels for contesting a score are administered by the scoring institutions, so exits close without violence. Theater 0.44 and rising: ethics review boards, explainability reports, fairness audits, and well-being dashboards are real activity, but they defend the metric's legitimacy more than they constrain its operation; below 0.5 the maintenance remains substantially functional rather than performative. Accessibility collapse 0.62: alternatives exist (unscored employment, cooperatives, public provision, withdrawal from the labor market) but are narrow and costly. Resistance 0.58: unions, disability rights, data protection enforcement, and moral traditions actively contest it, and the contest has produced real legal constraints in some jurisdictions. All three tracked metrics share one grid (2012, 2014, 2016, 2018, 2021, 2024) over the interval 2012-2024, so no metric is sampled where another is not; the trajectory is monotone accumulation rather than a cycle, and the base_properties values are the terminal values at 2024. No coercion_grid is authored: level-resolved coercion is not this story's central subject, so the gradient track is honestly OPEN rather than filled with invented precision.
 *
 * PERSPECTIVAL GAP:
 *   From the operator seat the arrangement reads as coordination: a common metric that lets millions of transactions clear. From the gatekeeper firm it reads as a compliance and cost-saving instrument. From the managed worker it reads as a hybrid: real wages and real coordination alongside pace-setting and surveillance. From the excluded and caregiving seats it reads as pure extraction with a technical cover story, because the metric's benefit never reaches them and its harm is administered without appeal. The engine computes these divergences from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats sit near the beneficiary end: capital holders have arbitrage exit and global scope, so their d is lowest; platform operators hold institutional power and arbitrage exit and are the seat where the metric's rent is collected, though they bear competitive exposure, so they are not at exactly zero; gatekeepers are institutional and mobile, collecting operational gains while carrying compliance costs, so their d sits low but above the operator's. The payer seats sit near the target end: excluded populations are powerless with no exit that preserves livelihood, so their d is highest; unpaid care workers are powerless and local with no score to improve and no wage to bargain over, so they sit close behind; managed workers have moderate power and partial exit, so their d is high but below the locked seats. The dignity-tradition advocates are neither beneficiaries nor victims of the transfer; they are excluded from design, and their d should not be read as either.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was coordination under information overload and reduction of arbitrary discretion. That mandate is contested rather than dead: the scale problem is real, but the bias-reduction justification has outlived its evidentiary support and the arrangement persists on the rents its operators collect. The classification discipline matters here. A claimed mountain ('the math is neutral') would be a false summit, since identifiable agents set the objective function. A claimed rope would understate the suppression. A claimed snare would erase the genuine informational coordination that keeps the arrangement standing without pure coercion. A scaffold is inapt because no sunset exists. A piton is premature, though the rising theater ratio is its early signature. I therefore claim tangled_rope and author substantially extractive metrics, leaving the payer seats free to compute as pure extraction without tuning the base claim to that outcome.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the ai_human_relationship kernel is this, and what would the sibling readings change structurally?',
    'Cross-reading comparison within the constraint family generated from the same kernel_id: compare this story''s beneficiary/victim sets, coordination type, and omega values against the sibling stories''.',
    'If the technocratic reading were displaced by incarnational_humanism, the same deployments would be a constraint measured against integral human development with the person irreducible to the score; the victim set would widen from the scored worker to the whole person, and the coordination type would shift away from resource_allocation toward identity and attachment coordination. Under instrumental_subsidiarity the extraction would be attributed to governance failure rather than to the metric itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer structure: this story is one reading (technocratic_optimization) of the ai_human_relationship kernel; siblings are instrumental_subsidiarity and incarnational_humanism.').

omega_variable(
    coordination_extraction_separability,
    'Is the commensuration function (a common metric for matching and allocation at scale) separable from the extraction it carries (surplus, data, access denial)?',
    'Compare allocation systems that keep commensuration but remove gatekeeping exclusivity: public employment services with published and contestable criteria, cooperative credit, worker-set scheduling limits, universal provision.',
    'If separable, most of the measured extraction is gatekeeping rent rather than coordination cost, and the payer seats are closer to pure-target than the base story suggests. If inseparable, part of the extraction is the price of coordinating at scale and the base tangled_rope claim is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the coordination service and the extraction are the same mechanism or two mechanisms riding together.').

omega_variable(
    metric_neutrality_contest,
    'Is the optimization score a neutral technical measure of productivity, or a political choice about what counts as valuable work?',
    'Audit what the metric omits (care, maintenance, training, accessibility accommodation) and who set the objective function; reallocate the same data under a capability-based or needs-based objective and compare outcomes.',
    'If the metric is political, the natural-law framing is a false summit and the arrangement is a constructed allocation benefiting identifiable agents, with the exclusion of ''inefficient'' populations as a design output rather than a measurement error.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(metric_neutrality_contest, conceptual, 'Whether productivity scoring measures value or decides it.').

omega_variable(
    exclusion_intent_visibility,
    'Do populations scored as inefficient experience exclusion as measurement error (correctable with better data) or as selection (the metric licensing denial of access)?',
    'Trace feedback loops: whether a low score denies the services that would raise the scored variables (credit, housing, health care), and whether appeals succeed where they exist.',
    'If selection is intended, the affected seat is effectively locked into the arrangement rather than merely constrained by it, which raises effective extraction for that seat and pulls the computed classification toward the pure-extraction end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_intent_visibility, empirical, 'Whether exclusion is a bug in the metric or its operating function.').

omega_variable(
    cs_framing_under_determination,
    'Is the kernel here the technical objective function (a formalized artifact adjudicated by engineers) or the legitimacy claim above it (that optimization results are authoritative for distributing livelihood)?',
    'Classify under both framings: the objective-function framing yields a formalized kernel with authority grounded in expertise; the legitimacy-claim framing yields distributed codification with authority grounded in extraction and an interpretive layer absorbing drift.',
    'Under the first framing the constraint is a technical standard with modest extraction; under the second it is a power arrangement. I adopt the second because the measured extraction and suppression attach to allocation decisions, not to the mathematics, and the ethics/explainability apparatus functions as the interpretive layer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_under_determination, conceptual, 'Kernel framing ambiguity: technical artifact versus legitimacy claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_human_relationship__technocratic_optimization, 2012, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_h_tr_t2012, ai_human_relationship__technocratic_optimization, theater_ratio, 2012, 0.26).
narrative_ontology:measurement(ai_h_tr_t2014, ai_human_relationship__technocratic_optimization, theater_ratio, 2014, 0.3).
narrative_ontology:measurement(ai_h_tr_t2016, ai_human_relationship__technocratic_optimization, theater_ratio, 2016, 0.34).
narrative_ontology:measurement(ai_h_tr_t2018, ai_human_relationship__technocratic_optimization, theater_ratio, 2018, 0.38).
narrative_ontology:measurement(ai_h_tr_t2021, ai_human_relationship__technocratic_optimization, theater_ratio, 2021, 0.41).
narrative_ontology:measurement(ai_h_tr_t2024, ai_human_relationship__technocratic_optimization, theater_ratio, 2024, 0.44).

% Extraction over time
narrative_ontology:measurement(ai_h_be_t2012, ai_human_relationship__technocratic_optimization, base_extractiveness, 2012, 0.52).
narrative_ontology:measurement(ai_h_be_t2014, ai_human_relationship__technocratic_optimization, base_extractiveness, 2014, 0.58).
narrative_ontology:measurement(ai_h_be_t2016, ai_human_relationship__technocratic_optimization, base_extractiveness, 2016, 0.63).
narrative_ontology:measurement(ai_h_be_t2018, ai_human_relationship__technocratic_optimization, base_extractiveness, 2018, 0.67).
narrative_ontology:measurement(ai_h_be_t2021, ai_human_relationship__technocratic_optimization, base_extractiveness, 2021, 0.7).
narrative_ontology:measurement(ai_h_be_t2024, ai_human_relationship__technocratic_optimization, base_extractiveness, 2024, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(ai_h_su_t2012, ai_human_relationship__technocratic_optimization, suppression_requirement, 2012, 0.58).
narrative_ontology:measurement(ai_h_su_t2014, ai_human_relationship__technocratic_optimization, suppression_requirement, 2014, 0.63).
narrative_ontology:measurement(ai_h_su_t2016, ai_human_relationship__technocratic_optimization, suppression_requirement, 2016, 0.68).
narrative_ontology:measurement(ai_h_su_t2018, ai_human_relationship__technocratic_optimization, suppression_requirement, 2018, 0.72).
narrative_ontology:measurement(ai_h_su_t2021, ai_human_relationship__technocratic_optimization, suppression_requirement, 2021, 0.75).
narrative_ontology:measurement(ai_h_su_t2024, ai_human_relationship__technocratic_optimization, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_human_relationship__technocratic_optimization, resource_allocation).
narrative_ontology:affects_constraint(ai_human_relationship__technocratic_optimization, ai_human_relationship__instrumental_subsidiarity).
narrative_ontology:affects_constraint(ai_human_relationship__technocratic_optimization, ai_human_relationship__incarnational_humanism).

% DUAL FORMULATION NOTE:
% The ai_human_relationship kernel decomposes into three readings (technocratic_optimization, instrumental_subsidiarity, incarnational_humanism), each a separate constraint with its own epsilon over the same kernel. This story instantiates the technocratic reading: the kernel is read as an optimization relation in which human value is a function of productivity. The sibling readings do not enter this story's classification; they are linked here so contamination and comparison analysis can traverse the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
