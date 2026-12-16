% ============================================================================
% CONSTRAINT STORY: flexible_employment_legitimacy__developmental_state_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_flexible_employment_legitimacy__developmental_state_reading, []).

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
 *   constraint_id: flexible_employment_legitimacy__developmental_state_reading
 *   human_readable: Flexible Employment as Managed Transition (Developmental-State Reading)
 *   domain: labor_economics/platform_economy/social_policy
 *
 * SUMMARY:
 *   This story is the developmental-state account of platform-based flexible
 *   employment: the arrangement is a transitional form, and the state's job
 *   is to manage it toward formalization. The 2027 standardization target is
 *   treated as the kernel's stabilization point, the 12-point plan as the
 *   authority's reassertion over the terms of work, and observed wage growth
 *   as a managed transition variable rather than a market outcome. The Îµ
 *   referent is the standing arrangement under contest (the current
 *   flexible-employment regime with its formalization commitments), assessed
 *   by this reading's own lights. The claimed type is authored from the
 *   reading's structure (transitional support with a declared sunset); the
 *   metrics are authored independently from what the arrangement observably
 *   does to the parties inside it. They are not reconciled to each other or
 *   to any predicted engine output.
 *
 * KEY AGENTS:
 *   - state_labor_administration: agenda setter (institutional/constrained) â writes the standardization target and the 12-point plan
 *   - platform_companies: primary beneficiary (organized/mobile) â captures commission while avoiding employer obligations
 *   - local_governments: beneficiary and secondary agenda setter (institutional/constrained) â control enforcement intensity
 *   - gig_workers: primary payer (powerless/constrained) â bear insurance, injury, and idle-time costs
 *   - migrant_rural_workers: payer (powerless/trapped) â least exit, most dependence on the work
 *   - official_union_federation: agenda setter (organized/constrained) â administers representation without bargaining rights
 *   - independent_rider_collectives: excluded (powerless/trapped) â would object; not seated
 *   - labor_policy_researchers: observer (analytical/analytical) â model costs and evaluate pilots
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(flexible_employment_legitimacy__developmental_state_reading, 0.52).
domain_priors:suppression_score(flexible_employment_legitimacy__developmental_state_reading, 0.55).
domain_priors:theater_ratio(flexible_employment_legitimacy__developmental_state_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__developmental_state_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__developmental_state_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__developmental_state_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(flexible_employment_legitimacy__developmental_state_reading, scaffold).
narrative_ontology:human_readable(flexible_employment_legitimacy__developmental_state_reading, "Flexible Employment as Managed Transition (Developmental-State Reading)").
narrative_ontology:topic_domain(flexible_employment_legitimacy__developmental_state_reading, "labor_economics/platform_economy/social_policy").

domain_priors:requires_active_enforcement(flexible_employment_legitimacy__developmental_state_reading).
narrative_ontology:has_sunset_clause(flexible_employment_legitimacy__developmental_state_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(flexible_employment_legitimacy__developmental_state_reading, 'db75d233-aeda-4bd5-ac24-48861b4e281f').
narrative_ontology:cs_kernel_codification('db75d233-aeda-4bd5-ac24-48861b4e281f', formalized).
narrative_ontology:cs_authority_grounding('db75d233-aeda-4bd5-ac24-48861b4e281f', extraction).
narrative_ontology:cs_interpretation_layer_present('db75d233-aeda-4bd5-ac24-48861b4e281f').
narrative_ontology:cs_reading_relation('db75d233-aeda-4bd5-ac24-48861b4e281f', flexible_employment_legitimacy__market_efficiency_reading, coexists_with).
narrative_ontology:cs_reading_relation('db75d233-aeda-4bd5-ac24-48861b4e281f', flexible_employment_legitimacy__precarity_extraction_reading, influences).
narrative_ontology:cs_axiom('db75d233-aeda-4bd5-ac24-48861b4e281f', foundational, transitional_status_requires_state_stewardship).
narrative_ontology:cs_axiom_status(transitional_status_requires_state_stewardship, holdable).
narrative_ontology:cs_axiom_grounding('db75d233-aeda-4bd5-ac24-48861b4e281f', transitional_status_requires_state_stewardship, instrumental).
narrative_ontology:cs_axiom('db75d233-aeda-4bd5-ac24-48861b4e281f', secondary, wage_growth_is_managed_transition_not_market_clearing).
narrative_ontology:cs_axiom_status(wage_growth_is_managed_transition_not_market_clearing, holdable).
narrative_ontology:cs_axiom_grounding('db75d233-aeda-4bd5-ac24-48861b4e281f', wage_growth_is_managed_transition_not_market_clearing, empirically_contingent).
narrative_ontology:cs_reference_frame('db75d233-aeda-4bd5-ac24-48861b4e281f', managed_transitional_flexibility).
narrative_ontology:cs_drift_state('db75d233-aeda-4bd5-ac24-48861b4e281f', post_platform_expansion_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('db75d233-aeda-4bd5-ac24-48861b4e281f', '').
narrative_ontology:cs_kernel_id(flexible_employment_legitimacy__developmental_state_reading, flexible_employment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__developmental_state_reading, platform_companies).
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__developmental_state_reading, local_governments).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__developmental_state_reading, gig_workers).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__developmental_state_reading, migrant_rural_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the platform-economy labor guidelines and the 12-point formalization plan, sets the 2027 standardization target, and directs social insurance pilots for delivery riders and ride-hailing drivers. It presents flexible employment as a stage in labor-market development that it is steering rather than merely registering. Its ability to set the pace depends on platforms continuing to absorb low-skill labor while coverage expands.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, state_labor_administration, agenda_setter,
    institutional, generational, constrained, national).

% Host platform operations, collect registration and tax revenue, and decide how hard labor inspection is pressed in their jurisdictions. They depend on the platforms for employment and fiscal receipts, so enforcement is uneven across cities. They can shelter firms from contribution obligations while publicly endorsing the standardization target.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, local_governments, beneficiary,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(flexible_employment_legitimacy__developmental_state_reading, local_governments, agenda_setter).

% Operate the dispatching, pricing, and rating systems that organize delivery and ride-hailing work. They engage workers as independent contractors or cooperative partners rather than employees, so social insurance and injury liability sit with the worker. They endorse formalization pilots publicly while designing piece-rate and commission structures that determine who absorbs the cost.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, platform_companies, beneficiary,
    organized, biographical, mobile, national).

% Take orders through the platforms and are paid per task. They have no employment contract, generally carry their own accident risk, and can switch platforms easily but cannot move into employment-based coverage. Their hours are shaped by app incentives and rating penalties. They have little say in the standards being written about them.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, gig_workers, payer,
    powerless, biographical, constrained, national).

% Enter flexible work with rural household registration and limited access to urban social insurance and public services. They have fewer alternatives to platform work than younger urban riders, which makes them the most dependent on it. Returning to the home region means much lower earnings, so exit is largely nominal.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, migrant_rural_workers, payer,
    powerless, biographical, trapped, regional).

% The chartered union body tasked by the labor administration with organizing workers in the new employment forms. It runs rider service stations and some consultation channels, but holds no independent bargaining rights against the platforms, so its representation runs through the same administrative hierarchy that sets the target.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, official_union_federation, agenda_setter,
    organized, generational, constrained, national).

% Informal groups of delivery riders organized through chat groups and short work stoppages over piece rates and penalties. They are not recognized as bargaining parties and are not seated in the consultations that produce the standards. Their demands on time penalties and injury coverage would change the plan if they were admitted.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, independent_rider_collectives, excluded,
    powerless, immediate, trapped, local).

% University and think-tank economists and sociologists who estimate insurance costs, model the employment effects of contributions, and evaluate the pilots. They are seated analytically and disagree among themselves about whether formalization will reduce rider employment or redistribute costs to consumers.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__developmental_state_reading, labor_policy_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(flexible_employment_legitimacy__developmental_state_reading, platform_companies).
narrative_ontology:fixing_cost_class(flexible_employment_legitimacy__developmental_state_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes on-demand delivery and ride-hailing at scale: it matches a large pool of low-skill labor to dispersed urban demand, lets workers enter and exit by the day, and keeps dispatch and consumer prices running without long hiring pipelines. It also gives the state a buffer that absorbs labor during industrial restructuring without adding formal-sector payroll obligations.
% TRANSFER_FUNCTION: Moves labor time and risk from riders and drivers to platforms (and to consumers as low delivery prices): the worker bears vehicle, fuel, injury, and idle-time costs while the platform collects commission on each order. The state collects registration revenue and social stability; formalization would shift insurance costs from workers and households back onto platforms and consumers.
% ABSENT_VOICES: Independent rider collectives and non-chartered worker representatives would object that time penalties, per-order rates, and injury liability are set without them; they are excluded from the consultations that write the standards. Older migrant workers without urban registration also have no seat, though they are the most dependent on the work.
% DISAPPEARANCE_RATIONALE: If the flexible-employment regime vanished overnight, urban last-mile delivery and ride-hailing would stop within days, tens of millions of workers would lose immediate income, and the labor administration would lose both its transition instrument and its formalization target. The arrangement is not a natural fact: platforms, workers, consumers, and local governments are organized around it.
% FOUNDING_PROBLEM: Absorbing rural surplus labor and urban laid-off workers during industrial restructuring, when the formal sector could not employ them and the social insurance system could not reach them: flexible employment provided income and kept labor attached to the urban economy.
% FOUNDING_PROBLEM_CORROBORATION: The labor administration attests the absorption problem is still live and cites the 2027 target as its answer; platform associations agree. Outside the benefiting parties, independent labor researchers and rider surveys attest that the absorption problem has largely resolved and that the arrangement persists because it shifts insurance and injury costs onto workers; academic and rider-collective accounts support the shifted-function reading.
narrative_ontology:disappearance_verdict(flexible_employment_legitimacy__developmental_state_reading, world_rearranges).
narrative_ontology:founding_problem_status(flexible_employment_legitimacy__developmental_state_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(flexible_employment_legitimacy__developmental_state_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(flexible_employment_legitimacy__developmental_state_reading, 'none', 1).
narrative_ontology:epsilon_provenance(flexible_employment_legitimacy__developmental_state_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(flexible_employment_legitimacy__developmental_state_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(flexible_employment_legitimacy__developmental_state_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(flexible_employment_legitimacy__developmental_state_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52 at the end of the interval) because the worker bears costs an employer would otherwise carry: vehicle, fuel, injury, idle time, and the absence of contribution obligations. Suppression is comparable (0.55) not because of overt coercion but because collective bargaining is unavailable, coverage is tied to an employment relationship the worker does not have, and household registration limits the fallback. Theater is authored at 0.38: the standards documents, pilots, and consultation channels are partly substantive (coverage has expanded in some cities) and partly display, and the mid-interval peak at 0.42 marks the period when target announcements outran enforcement. Accessibility collapse (0.45) and resistance (0.40) are authored for a construct rather than a natural limit: riders can switch platforms freely but cannot switch status, and resistance appears as short stoppages and academic critique rather than organized bargaining. All three temporal series run on one shared seven-point grid so every metric is authored at every examined time point; the final points equal the base_properties values.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the labor administration's position the arrangement is a managed transition it is steering, with the target as evidence of direction. From a rider's position the same arrangement is a daily cost structure with no employment relationship and no bargaining seat. From a platform's position it is a flexible labor supply it coordinates and prices. From a local government's position it is a fiscal and stability asset whose formalization costs land locally. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The platform companies and local governments collect from the arrangement: platforms take commission on each order without employer obligations, and local governments take registration revenue, tax, and employment stability while deferring social insurance costs. Riders and migrant workers pay: they carry risk and cost that the formal employment relationship would allocate elsewhere. The labor administration and the union federation set terms but are not net collectors; the rider collectives are excluded rather than coordinated, and their exclusion is part of what the enforcement machinery maintains. Researchers sit analytically with no transfer to or from them.
 *
 * MANDATROPHY ANALYSIS:
 *   The question this story exists to test is whether the formalization mandate is live or has outlived its function. The reading says it is live and the sunset clause is real; the metrics show extraction still substantial at the end of the interval and theater peaking mid-interval, which is what a mandate under implementation pressure looks like but also what a performed mandate looks like. Because the founding-problem status is authored as contested rather than dead, no capture flag is asserted; the honest uncertainty is carried in the omega on commitment sincerity rather than resolved by the classification. Classifying by metrics alone would risk calling the arrangement pure extraction and missing the real matching and income-absorption function; classifying by the reading alone would risk calling it coordination and missing the self-borne insurance and injury costs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the flexible_employment_legitimacy kernel actually sit?',
    'Compare the structural data across the three readings: victim sets, beneficiary seats, whether a sunset clause is credible, and which seat is the agenda setter.',
    'This reading authors the arrangement as transitional support with a declared 2027 sunset and the state as agenda setter; the market_efficiency_reading would author few or no victims and no sunset, and the precarity_extraction_reading would author platforms as the capturing seat with a non-credible sunset. If the 2027 commitment is performance rather than policy, this reading''s classification collapses toward the precarity reading''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis location of the kernel disagreement across the three readings.').

omega_variable(
    formalization_commitment_sincerity,
    'Is the 2027 standardization target a binding commitment that changes who bears costs, or a legitimating performance that leaves the cost structure intact?',
    'Track social insurance participation among platform workers after 2027, whether contributions come out of platform commission or are passed into rider piece rates, and whether local enforcement matches the published target.',
    'If contributions are passed to riders, extractiveness holds and the sunset clause is theater, undermining the scaffold claim. If platforms absorb contributions and coverage rises, the transition is real and extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(formalization_commitment_sincerity, empirical, 'Whether the declared sunset is substantive or performed.').

omega_variable(
    employer_of_record_status,
    'Are platform workers employees, individual businesses, or a new third status, and who bears injury and insurance liability under each?',
    'Judicial rulings on labor relations, the classification clauses in platform contracts, and the eligibility rules of the social insurance pilots.',
    'Classification determines the victim set and the directionality of platform_companies: employee status would move them toward symmetric, contractor status keeps them at the beneficiary end and workers at the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(employer_of_record_status, conceptual, 'The classification boundary that allocates insurance and injury liability.').

omega_variable(
    authority_grounding_framing,
    'Does the state''s authority over this kernel rest on developmental expertise and administrative lineage, or on extraction from keeping the kernel unreformed?',
    'Observe whether the authority''s own cost structure changes when the kernel is revised: if the labor administration and local governments bear real costs from formalization, the extraction framing weakens; if revision is repeatedly deferred while beneficiaries stay whole, it strengthens.',
    'The cs_structure.authority_grounding value changes (expertise or lineage versus extraction), which changes the commitment-system classification of this constraint.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Two coherent framings of the authority''s grounding yield different commitment-system classifications.').

omega_variable(
    wage_growth_attribution,
    'Is wage growth for flexible workers a managed-transition outcome of state regulation, or market tightness in the labor pool?',
    'Compare rider earnings before and after specific regulatory interventions (time limits, rate transparency) against earnings changes in tight versus slack local labor markets.',
    'If market tightness explains the growth, the reading''s axiom treating wage growth as managed transition fails, and the developmental-state account loses its central empirical support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wage_growth_attribution, empirical, 'Whether wage growth is steered or market-driven.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(flexible_employment_legitimacy__developmental_state_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(flex_tr_t0, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(flex_tr_t5, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 5, 0.28).
narrative_ontology:measurement(flex_tr_t10, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 10, 0.34).
narrative_ontology:measurement(flex_tr_t15, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(flex_tr_t20, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(flex_tr_t25, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 25, 0.4).
narrative_ontology:measurement(flex_tr_t30, flexible_employment_legitimacy__developmental_state_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(flex_be_t0, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(flex_be_t5, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 5, 0.51).
narrative_ontology:measurement(flex_be_t10, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(flex_be_t15, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 15, 0.6).
narrative_ontology:measurement(flex_be_t20, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(flex_be_t25, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 25, 0.55).
narrative_ontology:measurement(flex_be_t30, flexible_employment_legitimacy__developmental_state_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(flex_su_t0, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(flex_su_t5, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 5, 0.36).
narrative_ontology:measurement(flex_su_t10, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(flex_su_t15, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 15, 0.47).
narrative_ontology:measurement(flex_su_t20, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 20, 0.51).
narrative_ontology:measurement(flex_su_t25, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 25, 0.53).
narrative_ontology:measurement(flex_su_t30, flexible_employment_legitimacy__developmental_state_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(flexible_employment_legitimacy__developmental_state_reading, resource_allocation).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__developmental_state_reading, flexible_employment_legitimacy__market_efficiency_reading).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__developmental_state_reading, flexible_employment_legitimacy__precarity_extraction_reading).

% DUAL FORMULATION NOTE:
% The flexible_employment_legitimacy kernel decomposes into three readings that share one referent (the standing platform-employment arrangement) but assess it differently. This reading treats the arrangement as a managed transition with a declared sunset; the market efficiency reading treats it as a legitimate clearing mechanism; the precarity reading treats it as extraction dressed as transition. Each is authored as its own constraint with its own Îµ, beneficiary/victim structure, and claimed type.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
