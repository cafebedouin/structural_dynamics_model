% ============================================================================
% CONSTRAINT STORY: employment_boundary__substantive_employment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_employment_boundary__substantive_employment_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: employment_boundary__substantive_employment_reading
 *   human_readable: Employment Boundary, Substantive Reading: Economic Dependence and Algorithmic Control Define Employee Status
 *   domain: labor/economics/legal
 *
 * SUMMARY:
 *   The employment boundary is the legal line deciding who bears the duties
 *   of an employer. This story instantiates the substantive reading of that
 *   kernel: employment is a matter of economic dependence and control over
 *   the terms of work, so platform drivers and couriers are employees
 *   regardless of what the contract calls them. The standing arrangement
 *   under contest is the current classification of platform workers as
 *   independent contractors while their tasks, pay, ratings, and deactivation
 *   are set algorithmically; the reading assesses that arrangement by its own
 *   lights, not the employee-status regime it would put in place. The metrics
 *   describe substantial and rising extraction from workers, high suppression
 *   through arbitration, deactivation, and the absence of bargaining rights,
 *   and a growing theater component in the 'independent entrepreneur'
 *   justification. The claimed type is tangled_rope: the platform labor
 *   system genuinely solves a matching and payment coordination problem while
 *   transferring the risks of that business onto the people doing the work.
 *   The claim and the metrics are authored independently; the engine decides
 *   what each seat computes.
 *
 * KEY AGENTS:
 *   - platform_operators: Primary beneficiary and administrator (institutional/arbitrage) â set the contractual form and collect the saved obligations
 *   - platform_workers: Primary target (powerless/constrained) â bear the transferred costs of the classification
 *   - on_demand_consumers: Secondary beneficiary (organized/mobile) â receive cheap on-demand service underwritten by the labor subsidy
 *   - labor_unions_and_worker_centers: Excluded voice (organized/constrained) â would represent workers but are shut out of the determination
 *   - labor_regulators_and_courts: Contested administrator (institutional/analytical) â interpret and enforce the boundary, internally split
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(employment_boundary__substantive_employment_reading, 0.66).
domain_priors:suppression_score(employment_boundary__substantive_employment_reading, 0.74).
domain_priors:theater_ratio(employment_boundary__substantive_employment_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(employment_boundary__substantive_employment_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(employment_boundary__substantive_employment_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(employment_boundary__substantive_employment_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(employment_boundary__substantive_employment_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(employment_boundary__substantive_employment_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(employment_boundary__substantive_employment_reading, tangled_rope).
narrative_ontology:human_readable(employment_boundary__substantive_employment_reading, "Employment Boundary, Substantive Reading: Economic Dependence and Algorithmic Control Define Employee Status").
narrative_ontology:topic_domain(employment_boundary__substantive_employment_reading, "labor/economics/legal").

domain_priors:requires_active_enforcement(employment_boundary__substantive_employment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(employment_boundary__substantive_employment_reading, '31d47e31-7d8c-4006-a74d-0dd428d4aede').
narrative_ontology:cs_kernel_codification('31d47e31-7d8c-4006-a74d-0dd428d4aede', formalized).
narrative_ontology:cs_authority_grounding('31d47e31-7d8c-4006-a74d-0dd428d4aede', lineage).
narrative_ontology:cs_interpretation_layer_present('31d47e31-7d8c-4006-a74d-0dd428d4aede').
narrative_ontology:cs_reading_relation('31d47e31-7d8c-4006-a74d-0dd428d4aede', employment_boundary__formalist_employment_reading, forecloses).
narrative_ontology:cs_reading_relation('31d47e31-7d8c-4006-a74d-0dd428d4aede', employment_boundary__hybrid_security_reading, influences).
narrative_ontology:cs_axiom('31d47e31-7d8c-4006-a74d-0dd428d4aede', foundational, economic_dependence_defines_employment).
narrative_ontology:cs_axiom_status(economic_dependence_defines_employment, holdable).
narrative_ontology:cs_axiom_grounding('31d47e31-7d8c-4006-a74d-0dd428d4aede', economic_dependence_defines_employment, empirically_contingent).
narrative_ontology:cs_axiom('31d47e31-7d8c-4006-a74d-0dd428d4aede', secondary, algorithmic_management_is_supervision).
narrative_ontology:cs_axiom_status(algorithmic_management_is_supervision, holdable).
narrative_ontology:cs_axiom_grounding('31d47e31-7d8c-4006-a74d-0dd428d4aede', algorithmic_management_is_supervision, instrumental).
narrative_ontology:cs_reference_frame('31d47e31-7d8c-4006-a74d-0dd428d4aede', purposive_economic_reality_framework).
narrative_ontology:cs_drift_state('31d47e31-7d8c-4006-a74d-0dd428d4aede', contemporary_gig_economy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('31d47e31-7d8c-4006-a74d-0dd428d4aede', '').
narrative_ontology:cs_kernel_id(employment_boundary__substantive_employment_reading, employment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(employment_boundary__substantive_employment_reading, platform_operators).
narrative_ontology:constraint_beneficiary(employment_boundary__substantive_employment_reading, on_demand_consumers).
narrative_ontology:constraint_victim(employment_boundary__substantive_employment_reading, platform_workers).
narrative_ontology:constraint_vindicates(employment_boundary__substantive_employment_reading, economic_reality_test).
narrative_ontology:constraint_vindicates(employment_boundary__substantive_employment_reading, purposive_statutory_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the driver and courier agreements, design the dispatch, rating and throttling algorithms, decide deactivation, and classify the workforce as independent contractors. They forgo payroll taxes, unemployment insurance, workers' compensation, employer health contributions, and scheduling obligations, and they can shift markets, spin off subsidiaries, or bankroll ballot campaigns when a jurisdiction reclassifies. They administer the classification this reading contests and collect its savings.
narrative_ontology:constraint_stakeholder(employment_boundary__substantive_employment_reading, platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(employment_boundary__substantive_employment_reading, platform_operators, beneficiary).

% Ride-hail drivers and delivery couriers who log into an app, accept or decline dispatched tasks, and are rated, throttled, or deactivated by a system they cannot see or negotiate with. They bear vehicle, fuel, maintenance, phone, injury, and unpaid waiting-time costs, receive no unemployment or workers' compensation insurance and no employer health contribution, and can be cut off without a hearing. Their alternatives are other platforms, conventional employment where scheduling allows, or exit; most lack the savings buffer to exercise them.
narrative_ontology:constraint_stakeholder(employment_boundary__substantive_employment_reading, platform_workers, payer,
    powerless, biographical, constrained, national).

% Riders and customers who receive cheap, immediate service with payment handling and insurance baked in. They pay prices that do not include the full social cost of the labor behind them, and they can switch to transit, taxis, or another app at low cost. Their surplus is part of why the classification is politically durable.
narrative_ontology:constraint_stakeholder(employment_boundary__substantive_employment_reading, on_demand_consumers, beneficiary,
    organized, immediate, mobile, local).

% Organizations that would represent platform workers but are largely kept out of the classification determination: contractor status disables collective-bargaining rights, arbitration clauses with class-action waivers block group action, and worker centers must litigate for standing. They testify, organize, and publish, but they do not sit where the boundary is drawn.
narrative_ontology:constraint_stakeholder(employment_boundary__substantive_employment_reading, labor_unions_and_worker_centers, excluded,
    organized, generational, constrained, national).

% Agencies (labor departments, labor boards, state commissioners, unemployment boards) and courts that interpret the employment statutes, investigate misclassification, and issue rulings that grant or deny employee status. Different tests within the same system produce opposite answers for the same workforce; they are internally split, subject to political turnover, and lobbied and litigated by the operators.
narrative_ontology:constraint_stakeholder(employment_boundary__substantive_employment_reading, labor_regulators_and_courts, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(employment_boundary__substantive_employment_reading, platform_operators).
narrative_ontology:fixing_cost_class(employment_boundary__substantive_employment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared legal definition of the employment relationship so labor can be matched without every transaction renegotiating who bears injury, wage-floor, insurance, and vicarious-liability risk; the boundary assigns payroll tax, workers' compensation, minimum wage, and bargaining obligations to whoever controls the work.
% TRANSFER_FUNCTION: Moves the costs of injury, downtime, equipment, demand fluctuation, and business risk from the platform operator onto workers by classifying them as contractors, while the matching and payment infrastructure's value flows to the operator and partly to consumers as lower prices.
% ABSENT_VOICES: Workers whose voices are structurally absent: visa-dependent workers who cannot risk deactivation, deactivated workers with no appeal forum, workers on platforms operating beyond the reach of any national labor agency, and the class as a whole inside arbitration proceedings that the operators write. Worker centers and unions speak for some of them but are themselves excluded from the determination.
% DISAPPEARANCE_RATIONALE: If the boundary regime vanished overnight, every platform, warehouse, franchise, and staffing agency would have to reallocate payroll taxes, injury liability, insurance, and bargaining rights; platform prices would rise, some services would contract, and millions of workers would gain or lose coverage depending on how the vacuum was filled. The world would not stay the same.
% FOUNDING_PROBLEM: Industrial employment concentrated power over workers' safety, hours, and pay in one firm; the employment relationship was codified to attach duties (workers' compensation, minimum wage, collective bargaining) to the entity actually exercising that control. The boundary had to be drawn somewhere, and the drawn line assumed firm-based, supervised, single-employer work.
% FOUNDING_PROBLEM_CORROBORATION: Outside the platform beneficiary set, the problem is attested by labor-law scholars, state unemployment insurance audits, labor commissioner rulings and settlements against ride-hail and delivery operators, the UK Supreme Court in Uber BV v Aslam, the EU platform work directive process, worker centers, and worker surveys. The operators attest a different founding problem: friction in casual labor matching and worker flexibility, corroborated by their own market research and by some worker preference surveys but not by independent labor agencies.
narrative_ontology:disappearance_verdict(employment_boundary__substantive_employment_reading, world_rearranges).
narrative_ontology:founding_problem_status(employment_boundary__substantive_employment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(employment_boundary__substantive_employment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(employment_boundary__substantive_employment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(employment_boundary__substantive_employment_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(employment_boundary__substantive_employment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(employment_boundary__substantive_employment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(employment_boundary__substantive_employment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.66 rather than 0.9 because the arrangement does deliver earnings and matching value to many workers, and at 0.66 rather than 0.3 because contractor classification shifts payroll taxes, injury costs, equipment, downtime, and demand risk onto them while control stays with the operator. Suppression is 0.74: mandatory arbitration with class-action waivers, deactivation without appeal, rating penalties, retaliation against organizing, and for some workers immigration-status dependency. Theater is 0.52: the 'independent business' framing is belied by algorithmic wage-setting and direction, though real flexibility exists for some workers. Accessibility collapse is 0.45: other platforms and conventional jobs exist but are constrained by scheduling, credentials, and geography. Resistance is 0.62: litigation, state rulings, the UK Supreme Court, the EU platform work directive, and organizing campaigns. The temporal series share one grid from 0 to 16 (roughly 2009 to 2025): extraction rose as take rates and algorithmic intensity increased, theater rose as the contractor justification carried more argumentative weight, and suppression requirement rose through arbitration expansion and classification auditing.
 *
 * PERSPECTIVAL GAP:
 *   From the operators' seat the arrangement is genuine infrastructure: they built the matching, payment, insurance, and dispute systems, and the contractor relationship is a term many workers say they prefer. From the worker seat the same structure is direction without the obligations of direction: a manager who sets pay, assigns work, monitors performance, and fires, but whom the law calls a customer. The consumer seat sits near symmetric-to-beneficiary: real service gain plus an indirect labor subsidy. The regulator seat is split between administering the boundary and being lobbied by the party it administers. The engine computes these per-seat types from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Operators are both the arrangement's beneficiary and its agenda-setter (d near the beneficiary end): they collect the saved obligations and set the contractual form. Platform workers are the target (d near the target end): they bear the costs and their exit is constrained by scheduling, credentials, and the absence of savings. Consumers sit near the beneficiary end with high mobility. Unions are excluded rather than coordinated: they are kept out of the determination itself. Regulators are mixed: they enforce the boundary but are litigated and lobbied by the operators, so their seat is not cleanly either.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was protecting workers whose employer controlled their safety, hours, and pay; that problem is live, but it is contested whether the boundary as administered still addresses it or has become an instrument of it. The R5 mismatch check: status contested plus world_rearranges does not trigger the capture/zombie flag. The tangled_rope claim prevents two mislabels: calling it a pure snare would erase the real matching coordination, while calling it a rope would erase that the coordination is paid for by the controlled workers.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    employment_boundary_kernel_reading_contest,
    'This constraint is one reading (substantive_employment_reading) of the contested kernel employment_boundary. What would the sibling readings change structurally?',
    'Compare against the sibling constraints employment_boundary__formalist_employment_reading and employment_boundary__hybrid_security_reading: the formalist reading locates the boundary in contract form and direct supervision, the hybrid reading in a tailored third category, this reading in economic dependence and algorithmic control.',
    'The disagreement is located in the definitional criterion of employment, not in the facts about platform work: on the same facts the formalist reading leaves platform workers outside the employment relationship (near-zero obligations toward them), the hybrid reading grants partial protections, and this reading grants full employee status with the corresponding obligations on platforms.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(employment_boundary_kernel_reading_contest, conceptual, 'Committer structure for the employment_boundary kernel: one reading of three.').

omega_variable(
    algorithmic_control_equivalence,
    'Is algorithmic management functionally equivalent to the supervision that common-law employment tests treat as dispositive?',
    'Fact-finding on dispatch, ratings, throttling, deactivation, and wage-setting, compared with the control exercised over supervised employees in comparable service work.',
    'If equivalent, the substantive reading''s criterion is satisfied by the operators'' own practices and the formalist basis for contractor status collapses; if not, the boundary may genuinely sit between the categories.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(algorithmic_control_equivalence, empirical, 'Whether algorithmic direction is the supervision that defines employment.').

omega_variable(
    effective_hourly_earnings_after_expenses,
    'What are platform workers'' hourly earnings net of vehicle, fuel, maintenance, insurance, and waiting time, relative to minimum wage?',
    'Third-party audits of app data and expense records; state unemployment insurance wage records.',
    'Sub-minimum effective earnings would establish that the classification transfers business losses to workers and would strengthen the extraction measure; above-minimum earnings would weaken it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(effective_hourly_earnings_after_expenses, empirical, 'Whether contractor classification pushes effective pay below wage floors.').

omega_variable(
    consumer_surplus_incidence,
    'How much of the labor-cost saving from contractor classification passes to consumers as lower prices versus staying with platform margins?',
    'Price and take-rate analysis across markets with different classification regimes; platform financial disclosures.',
    'If most of the saving passes to consumers, the beneficiary set is broader and the arrangement''s political durability is explained; if it stays in margins, the extraction accrues narrowly to platform capital.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consumer_surplus_incidence, empirical, 'Whether consumers or platforms capture the classification''s cost saving.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(employment_boundary__substantive_employment_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(empl_tr_t0, employment_boundary__substantive_employment_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement_basis(empl_tr_t0, observed).
narrative_ontology:measurement(empl_tr_t3, employment_boundary__substantive_employment_reading, theater_ratio, 3, 0.24).
narrative_ontology:measurement_basis(empl_tr_t3, observed).
narrative_ontology:measurement(empl_tr_t6, employment_boundary__substantive_employment_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement_basis(empl_tr_t6, observed).
narrative_ontology:measurement(empl_tr_t9, employment_boundary__substantive_employment_reading, theater_ratio, 9, 0.38).
narrative_ontology:measurement_basis(empl_tr_t9, observed).
narrative_ontology:measurement(empl_tr_t12, employment_boundary__substantive_employment_reading, theater_ratio, 12, 0.45).
narrative_ontology:measurement_basis(empl_tr_t12, observed).
narrative_ontology:measurement(empl_tr_t14, employment_boundary__substantive_employment_reading, theater_ratio, 14, 0.49).
narrative_ontology:measurement_basis(empl_tr_t14, observed).
narrative_ontology:measurement(empl_tr_t16, employment_boundary__substantive_employment_reading, theater_ratio, 16, 0.52).
narrative_ontology:measurement_basis(empl_tr_t16, observed).

% Extraction over time
narrative_ontology:measurement(empl_be_t0, employment_boundary__substantive_employment_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement_basis(empl_be_t0, observed).
narrative_ontology:measurement(empl_be_t3, employment_boundary__substantive_employment_reading, base_extractiveness, 3, 0.48).
narrative_ontology:measurement_basis(empl_be_t3, observed).
narrative_ontology:measurement(empl_be_t6, employment_boundary__substantive_employment_reading, base_extractiveness, 6, 0.53).
narrative_ontology:measurement_basis(empl_be_t6, observed).
narrative_ontology:measurement(empl_be_t9, employment_boundary__substantive_employment_reading, base_extractiveness, 9, 0.58).
narrative_ontology:measurement_basis(empl_be_t9, observed).
narrative_ontology:measurement(empl_be_t12, employment_boundary__substantive_employment_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement_basis(empl_be_t12, observed).
narrative_ontology:measurement(empl_be_t14, employment_boundary__substantive_employment_reading, base_extractiveness, 14, 0.64).
narrative_ontology:measurement_basis(empl_be_t14, observed).
narrative_ontology:measurement(empl_be_t16, employment_boundary__substantive_employment_reading, base_extractiveness, 16, 0.66).
narrative_ontology:measurement_basis(empl_be_t16, observed).

% Suppression requirement over time
narrative_ontology:measurement(empl_su_t0, employment_boundary__substantive_employment_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement_basis(empl_su_t0, observed).
narrative_ontology:measurement(empl_su_t3, employment_boundary__substantive_employment_reading, suppression_requirement, 3, 0.45).
narrative_ontology:measurement_basis(empl_su_t3, observed).
narrative_ontology:measurement(empl_su_t6, employment_boundary__substantive_employment_reading, suppression_requirement, 6, 0.55).
narrative_ontology:measurement_basis(empl_su_t6, observed).
narrative_ontology:measurement(empl_su_t9, employment_boundary__substantive_employment_reading, suppression_requirement, 9, 0.62).
narrative_ontology:measurement_basis(empl_su_t9, observed).
narrative_ontology:measurement(empl_su_t12, employment_boundary__substantive_employment_reading, suppression_requirement, 12, 0.68).
narrative_ontology:measurement_basis(empl_su_t12, observed).
narrative_ontology:measurement(empl_su_t14, employment_boundary__substantive_employment_reading, suppression_requirement, 14, 0.72).
narrative_ontology:measurement_basis(empl_su_t14, observed).
narrative_ontology:measurement(empl_su_t16, employment_boundary__substantive_employment_reading, suppression_requirement, 16, 0.74).
narrative_ontology:measurement_basis(empl_su_t16, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(employment_boundary__substantive_employment_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(employment_boundary__substantive_employment_reading, employment_boundary__formalist_employment_reading).
narrative_ontology:affects_constraint(employment_boundary__substantive_employment_reading, employment_boundary__hybrid_security_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the employment_boundary kernel: three readings of one commitment (formalist, hybrid, substantive). Each is a separate story with its own epsilon because the readings disagree about the definitional criterion; they are linked rather than averaged. This reading instantiates the substantive criterion and would, if adopted, increase platform obligations and worker protections relative to the formalist reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
