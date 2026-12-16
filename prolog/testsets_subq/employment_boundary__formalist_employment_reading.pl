% ============================================================================
% CONSTRAINT STORY: employment_boundary__formalist_employment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_employment_boundary__formalist_employment_reading, []).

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
 *   constraint_id: employment_boundary__formalist_employment_reading
 *   human_readable: Formalist Employment Boundary: Contract Form and Direct Supervision Define Employee Status
 *   domain: labor economics / platform economy / social policy
 *
 * SUMMARY:
 *   The employment boundary is the legal line that decides who counts as an
 *   employee and therefore who owes and who receives the bundle attached to
 *   employment: minimum wage and overtime, unemployment insurance, workers'
 *   compensation, payroll taxes, protected collective bargaining, and
 *   vicarious liability. This story instantiates the formalist reading of
 *   that boundary. Under this reading employee status is fixed by the terms
 *   of the formal contract and by the presence of direct supervision; a
 *   worker who signs an independent-contractor agreement and is directed by
 *   dispatch software and rating algorithms rather than a human supervisor
 *   falls outside the employment relationship. The platform is then a
 *   technology marketplace rather than an employer, and the workers are
 *   independent businesses that chose flexible hours. The reading is
 *   administrable, predictable, and continuous with the common-law tradition;
 *   it also settles who appears in the cost ledger. The platform keeps the
 *   labor-cost savings, while workers and the public insurance programs that
 *   cover them when they are injured or idle absorb the costs that were not
 *   internalized. This story generates only this reading; the other readings
 *   of the same kernel are separate constraints.
 *
 * KEY AGENTS:
 *   - gig_platform_operators: Primary beneficiary (institutional/arbitrage) â write the contracts and keep the labor-cost savings
 *   - full_time_platform_workers: Primary target (powerless/constrained) â bear the uninternalized costs
 *   - public_insurance_and_safety_net: Secondary target (institutional/trapped) â absorbs the socialized cost with no seat
 *   - casual_gig_workers: Beneficiary (moderate/mobile) â genuinely buy flexibility with their hours
 *   - platform_customers: Beneficiary (organized/mobile) â consume the cheaper on-demand service
 *   - traditional_employers: Payer (organized/mobile) â carry obligations competitors avoid
 *   - worker_advocacy_and_unions: Excluded (organized/constrained) â no bargaining seat under this boundary
 *   - labor_agencies_and_courts: Agenda-setter (institutional/constrained) â administer and adjudicate the line
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(employment_boundary__formalist_employment_reading, 0.68).
domain_priors:suppression_score(employment_boundary__formalist_employment_reading, 0.58).
domain_priors:theater_ratio(employment_boundary__formalist_employment_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(employment_boundary__formalist_employment_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(employment_boundary__formalist_employment_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(employment_boundary__formalist_employment_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(employment_boundary__formalist_employment_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(employment_boundary__formalist_employment_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(employment_boundary__formalist_employment_reading, tangled_rope).
narrative_ontology:human_readable(employment_boundary__formalist_employment_reading, "Formalist Employment Boundary: Contract Form and Direct Supervision Define Employee Status").
narrative_ontology:topic_domain(employment_boundary__formalist_employment_reading, "labor economics / platform economy / social policy").

domain_priors:requires_active_enforcement(employment_boundary__formalist_employment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(employment_boundary__formalist_employment_reading, 'edc65065-7371-4101-a6c2-ebc3b2c693fd').
narrative_ontology:cs_kernel_codification('edc65065-7371-4101-a6c2-ebc3b2c693fd', distributed).
narrative_ontology:cs_authority_grounding('edc65065-7371-4101-a6c2-ebc3b2c693fd', lineage).
narrative_ontology:cs_interpretation_layer_present('edc65065-7371-4101-a6c2-ebc3b2c693fd').
narrative_ontology:cs_reading_relation('edc65065-7371-4101-a6c2-ebc3b2c693fd', employment_boundary__substantive_employment_reading, coexists_with).
narrative_ontology:cs_reading_relation('edc65065-7371-4101-a6c2-ebc3b2c693fd', employment_boundary__hybrid_security_reading, influences).
narrative_ontology:cs_axiom('edc65065-7371-4101-a6c2-ebc3b2c693fd', foundational, contract_form_controls_employment_status).
narrative_ontology:cs_axiom_status(contract_form_controls_employment_status, holdable).
narrative_ontology:cs_axiom_grounding('edc65065-7371-4101-a6c2-ebc3b2c693fd', contract_form_controls_employment_status, conventional).
narrative_ontology:cs_axiom('edc65065-7371-4101-a6c2-ebc3b2c693fd', foundational, direct_supervision_requires_human_direction).
narrative_ontology:cs_axiom_status(direct_supervision_requires_human_direction, holdable).
narrative_ontology:cs_axiom_grounding('edc65065-7371-4101-a6c2-ebc3b2c693fd', direct_supervision_requires_human_direction, conventional).
narrative_ontology:cs_axiom('edc65065-7371-4101-a6c2-ebc3b2c693fd', secondary, flexibility_preference_presumed_for_contracting_workers).
narrative_ontology:cs_axiom_status(flexibility_preference_presumed_for_contracting_workers, holdable).
narrative_ontology:cs_axiom_grounding('edc65065-7371-4101-a6c2-ebc3b2c693fd', flexibility_preference_presumed_for_contracting_workers, empirically_contingent).
narrative_ontology:cs_reference_frame('edc65065-7371-4101-a6c2-ebc3b2c693fd', common_law_master_servant_framework).
narrative_ontology:cs_drift_state('edc65065-7371-4101-a6c2-ebc3b2c693fd', contemporary_algorithmic_management, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('edc65065-7371-4101-a6c2-ebc3b2c693fd', '').
narrative_ontology:cs_kernel_id(employment_boundary__formalist_employment_reading, employment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(employment_boundary__formalist_employment_reading, gig_platform_operators).
narrative_ontology:constraint_beneficiary(employment_boundary__formalist_employment_reading, platform_customers).
narrative_ontology:constraint_beneficiary(employment_boundary__formalist_employment_reading, casual_gig_workers).
narrative_ontology:constraint_victim(employment_boundary__formalist_employment_reading, full_time_platform_workers).
narrative_ontology:constraint_victim(employment_boundary__formalist_employment_reading, public_insurance_and_safety_net).
narrative_ontology:constraint_victim(employment_boundary__formalist_employment_reading, traditional_employers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(employment_boundary__formalist_employment_reading, casual_gig_workers).
narrative_ontology:constraint_vindicates(employment_boundary__formalist_employment_reading, freedom_of_contract_doctrine).
narrative_ontology:constraint_vindicates(employment_boundary__formalist_employment_reading, at_will_employment_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Draft the contractor agreements, set fares and pay formulas, run dispatch and rating systems, classify the workforce as independent contractors, and litigate or lobby to keep that classification. They keep the difference between the price of the service and the cost of labor without employer payroll taxes, unemployment contributions, injury premiums, or wage floors. Their exit is easy: they can restructure as pure marketplaces, license the software, or move operations between jurisdictions with different tests.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, gig_platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).

% Drive or deliver as their main income, often forty to sixty hours a week, covering vehicle purchase and depreciation, fuel, maintenance, phones and data, and their own health coverage. They are paid per task with no floor, no unemployment insurance, no injury compensation, and can be cut off by a rating threshold or a customer complaint without a hearing. Leaving means leaving platform work or moving to another platform running the same model.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, full_time_platform_workers, payer,
    powerless, biographical, constrained, national).

% Work a few hours a week around school, caregiving, or another job and value the absence of a schedule, a supervisor, and a minimum-hours obligation. They gain earnings without an employment commitment and would lose flexibility if every engagement became a fixed-shift employment relationship. They carry the same per-mile costs and lack of injury coverage, though in smaller amounts and with other income to fall back on.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, casual_gig_workers, beneficiary,
    moderate, immediate, mobile, local).
narrative_ontology:stakeholder_secondary_role(employment_boundary__formalist_employment_reading, casual_gig_workers, payer).

% Order rides and deliveries at prices that do not carry the employer-side labor costs a taxi operator or a staffed restaurant would carry. They get fast, cheap, on-demand service, and they would absorb higher prices if the classification changed. Their exit is easy: they can take a taxi, use transit, or order from a business that employs its staff.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, platform_customers, beneficiary,
    organized, immediate, mobile, local).

% Collects no payroll tax or unemployment contributions from platform work, but pays out through Medicaid, subsidized health plans, uncompensated hospital care, and disability support when platform workers are injured or lose income. It has no seat where the classification is decided and cannot decline the obligation.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, public_insurance_and_safety_net, payer,
    institutional, generational, trapped, national).

% Employ people classified as employees, so they pay payroll taxes, unemployment insurance, injury premiums, minimum wage and overtime, and benefits. They compete for the same customers and the same workers against platforms carrying none of those costs, and they lobby either to level the field or to convert their own staffing to contractor models.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, traditional_employers, payer,
    organized, biographical, mobile, national).

% Bring wage-theft, misclassification, and safety claims for platform workers and would bargain collectively if those workers were employees. Under this boundary there is no employer of record to bargain with and no protected bargaining unit, so they work through litigation, legislation, and public campaigns instead, shut out of the determination that governs their members' rights.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, worker_advocacy_and_unions, excluded,
    organized, biographical, constrained, national).

% Administer and adjudicate the line: administrators issue guidance and enforcement actions, and courts apply common-law agency factors, economic-reality tests, or state ABC tests. Their answers shift with the administration in office and the jurisdiction, and they are bound by statutory language written before the platform economy existed. They can change where the line is drawn but not whether one exists.
narrative_ontology:constraint_stakeholder(employment_boundary__formalist_employment_reading, labor_agencies_and_courts, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(employment_boundary__formalist_employment_reading, gig_platform_operators).
narrative_ontology:fixing_cost_class(employment_boundary__formalist_employment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines a legally recognized employment relationship so a bundle of obligations has an identifiable bearer: wage payment and minimum terms, tax withholding and social-insurance contributions, injury compensation, vicarious liability toward third parties, and protected collective bargaining. It also lets firms match a flexible workforce to variable demand and lets workers take work without a fixed schedule.
% TRANSFER_FUNCTION: Moves labor and attention from workers to platforms and customers; money from customers to platforms; and a bundle of costs away from platforms onto workers (vehicles, fuel, equipment, connectivity, health coverage, unpaid waiting time, injury risk) and onto the public insurance system (health, disability, unemployment, uncompensated care). It also moves competitive advantage from employee-using firms to contractor-using firms.
% ABSENT_VOICES: Platform workers have no seat where the boundary is decided: no employer of record to bargain with, no protected bargaining unit, and no role in drafting the contracts that classify them; worker advocacy groups appear only as litigants and campaigners. The public insurance system, which absorbs the costs, has no standing in the classification determination at all. Both are represented here as excluded seats.
% DISAPPEARANCE_RATIONALE: If the boundary vanished overnight, every platform would owe payroll taxes, unemployment contributions, injury premiums, minimum wage and overtime; fares and delivery fees would rise; platforms that cannot absorb the costs would restructure or fail; workers would gain an earnings floor, injury coverage, and bargaining rights while losing schedule flexibility; and working-age enrollment in public insurance programs among platform workers would shrink. The on-demand economy is organized around this line, so its disappearance would reorganize prices, schedules, and public budgets.
% FOUNDING_PROBLEM: Industrial wage labor needed a legal category identifying who an employee is, so that obligations (tort liability, wage payment, injury compensation, tax withholding, collective bargaining) could attach to a responsible party as corporate organization took over the direction of work.
% FOUNDING_PROBLEM_CORROBORATION: Labor historians and administrative-law scholars outside the benefiting firms attest the founding problem's origin in vicarious liability and New Deal administration. The platforms attest the problem is still solved by this test, citing flexibility and earnings surveys; workers' associations, several state legislatures (California's ABC-test legislation), NLRB General Counsel opinions, and public insurance administrators attest the problem is live but the solution no longer fits an algorithmically managed workforce. No party outside the platform seat attests that full-time dependent workers are not exposed to the costs.
narrative_ontology:disappearance_verdict(employment_boundary__formalist_employment_reading, world_rearranges).
narrative_ontology:founding_problem_status(employment_boundary__formalist_employment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(employment_boundary__formalist_employment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(employment_boundary__formalist_employment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(employment_boundary__formalist_employment_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(employment_boundary__formalist_employment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(employment_boundary__formalist_employment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(employment_boundary__formalist_employment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from how the formalist boundary actually operates, not from its stated justification. Extractiveness is high (0.68 at the end of the interval) because the boundary removes a large, well-defined cost bundle (employer payroll taxes, unemployment contributions, injury premiums, wage floors, overtime) from the firms that direct the work, and pushes vehicle, equipment, health, and idle-time costs onto workers and onto public health and disability programs. Suppression is 0.58: there is no physical coercion, but mandatory arbitration, at-will deactivation, the absence of protected concerted activity for contractors, and income dependence make exit costly and voice hard. Theater is 0.45: the supervision element is applied as if the platform were a passive bulletin board while dispatch, incentive design, acceptance thresholds, and deactivation perform supervisory functions, so part of the test's operation is ceremonial repetition of a factory-era image. Accessibility collapse is 0.50: workers can switch platforms or move to a payroll employer, but they cannot leave the classification regime. Resistance is 0.68: state legislation, ballot campaigns, agency litigation, driver associations, wage-theft claims, and union campaigns all press against the line. All temporal series share one time grid (0, 6, 12, 18, 24, 30) so no metric's end-state value is substituted at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   From the platform seat the arrangement looks like matching: it supplies software, demand, and payment processing to people who chose to be their own bosses, and it avoids fixed costs for a workforce it cannot schedule. From the full-time worker's seat the same structure looks like an employer that directs, rates, disciplines, and deactivates without the obligations that come with direction. From the public insurance seat it looks like an untaxed revenue base with a fully socialized safety net. From the traditional employer's seat it looks like a competitor operating with a subsidy. The engine computes per-seat classifications from the structural data; the authored claim does not adjudicate between seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Platform operators sit near the beneficiary end: they collect the labor-cost savings and hold arbitrage-grade exit (restructure, relocate, license). Casual gig workers and customers are mobile beneficiaries: they gain flexibility or cheap service and can leave easily, so their effective extraction is damped. Full-time platform workers are targets: they bear the costs and their exit is constrained by income dependence, so they sit far toward the full-target end. The public insurance system is a target with no exit at all (trapped): it pays out without collecting contributions. Traditional employers are targets but mobile, since they can convert their own models, so they sit nearer the middle. Labor agencies are agenda-setters with constrained exit, bound by statute and precedent. No explicit directionality overrides are authored: the same-power institutional actors (platforms, insurance funds, agencies) are differentiated by their exit options rather than by an override, which is the derivation the structural data already supplies.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the formalist boundary still does the coordination work it was built for or whether its mandate has outlived its function. It is not a pure extraction story: a standard employment relationship genuinely coordinates wage exchange, tax withholding, injury pooling, and bargaining, and the boundary is what makes those obligations attach to someone. But the coordination function and the cost-shifting ride the same structure: the platform is coordinated with customers and workers while the workers and the insurance system pay. That is the hybrid signature rather than pure coordination or pure extraction. The genealogy is contested rather than dead, because the parties dispute whether algorithmic direction is the same problem in a new form; if it were recorded as dead while the disappearance verdict is world_rearranges, the mismatch would flag a zombie arrangement. That flag is not asserted here, and the omegas record what evidence would settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    employment_boundary_kernel_reading,
    'This constraint instantiates the formalist reading of the employment_boundary kernel. What would a sibling reading change structurally?',
    'Compare the sibling constraints'' authored structural data: the substantive reading relocates the dispositive element from contract form to economic dependence and algorithmic control, which would move platform workers from payer to employee-protected status and put the full obligation bundle on platforms; the hybrid reading keeps a third category with partial obligations.',
    'If either sibling reading is adopted, the platform seat''s position inverts (obligations instead of savings) and the public insurance seat''s burden declines.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(employment_boundary_kernel_reading, conceptual, 'Committer omega: this is one reading of a kernel, and the alternatives relocate the dispositive element.').

omega_variable(
    supervision_semantics_under_algorithmic_control,
    'Does dispatch, rating, acceptance-rate enforcement, and deactivation constitute ''direct supervision'' in the sense the boundary requires?',
    'Statutory and precedential interpretation of the supervision term, informed by records of how algorithmic management actually directs pace, route, and discipline.',
    'If algorithmic direction counts as supervision, the formalist test itself classifies most platform workers as employees and the reading collapses into its substantive sibling; if it does not, the boundary holds as written.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(supervision_semantics_under_algorithmic_control, conceptual, 'Whether software-mediated direction is supervision.').

omega_variable(
    consent_versus_dependence_in_victim_status,
    'Does contractual consent to flexibility convert cost-bearing into non-victimhood, and for whom?',
    'Separate stated-preference data for casual versus full-time dependent workers, combined with data on whether full-time workers have alternative employment available at comparable pay.',
    'If consent is thin or concentrated among casual workers, the victim set is structural for the dependent majority and the formalist justification covers only a minority of the workforce.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_versus_dependence_in_victim_status, conceptual, 'Whether choosing flexibility removes workers from the cost-bearing set.').

omega_variable(
    cost_incidence_platform_worker_state,
    'How much of the labor cost avoided by platforms lands on the public insurance system rather than on workers themselves?',
    'Actuarial estimates of forgone payroll tax, unemployment, and injury contributions, cross-checked against health-program enrollment, medical debt, and disability claims among platform workers.',
    'A large public share strengthens the public insurance seat as a primary target and supports mandatory contributions; a small public share leaves the costs concentrated privately on workers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_incidence_platform_worker_state, empirical, 'Split of externalized cost between workers and the state.').

omega_variable(
    flexibility_premium_empirical_value,
    'How much do platform workers actually value schedule flexibility, and is that value concentrated among casual rather than full-time dependent workers?',
    'Stated-preference studies, take-up of employment offers, and surveys comparing workers who shift between platform and payroll jobs.',
    'If the flexibility premium is small or concentrated among casual workers, the reading''s coordination justification covers only a minority of the affected workforce.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(flexibility_premium_empirical_value, empirical, 'Empirical size and distribution of the flexibility benefit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(employment_boundary__formalist_employment_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(empl_tr_t0, employment_boundary__formalist_employment_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(empl_tr_t6, employment_boundary__formalist_employment_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(empl_tr_t12, employment_boundary__formalist_employment_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(empl_tr_t18, employment_boundary__formalist_employment_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(empl_tr_t24, employment_boundary__formalist_employment_reading, theater_ratio, 24, 0.41).
narrative_ontology:measurement(empl_tr_t30, employment_boundary__formalist_employment_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(empl_be_t0, employment_boundary__formalist_employment_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(empl_be_t6, employment_boundary__formalist_employment_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(empl_be_t12, employment_boundary__formalist_employment_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(empl_be_t18, employment_boundary__formalist_employment_reading, base_extractiveness, 18, 0.59).
narrative_ontology:measurement(empl_be_t24, employment_boundary__formalist_employment_reading, base_extractiveness, 24, 0.64).
narrative_ontology:measurement(empl_be_t30, employment_boundary__formalist_employment_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(empl_su_t0, employment_boundary__formalist_employment_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(empl_su_t6, employment_boundary__formalist_employment_reading, suppression_requirement, 6, 0.36).
narrative_ontology:measurement(empl_su_t12, employment_boundary__formalist_employment_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(empl_su_t18, employment_boundary__formalist_employment_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(empl_su_t24, employment_boundary__formalist_employment_reading, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(empl_su_t30, employment_boundary__formalist_employment_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(employment_boundary__formalist_employment_reading, resource_allocation).
narrative_ontology:affects_constraint(employment_boundary__formalist_employment_reading, employment_boundary__substantive_employment_reading).
narrative_ontology:affects_constraint(employment_boundary__formalist_employment_reading, employment_boundary__hybrid_security_reading).

% DUAL FORMULATION NOTE:
% The employment_boundary kernel decomposes into three linked readings. Each story keeps one stable epsilon over the same standing arrangement (platform work under the contract-and-supervision boundary), assessed by that reading's own lights; the readings differ in where they locate the dispositive element, not in what they are measuring.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
