% ============================================================================
% CONSTRAINT STORY: income_support_conditionality__wage_subsidy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_conditionality__wage_subsidy_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: income_support_conditionality__wage_subsidy_reading
 *   human_readable: Unconditional Income Floor as Implicit Wage Subsidy
 *   domain: political_economy/labor_economics
 *
 * SUMMARY:
 *   An unconditional cash transfer guarantees every resident an income floor
 *   independent of employment, eligibility interviews, or work requirements.
 *   This reading asks what that floor does to the wage bargain at the bottom
 *   of the labor market. The floor is the lowest income a worker can obtain
 *   without a job, so employers setting wages in low-wage sectors face a
 *   workforce whose subsistence no longer depends on the wage they offer.
 *   Wages can settle toward the transfer level, and the transfer system
 *   absorbs payroll cost employers would otherwise bear. The coordination
 *   function is real: the transfer delivers income security without
 *   case-by-case policing. The capture is real too: the wage adjustment
 *   concentrates the benefit on employers who hire low-wage labor while the
 *   workers receiving the transfer bear the corresponding wage loss. Both run
 *   through the same structure and depend on the same tax-and-transfer
 *   machinery to hold, which is why this reading claims a hybrid rather than
 *   pure coordination or pure extraction. The reading assesses the standing
 *   arrangement as administered, not the arrangement its author would prefer.
 *
 * KEY AGENTS:
 *   - low_wage_workers: Primary target (powerless/constrained) â bear the wage adjustment while receiving the transfer
 *   - employers_of_low_wage_labor: Primary beneficiary (organized/mobile) â collect the transfer's effect through the wage bill
 *   - transfer_administration: Agenda setter (institutional/arbitrage) â sets and indexes the level but cannot see wage incidence
 *   - taxpayer_base: Secondary payer (organized/constrained) â funds the transfer through general taxation while also receiving it
 *   - non_wage_recipients: Beneficiary (powerless/constrained) â no employer stands between the payment and subsistence
 *   - labor_standards_enforcement: Excluded (institutional/constrained) â would couple the floor to the transfer, has no seat at the design table
 *   - labor_economists: Analytical observer (analytical/analytical) â the only seat with a method for separating worker retention from employer capture
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_conditionality__wage_subsidy_reading, 0.55).
domain_priors:suppression_score(income_support_conditionality__wage_subsidy_reading, 0.4).
domain_priors:theater_ratio(income_support_conditionality__wage_subsidy_reading, 0.26).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_conditionality__wage_subsidy_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(income_support_conditionality__wage_subsidy_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(income_support_conditionality__wage_subsidy_reading, theater_ratio, 0.26).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_conditionality__wage_subsidy_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(income_support_conditionality__wage_subsidy_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_conditionality__wage_subsidy_reading, tangled_rope).
narrative_ontology:human_readable(income_support_conditionality__wage_subsidy_reading, "Unconditional Income Floor as Implicit Wage Subsidy").
narrative_ontology:topic_domain(income_support_conditionality__wage_subsidy_reading, "political_economy/labor_economics").

domain_priors:requires_active_enforcement(income_support_conditionality__wage_subsidy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_conditionality__wage_subsidy_reading, '94f77f1c-0460-4a89-91e9-56a714f02b55').
narrative_ontology:cs_kernel_codification('94f77f1c-0460-4a89-91e9-56a714f02b55', formalized).
narrative_ontology:cs_authority_grounding('94f77f1c-0460-4a89-91e9-56a714f02b55', distributed).
narrative_ontology:cs_reading_relation('94f77f1c-0460-4a89-91e9-56a714f02b55', income_support_conditionality__freedom_floor_reading, influences).
narrative_ontology:cs_reading_relation('94f77f1c-0460-4a89-91e9-56a714f02b55', income_support_conditionality__dependency_trap_reading, coexists_with).
narrative_ontology:cs_axiom('94f77f1c-0460-4a89-91e9-56a714f02b55', foundational, wage_adjustment_captures_subsistence_transfer).
narrative_ontology:cs_axiom_status(wage_adjustment_captures_subsistence_transfer, holdable).
narrative_ontology:cs_axiom_grounding('94f77f1c-0460-4a89-91e9-56a714f02b55', wage_adjustment_captures_subsistence_transfer, empirically_contingent).
narrative_ontology:cs_axiom('94f77f1c-0460-4a89-91e9-56a714f02b55', secondary, labor_decommodification_requires_wage_floor_coupling).
narrative_ontology:cs_axiom_status(labor_decommodification_requires_wage_floor_coupling, holdable).
narrative_ontology:cs_axiom_grounding('94f77f1c-0460-4a89-91e9-56a714f02b55', labor_decommodification_requires_wage_floor_coupling, instrumental).
narrative_ontology:cs_created_at('94f77f1c-0460-4a89-91e9-56a714f02b55', '').
narrative_ontology:cs_kernel_id(income_support_conditionality__wage_subsidy_reading, income_support_conditionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_conditionality__wage_subsidy_reading, employers_of_low_wage_labor).
narrative_ontology:constraint_victim(income_support_conditionality__wage_subsidy_reading, low_wage_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_conditionality__wage_subsidy_reading, non_wage_recipients).
narrative_ontology:constraint_victim(income_support_conditionality__wage_subsidy_reading, taxpayer_base).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receive the transfer and work for wages the transfer allows to stay near or below subsistence. Their alternative to a job is the transfer alone, which is a floor and not an exit: it covers subsistence and nothing more, so refusing work means a minimal life rather than a bargaining position. The transfer is visible in their account each month; the wage they did not receive is not. They bear the adjustment as a flat paycheck while living costs already reflect the floor.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, low_wage_workers, payer,
    powerless, biographical, constrained, national).

% Hire in retail, logistics, food service, care, and hospitality. When a subsistence transfer guarantees the floor of a worker's income, the wage they must offer to fill a position no longer has to cover subsistence, so pay can stay flat or lag inflation while positions still fill. They do not administer the transfer; they collect its effect through the wage bill. Their exit is real: they can relocate, automate, or change the mix of labor they use.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, employers_of_low_wage_labor, beneficiary,
    organized, generational, mobile, national).

% Sets the benefit level, the indexation formula, and the payment machinery. Its mandate is income security and administrative simplification; it has no wage-setting authority and no data channel that would let it see whether the payment ends in wages or in payroll savings. It can raise, lower, or re-index the level, which is exactly the lever that determines how much of the payment employers can absorb.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, transfer_administration, agenda_setter,
    institutional, generational, arbitrage, national).

% Funds the transfer from general taxation while also receiving it, since the payment is universal; net contributors are the middle and upper deciles. They have no direct view of whether the money reaches workers or substitutes for payroll. The payment's popularity rests on the visible transfer rather than on its incidence.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, taxpayer_base, payer,
    organized, biographical, constrained, national).

% People outside the wage relation for long stretches: caregivers, students, disabled people, people between jobs. For them no employer stands between the payment and subsistence, so the transfer does exactly what it advertises. They are the group whose income security is unambiguously produced by the arrangement, and the group least represented in the debate about its labor-market effects.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, non_wage_recipients, beneficiary,
    powerless, biographical, constrained, national).

% Sets and enforces statutory wage floors and hours standards. It is not a party to transfer design and receives no incidence data from the transfer administration; when the transfer suppresses the wage, its floor binds less often and its inspections chase violations that matter less to workers whose subsistence is already covered. It would argue for coupling the floor to the transfer level, but it has no seat where the level is set.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, labor_standards_enforcement, excluded,
    institutional, generational, constrained, national).

% Study who actually bears the cost of transfers and wage floors. They are the only seat with a method for separating worker retention from employer capture, and they disagree: estimates range from near-zero to substantial pass-through into wages. They hold no stake in the level, but their estimates are what the readings of this kernel disagree about.
narrative_ontology:constraint_stakeholder(income_support_conditionality__wage_subsidy_reading, labor_economists, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_conditionality__wage_subsidy_reading, employers_of_low_wage_labor).
narrative_ontology:fixing_cost_class(income_support_conditionality__wage_subsidy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Guarantees a subsistence floor independent of conditions, so that people between jobs, caregiving, or unable to work do not have to prove destitution to live, and so that the administrative apparatus does not have to police eligibility case by case.
% TRANSFER_FUNCTION: Moves cash from the taxpayer base to all residents and, in the low-wage labor market, moves part of the wage bill from employers to the transfer system: workers accept lower pay when a floor is guaranteed, so the transfer substitutes for payroll the employer would otherwise have to pay.
% ABSENT_VOICES: Low-wage workers are absent from both wage-setting and transfer design; labor standards bodies are absent from the design table; the non-wage recipients who benefit most are absent from the labor-market debate. The seats that would object to the wage effect never sit where the benefit level is set.
% DISAPPEARANCE_RATIONALE: If the transfer vanished overnight, consumption at the bottom would collapse before wages adjusted, positions at current pay would go unfilled or pay would have to rise, and non-wage recipients would lose their entire income. The relationship that absorbs the shock is the wage bargain, which is why this reading treats the transfer as a wage subsidy.
% FOUNDING_PROBLEM: The conditional safety net left people without income when they did not satisfy eligibility rules, and it produced poverty traps, stigma, and heavy case-management costs at the point of need.
% FOUNDING_PROBLEM_CORROBORATION: The transfer administration attests the income-security problem is live, citing poverty rates and take-up; non-wage recipient groups corroborate the floor's function from their own seat. Employers contest the wage-capture mechanism, and no one inside the employer beneficiary set attests that the founding problem is solved. The only corroboration from outside the beneficiary set for the reading's central claim is the wage-incidence literature, and its estimates are disputed.
narrative_ontology:disappearance_verdict(income_support_conditionality__wage_subsidy_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_conditionality__wage_subsidy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_conditionality__wage_subsidy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_conditionality__wage_subsidy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_conditionality__wage_subsidy_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_conditionality__wage_subsidy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(income_support_conditionality__wage_subsidy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(income_support_conditionality__wage_subsidy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is set from the incidence claim: a substantial share of the transfer substitutes for wages rather than adding to worker income. Suppression (0.40) is the labor-market discipline the transfer permits rather than coercion it applies directly: no one is required to work, but the floor is set at subsistence, so exit from employment exists and does not bind. Theater (0.26) records the gap between the stated purpose (income security) and the wage effect: the payment is functional, but the poverty-reduction account of what it accomplishes is partly performative because the wage adjustment offsets the gain. Accessibility collapse (0.45): the transfer displaces informal support and conditional programs, but the wage relation remains available and the transfer is itself an exit from employment. Resistance (0.42): employers contest the incidence claim, labor standards bodies contest the design, and recipients have no organized channel to contest the level. The temporal series runs on one shared grid and traces a conditional, case-managed safety net (high suppression_requirement, low extractiveness) maturing into an unconditional floor (lower suppression_requirement, higher extractiveness): coercion moved out of the welfare office and into the wage relation.
 *
 * PERSPECTIVAL GAP:
 *   From the transfer administration's seat the arrangement is a straightforward income floor with a simple mandate: pay everyone, index the level, reduce stigma. From the employer's seat the floor is relief on the wage bill. From the low-wage worker's seat the transfer is visible and the wage loss is not: total compensation appears to rise when the payment arrives, and the adjustment is experienced as the market rate rather than as a transfer to the employer. From the labor standards body's seat the floor is an invisible variable when the statutory minimum is set. The engine computes each seat's type from power, exit, and role; the divergence is structural, not a difference of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   Employers of low-wage labor are the beneficiary set: they collect the transfer's effect through the wage bill, hold organized power, and are mobile across jurisdictions. Low-wage workers are the victim set: they bear the wage adjustment, hold no organized power, and their exit options are constrained, since the transfer is a floor set at subsistence rather than a bargaining position. Non-wage recipients sit nearest the full-beneficiary end: no employer stands between the payment and their subsistence. The taxpayer base is a payer seat with a mirrored beneficiary interest, since the payment is universal and the net cost falls on higher deciles. The administration is the agenda-setter: it can change the level and the indexation formula but cannot observe wage incidence. Labor standards enforcement is excluded: it would want the floor coupled to the transfer and is not a party to the design.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading this as pure coordination would stop at the floor: income is delivered, stigma falls, administration simplifies. Reading it as pure extraction would stop at the wage effect: the capture is a transfer to employers and the coordination account is cover. The hybrid classification holds both, because the coordination is genuine (especially for non-wage recipients) and the capture is genuine and asymmetric (employers, not recipients, collect the wage effect). The mandatrophy question is whether the coordination function has outlived its mandate: if the wage adjustment fully offsets the transfer for employed recipients, the income-security justification survives only for the non-wage population, and the arrangement persists on the strength of the employer benefit plus the payment's popularity. The R5 fields record this as contested rather than dead, because the income problem is attested as live from outside the beneficiary set while the capture claim rests on disputed incidence estimates. The receipt surface records employers as the gain flow and the cost of fixing as prohibitive: closing the capture means raising wage floors or extending sectoral bargaining against the organized interest that collects the gain, while retaining the payment for the non-wage recipients who depend on it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer,
    'This story is one reading of the income_support_conditionality kernel: which reading is it, and where does it diverge structurally from its siblings?',
    'Compare the three readings'' constraint files on the beneficiary set (employers in or out), the victim set, and the claimed type; wage-incidence evidence adjudicates between them empirically.',
    'If employer capture is small, this reading collapses toward the freedom-floor reading (employers leave the beneficiary set and the type moves toward rope); if capture is large, the freedom-floor reading''s mechanism is undermined and the dependency-trap reading''s employment premise is displaced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer, conceptual, 'Kernel-reading committer: this reading versus the freedom-floor and dependency-trap readings.').

omega_variable(
    incidence_share_ambiguity,
    'What share of the transfer is captured by employers through wage adjustment, and what share is retained by workers?',
    'Quasi-experimental incidence estimates, border-discontinuity designs, cross-jurisdiction variation in transfer levels, and low-wage wage series around implementation dates.',
    'High capture supports the hybrid or extraction-side classification; near-zero capture supports pure coordination and the freedom-floor reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_share_ambiguity, empirical, 'Whether the transfer lands in worker income or in employer payroll savings.').

omega_variable(
    institutional_coupling_counterfactual,
    'Is the wage effect a property of the unconditional transfer itself, or of the transfer operating without a coupled wage floor or sectoral bargaining?',
    'Compare jurisdictions with similar transfer levels but different wage-floor institutions, and observe wage compression after floor changes.',
    'If coupling is the cause, the measured cost is attributable to the missing wage floor rather than to the transfer, which shifts the victim and beneficiary structure toward the labor-standards regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_coupling_counterfactual, conceptual, 'Whether the transfer or the absent wage floor produces the suppression.').

omega_variable(
    subsistence_level_endogeneity,
    'Is the transfer level set by what employers pay, or do employers set wages against the transfer level?',
    'Trace benefit-setting history: legislative benchmarks (inflation, subsistence baskets) versus wage data, and examine who lobbies on the level.',
    'If employer wage policy drives the level, the beneficiary relation is strengthened; if the level is set independently, capture is a market-side adjustment only.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(subsistence_level_endogeneity, empirical, 'Direction of determination between the transfer level and low-wage pay.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_conditionality__wage_subsidy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t0, income_support_conditionality__wage_subsidy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(inco_tr_t5, income_support_conditionality__wage_subsidy_reading, theater_ratio, 5, 0.13).
narrative_ontology:measurement(inco_tr_t10, income_support_conditionality__wage_subsidy_reading, theater_ratio, 10, 0.16).
narrative_ontology:measurement(inco_tr_t15, income_support_conditionality__wage_subsidy_reading, theater_ratio, 15, 0.19).
narrative_ontology:measurement(inco_tr_t20, income_support_conditionality__wage_subsidy_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(inco_tr_t25, income_support_conditionality__wage_subsidy_reading, theater_ratio, 25, 0.24).
narrative_ontology:measurement(inco_tr_t30, income_support_conditionality__wage_subsidy_reading, theater_ratio, 30, 0.26).

% Extraction over time
narrative_ontology:measurement(inco_be_t0, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(inco_be_t5, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 5, 0.35).
narrative_ontology:measurement(inco_be_t10, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 10, 0.41).
narrative_ontology:measurement(inco_be_t15, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 15, 0.46).
narrative_ontology:measurement(inco_be_t20, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(inco_be_t25, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 25, 0.53).
narrative_ontology:measurement(inco_be_t30, income_support_conditionality__wage_subsidy_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(inco_su_t0, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(inco_su_t5, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 5, 0.49).
narrative_ontology:measurement(inco_su_t10, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 10, 0.46).
narrative_ontology:measurement(inco_su_t15, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 15, 0.44).
narrative_ontology:measurement(inco_su_t20, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 20, 0.42).
narrative_ontology:measurement(inco_su_t25, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 25, 0.41).
narrative_ontology:measurement(inco_su_t30, income_support_conditionality__wage_subsidy_reading, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_conditionality__wage_subsidy_reading, resource_allocation).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
