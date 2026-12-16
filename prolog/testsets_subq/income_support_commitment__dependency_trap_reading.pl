% ============================================================================
% CONSTRAINT STORY: income_support_commitment__dependency_trap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_commitment__dependency_trap_reading, []).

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
 *   constraint_id: income_support_commitment__dependency_trap_reading
 *   human_readable: Unconditional Income Support as Dependency Trap
 *   domain: political_economy/social_policy
 *
 * SUMMARY:
 *   The income-support commitment is a standing arrangement in which the
 *   state transfers cash to people outside paid employment, financed by
 *   taxation. This reading holds that when the transfer is unconditional and
 *   open-ended it sets a floor against which work is priced: taking a job
 *   means losing the benefit, so the reward for working at the margin is
 *   small or negative. Recipients who respond by leaving the labor market
 *   lose the daily exercise of skills, the networks that route opportunity,
 *   and the record employers read as evidence of employability. Over time the
 *   transfer converts from a supplement into a substitute, and the population
 *   it supports becomes harder to move back into work. On this reading the
 *   cost lands on two parties at once: net taxpayers who fund the transfer,
 *   and long-term recipients whose earnings capacity is consumed by it. The
 *   scheme persists because the immediate beneficiaries are organized and
 *   vocal while the long-run costs are diffuse and delayed.
 *
 * KEY AGENTS:
 *   - income_support_legislature: agenda setter (institutional/constrained) â enacts levels and eligibility, takes credit for generosity, delegates the hard tradeoffs
 *   - welfare_administration: agenda setter and secondary beneficiary (institutional/constrained) â administers caseloads; budget and standing scale with program size
 *   - labor_market_exiting_recipients: primary beneficiary (powerless/constrained) â collect the transfer while reducing work; the short-run gain is real
 *   - long_term_dependent_recipients: primary target and nominal beneficiary (powerless/trapped) â collect cash but pay in foregone earnings capacity
 *   - working_taxpayers: primary target (organized/constrained) â finance the transfer as a diffuse class
 *   - low_wage_employers: secondary beneficiary (powerful/arbitrage) â hire from a pool whose reservation wage the transfer sets
 *   - future_taxpayers: excluded seat (powerless/trapped) â inherit the fiscal commitment with no voice
 *   - recipients_who_exited_to_work: excluded seat (powerless/mobile) â hold the exit evidence, no longer counted as recipients
 *   - economic_policy_researchers: analytical observer (analytical/analytical) â supply the elasticity estimates both sides cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_commitment__dependency_trap_reading, 0.48).
domain_priors:suppression_score(income_support_commitment__dependency_trap_reading, 0.55).
domain_priors:theater_ratio(income_support_commitment__dependency_trap_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_commitment__dependency_trap_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(income_support_commitment__dependency_trap_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(income_support_commitment__dependency_trap_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_commitment__dependency_trap_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(income_support_commitment__dependency_trap_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_commitment__dependency_trap_reading, tangled_rope).
narrative_ontology:human_readable(income_support_commitment__dependency_trap_reading, "Unconditional Income Support as Dependency Trap").
narrative_ontology:topic_domain(income_support_commitment__dependency_trap_reading, "political_economy/social_policy").

domain_priors:requires_active_enforcement(income_support_commitment__dependency_trap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_commitment__dependency_trap_reading, '99da49e7-3cdc-4e77-ba08-a9bca6dc51c0').
narrative_ontology:cs_kernel_codification('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', formalized).
narrative_ontology:cs_authority_grounding('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', extraction).
narrative_ontology:cs_interpretation_layer_present('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0').
narrative_ontology:cs_reading_relation('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', income_support_commitment__freedom_floor_reading, coexists_with).
narrative_ontology:cs_reading_relation('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', income_support_commitment__targeting_efficiency_reading, influences).
narrative_ontology:cs_axiom('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', foundational, reciprocity_conditions_legitimate_support).
narrative_ontology:cs_axiom_status(reciprocity_conditions_legitimate_support, holdable).
narrative_ontology:cs_axiom_grounding('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', reciprocity_conditions_legitimate_support, deontological).
narrative_ontology:cs_axiom('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', foundational, sustained_nonemployment_depreciates_human_capital).
narrative_ontology:cs_axiom_status(sustained_nonemployment_depreciates_human_capital, holdable).
narrative_ontology:cs_axiom_grounding('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', sustained_nonemployment_depreciates_human_capital, empirically_contingent).
narrative_ontology:cs_axiom('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', secondary, cash_transfer_alone_is_sufficient_reform_target).
narrative_ontology:cs_axiom_status(cash_transfer_alone_is_sufficient_reform_target, overridden).
narrative_ontology:cs_axiom_grounding('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', cash_transfer_alone_is_sufficient_reform_target, instrumental).
narrative_ontology:cs_reference_frame('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', reciprocity_conditioned_safety_net).
narrative_ontology:cs_drift_state('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', post_conditionality_relaxation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('99da49e7-3cdc-4e77-ba08-a9bca6dc51c0', '').
narrative_ontology:cs_kernel_id(income_support_commitment__dependency_trap_reading, income_support_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_commitment__dependency_trap_reading, labor_market_exiting_recipients).
narrative_ontology:constraint_beneficiary(income_support_commitment__dependency_trap_reading, welfare_administration).
narrative_ontology:constraint_beneficiary(income_support_commitment__dependency_trap_reading, low_wage_employers).
narrative_ontology:constraint_victim(income_support_commitment__dependency_trap_reading, working_taxpayers).
narrative_ontology:constraint_victim(income_support_commitment__dependency_trap_reading, long_term_dependent_recipients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_commitment__dependency_trap_reading, long_term_dependent_recipients).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts benefit levels, financing, and eligibility, and can change them by statute. It gets credit for generosity and is blamed for shortfalls, and it owns the tax side as well as the spending side. Detailed tradeoffs are delegated to agencies and courts while the political benefit of announcing expansions stays with the chamber. It faces concentrated lobbying from those who run and receive the program against diffuse pressure from those who pay for it.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, income_support_legislature, agenda_setter,
    institutional, generational, constrained, national).

% Runs eligibility, payment, and case management. Its budget, headcount, and organizational standing grow with caseload and with the complexity of the rules it applies. It holds the operational knowledge of how the scheme actually behaves and exercises discretion that legislation does not fully specify. It cannot set benefit levels, but it shapes who gets paid and how easily.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, welfare_administration, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(income_support_commitment__dependency_trap_reading, welfare_administration, beneficiary).

% Receive cash while reducing or ending paid work. In the short run their consumption and free time rise, and that gain is real and immediate. Returning to work means losing the transfer, often abruptly, and possibly accepting a wage below what the transfer plus incidental earnings provides. They are the least able to relocate, litigate, or wait out a bad year.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, labor_market_exiting_recipients, beneficiary,
    powerless, biographical, constrained, national).

% Receive the same transfer after a long spell out of work. Their skills are unused, their work networks have thinned, and their employment record reads to hiring managers as a gap. They collect cash and give up future earnings, job offers, and bargaining position. Exit is hardest from here, because the transfer has shifted from supplementing their income to substituting for it.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, long_term_dependent_recipients, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(income_support_commitment__dependency_trap_reading, long_term_dependent_recipients, beneficiary).

% Fund the transfer through taxes. Each pays a small share and the class pays a decisive total. They can vote and organize, and they can change residence or the form of their income only at real cost. They also live with the wage floor the transfer sets in low-wage labor markets, which cuts both ways: it may raise offers, and it may ration entry-level jobs.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, working_taxpayers, payer,
    organized, biographical, constrained, national).

% Hire from a labor pool whose reservation wage is partly set by the transfer. The availability of income support lets them fill positions at lower pay and reduces upward pressure on entry wages. They relocate operations readily and lobby on both benefit levels and labor rules.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, low_wage_employers, beneficiary,
    powerful, biographical, arbitrage, regional).

% Not yet voters. They will inherit whatever obligations the scheme accumulates and cannot decline them. Their interest enters the debate only through proxy arguments about solvency, and they are the least able of anyone to contest the present arrangement.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, future_taxpayers, excluded,
    powerless, generational, trapped, national).

% Left the rolls for employment. They know what exit costs in lost benefits, retraining, and time, and what it pays. Because they are no longer recipients, their testimony rarely enters the room where levels and phase-outs are set, and their evidence is treated as anecdote rather than data.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, recipients_who_exited_to_work, excluded,
    powerless, biographical, mobile, national).

% Estimate the labor-supply, poverty, and health effects of the transfer from randomized pilots, cross-state variation, and natural experiments. They have no direct claim on the money, but their numbers decide which arguments are treated as credible. They can publish, and they cannot compel either side to accept their estimates.
narrative_ontology:constraint_stakeholder(income_support_commitment__dependency_trap_reading, economic_policy_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_commitment__dependency_trap_reading, labor_market_exiting_recipients).
narrative_ontology:fixing_cost_class(income_support_commitment__dependency_trap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools income risk across people and time so that unemployment, disability, caregiving, or old age does not mean destitution; it also sustains demand in downturns and lets a worker refuse a job below a floor. That is the problem it solves, stated without evaluation.
% TRANSFER_FUNCTION: Moves purchasing power from net taxpayers, and from future taxpayers through accumulated obligations, to people outside employment, and moves administrative resources to the agencies and organizations that run and defend the scheme. In this reading it also moves labor supply away from the taxed sector and toward the supported sector.
% ABSENT_VOICES: Future taxpayers, who will service the commitment but have no vote; recipients who exited to work, whose direct testimony about the cost of exit no longer counts because they are not recipients; and the recipients' later selves, who bear the skill depreciation but are not present when enrollment decisions are made.
% DISAPPEARANCE_RATIONALE: If the commitment disappeared overnight, millions of households would lose their main income within a payment cycle, consumption would fall sharply, and both labor markets and the political order would reorganize around emergency provision. Whether that reorganization produced more employment or more destitution is contested, but nothing in the arrangement suggests the world would stay roughly the same.
% FOUNDING_PROBLEM: Industrial-era income insecurity: mass unemployment, old-age destitution, and the absence of any institution that pooled risk for workers whose earnings could stop through no fault of their own.
% FOUNDING_PROBLEM_CORROBORATION: Social historians of the founding statutes attest the original problem independently of the program's beneficiaries. Its current status is disputed from outside the beneficiary set: labor economists working from randomized negative-income-tax trials and the Finnish basic-income experiment attest a real but modest labor-supply response; dependency critics read the same estimates as evidence that the founding problem for able-bodied recipients is solved and the scheme now subsidizes non-participation; rights-based advocates read them as evidence the scheme is doing what it was built to do. No source outside the benefiting apparatus attests that the present unconditional design is the minimal solution to the founding problem.
narrative_ontology:disappearance_verdict(income_support_commitment__dependency_trap_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_commitment__dependency_trap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_commitment__dependency_trap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_commitment__dependency_trap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_commitment__dependency_trap_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_commitment__dependency_trap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(income_support_commitment__dependency_trap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(income_support_commitment__dependency_trap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set at 0.48 and rises across the interval: the transfer is a real movement of resources from the taxed to the supported population, and the reading's claim is that the movement grows as the benefit becomes a larger share of a recipient's attainable wage. Suppression is 0.55 at the end of the interval. It is not police coercion here; it is the closure of the work alternative as the benefit rises relative to the wage a recipient can command, including the implicit tax of benefit withdrawal. It is authored as rising because the period modeled is one of expanding entitlement and relaxed work-conditioning: the formal use of force declines while the economic closure of the exit rises. Theater is 0.36 and rises more slowly than extraction, consistent with a scheme whose announced purpose persists while its practical function drifts toward maintenance of non-participation. Accessibility collapse (0.45) is moderate: jobs exist and exit happens, but it is costly. Resistance (0.45) is moderate: the scheme is actively defended by organized recipients, administrators, and allied advocates, and actively attacked by fiscal critics. The interval abstracts thirty years of the scheme's development, scaled 0â30. All three series are authored on one shared grid (t = 0, 6, 12, 18, 24, 30) so no metric is sampled at a time point the others do not cover.
 *
 * PERSPECTIVAL GAP:
 *   The seats separate sharply. From the legislature and the administration, the scheme is a working institution whose continuation is routine. From the short-run recipient it is a raise. From the long-run recipient it is a ceiling: the benefit is worth more than the wage they can now command, and the wage they can command falls the longer they stay. From the taxpayer it is a bill with no visible counterpart. The reading asserts only that the long-term recipient's seat is where the sign flips; the engine computes the per-seat values from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Short-run exiting recipients collect cash without work and are powerless but not targeted: they sit near the beneficiary end. The administration's budget and standing scale with the scheme, so it sits near the beneficiary end despite being an agenda setter. Low-wage employers gain a workforce whose reservation wage is set by the transfer, with arbitrage-grade exit. Working taxpayers fund it, cannot exit cheaply, and have no direct claim on the transfer: they sit near the target end. Long-term recipients collect the same cash but pay in diminished earnings capacity and trapped exit, so their d is highest of anyone: the same transfer produces opposite signs at the recipient's two ends because what changes between them is the stock of human capital, not the flow of money. Future taxpayers and exited recipients are excluded rather than targeted: they have standing but no seat.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is the possibility that a mandate has outlived its function and persists by inertia. Claiming tangled_rope rather than snare keeps the coordination function in view: risk pooling is real and a pure-extraction label would miss it. Claiming tangled_rope rather than rope keeps the asymmetric incidence in view: the transfer is not financed by its beneficiaries, and the long-run costs land on people who did not choose them. The drift series is the mandatrophy evidence. Extraction and suppression rise while theater rises more slowly, which fits a scheme whose announced function persists while its practical function shifts toward maintenance of non-participation. The R5 interview records the same tension: the founding problem is contested rather than dead, so no capture flag is asserted on the strength of this story alone.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    labor_supply_response_magnitude,
    'How large is the labor-supply reduction caused by an unconditional transfer at realistic benefit levels?',
    'Randomized negative-income-tax trials, cross-state benefit variation, and the Finnish and Stockton basic-income experiments, pooled into participation elasticities by household type.',
    'If the response is small relative to the transfer, extractiveness falls and the arrangement moves toward the coordination end. If it is large and persistent, this reading''s extraction claim strengthens and the burden on the named targets grows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_supply_response_magnitude, empirical, 'Size of the work-disincentive effect.').

omega_variable(
    skill_atrophy_causality,
    'Is the earnings decline of long-term recipients caused by non-employment itself, or mostly by selection into non-employment?',
    'Longitudinal data on the same individuals around job loss and benefit take-up, plus policy discontinuities that extend or cut receipt for otherwise comparable people, and disposition-time experiments that return people to work.',
    'If mostly selection, the claim that recipients are harmed by the transfer weakens and they are better described as beneficiaries with poor outside options. If mostly atrophy, the dual beneficiary/target structure is confirmed and the long-term seat''s directionality stays high.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(skill_atrophy_causality, empirical, 'Causal attribution of earnings decline.').

omega_variable(
    kernel_reading_underdetermination,
    'Where is the harm of unconditional support located: in the recipient''s dependence on the transfer, or in the conditionality any alternative would impose? Which structural element do the readings actually disagree on?',
    'Hold the referent fixed (the standing transfer arrangement) and compare how each reading''s structural declarations change the computed classification. Identify which element, unconditionality, targeting, or labor-market effect, flips the result.',
    'This story is the dependency-trap reading. A sibling reading authors the same referent with low extractiveness and the recipient as beneficiary; another locates the question in recipient selection rather than in the transfer''s existence. If the recipient-autonomy framing is adopted, this story''s directionality for the long-term recipient inverts from target to beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Committer-frame under-determination across readings of the same kernel.').

omega_variable(
    employment_reduction_welfare_status,
    'When a recipient works less, is that harm (a foreclosed opportunity) or benefit (chosen leisure)?',
    'Survey and behavioral evidence on preferences and job search among recipients: do reduced hours reflect refusal of available jobs, or unavailability of jobs paying above the benefit?',
    'If reduced employment is mostly chosen, the beneficiary seat widens and the target claim narrows. If mostly involuntary, the trap claim is stronger and the long-term seat''s directionality rises further.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(employment_reduction_welfare_status, preference, 'Normative status of reduced employment.').

omega_variable(
    administrative_interest_in_expansion,
    'Does the administering apparatus have an institutional interest in maintaining or expanding caseloads independent of recipient welfare?',
    'Budget and staffing data, cross-agency comparisons, and studies of caseworker discretion and error rates.',
    'If yes, the agenda-setter seat is also a beneficiary and its directionality moves toward the beneficiary end. If no, the seat is a neutral administrator and the reading''s beneficiary structure rests on recipients and employers alone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(administrative_interest_in_expansion, empirical, 'Whether the administrator is a beneficiary in its own right.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_commitment__dependency_trap_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t0, income_support_commitment__dependency_trap_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(inco_tr_t6, income_support_commitment__dependency_trap_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(inco_tr_t12, income_support_commitment__dependency_trap_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(inco_tr_t18, income_support_commitment__dependency_trap_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(inco_tr_t24, income_support_commitment__dependency_trap_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(inco_tr_t30, income_support_commitment__dependency_trap_reading, theater_ratio, 30, 0.36).

% Extraction over time
narrative_ontology:measurement(inco_be_t0, income_support_commitment__dependency_trap_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(inco_be_t6, income_support_commitment__dependency_trap_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(inco_be_t12, income_support_commitment__dependency_trap_reading, base_extractiveness, 12, 0.38).
narrative_ontology:measurement(inco_be_t18, income_support_commitment__dependency_trap_reading, base_extractiveness, 18, 0.42).
narrative_ontology:measurement(inco_be_t24, income_support_commitment__dependency_trap_reading, base_extractiveness, 24, 0.45).
narrative_ontology:measurement(inco_be_t30, income_support_commitment__dependency_trap_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(inco_su_t0, income_support_commitment__dependency_trap_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(inco_su_t6, income_support_commitment__dependency_trap_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(inco_su_t12, income_support_commitment__dependency_trap_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(inco_su_t18, income_support_commitment__dependency_trap_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(inco_su_t24, income_support_commitment__dependency_trap_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(inco_su_t30, income_support_commitment__dependency_trap_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_commitment__dependency_trap_reading, resource_allocation).
narrative_ontology:affects_constraint(income_support_commitment__dependency_trap_reading, income_support_commitment__freedom_floor_reading).
narrative_ontology:affects_constraint(income_support_commitment__dependency_trap_reading, income_support_commitment__targeting_efficiency_reading).

% DUAL FORMULATION NOTE:
% The income_support_commitment kernel decomposes into readings that share a referent, the standing transfer arrangement, but differ in extractiveness and in beneficiary/target structure. The freedom-floor reading locates harm in conditionality and value in unconditionality; the targeting-efficiency reading locates the question in who receives rather than whether support is paid; this reading holds the transfer's unconditionality itself to be the mechanism of harm. Each is authored as its own constraint with its own Îµ and its own structural declarations, and they are linked rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
