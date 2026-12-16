% ============================================================================
% CONSTRAINT STORY: income_support_conditionality__freedom_floor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_conditionality__freedom_floor_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: income_support_conditionality__freedom_floor_reading
 *   human_readable: Unconditional Income Floor as Labor Exit Option
 *   domain: political_economy/social_policy/labor_economics
 *
 * SUMMARY:
 *   This is the freedom_floor_reading of kernel
 *   income_support_conditionality: a payment made without work requirements
 *   is read as decommodification, an exit option that raises the reservation
 *   wage and shifts the labor market's terms of trade toward workers. The
 *   referent for epsilon is the floor itself, the transfer instrument this
 *   reading names, not the conditional regime it opposes and not the fuller
 *   floor it would prefer; the conditional regime is a different constraint,
 *   and a reader who took it as the referent would author a much higher
 *   epsilon. The reading is contested: dependency_trap_reading reads the same
 *   transfer as a trap that erodes work incentives, and wage_subsidy_reading
 *   reads it as a subsidy that lets employers suppress wages. All three share
 *   a referent and disagree about incidence.
 *
 * KEY AGENTS:
 *   - low_wage_workers: primary beneficiary (powerless/constrained) - receives the floor and gains refusal capacity
 *   - workers_bound_by_work_requirements: primary beneficiary (powerless/trapped) - released from sanctions by unconditionality
 *   - unpaid_caregivers: beneficiary (powerless/identity_locked) - paid for work the wage relation does not recognize
 *   - employers_reliant_on_labor_compulsion: primary payer (powerful/mobile) - loses wage-setting power
 *   - high_income_net_contributors: payer (organized/mobile) - finances the transfer, also receives the demogrant
 *   - work_requirement_caseworkers: payer (moderate/constrained) - loses function
 *   - income_support_administrators: agenda setter (institutional/constrained) - administers the program
 *   - labor_economists: analytical observer (analytical/analytical) - measures the contest
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_conditionality__freedom_floor_reading, 0.34).
domain_priors:suppression_score(income_support_conditionality__freedom_floor_reading, 0.22).
domain_priors:theater_ratio(income_support_conditionality__freedom_floor_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_conditionality__freedom_floor_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(income_support_conditionality__freedom_floor_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(income_support_conditionality__freedom_floor_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_conditionality__freedom_floor_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(income_support_conditionality__freedom_floor_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_conditionality__freedom_floor_reading, rope).
narrative_ontology:human_readable(income_support_conditionality__freedom_floor_reading, "Unconditional Income Floor as Labor Exit Option").
narrative_ontology:topic_domain(income_support_conditionality__freedom_floor_reading, "political_economy/social_policy/labor_economics").

domain_priors:requires_active_enforcement(income_support_conditionality__freedom_floor_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_conditionality__freedom_floor_reading, '7f213ffe-61fb-4f2f-b936-723fbc8f6024').
narrative_ontology:cs_kernel_codification('7f213ffe-61fb-4f2f-b936-723fbc8f6024', formalized).
narrative_ontology:cs_authority_grounding('7f213ffe-61fb-4f2f-b936-723fbc8f6024', distributed).
narrative_ontology:cs_reading_relation('7f213ffe-61fb-4f2f-b936-723fbc8f6024', income_support_conditionality__dependency_trap_reading, coexists_with).
narrative_ontology:cs_reading_relation('7f213ffe-61fb-4f2f-b936-723fbc8f6024', income_support_conditionality__wage_subsidy_reading, influences).
narrative_ontology:cs_axiom('7f213ffe-61fb-4f2f-b936-723fbc8f6024', foundational, labor_power_is_not_a_commodity).
narrative_ontology:cs_axiom_status(labor_power_is_not_a_commodity, holdable).
narrative_ontology:cs_axiom_grounding('7f213ffe-61fb-4f2f-b936-723fbc8f6024', labor_power_is_not_a_commodity, deontological).
narrative_ontology:cs_axiom('7f213ffe-61fb-4f2f-b936-723fbc8f6024', secondary, unconditional_floor_raises_reservation_wage).
narrative_ontology:cs_axiom_status(unconditional_floor_raises_reservation_wage, holdable).
narrative_ontology:cs_axiom_grounding('7f213ffe-61fb-4f2f-b936-723fbc8f6024', unconditional_floor_raises_reservation_wage, empirically_contingent).
narrative_ontology:cs_axiom('7f213ffe-61fb-4f2f-b936-723fbc8f6024', secondary, reciprocity_justifies_work_conditionality).
narrative_ontology:cs_axiom_status(reciprocity_justifies_work_conditionality, overridden).
narrative_ontology:cs_axiom_grounding('7f213ffe-61fb-4f2f-b936-723fbc8f6024', reciprocity_justifies_work_conditionality, conventional).
narrative_ontology:cs_reference_frame('7f213ffe-61fb-4f2f-b936-723fbc8f6024', unconditional_labor_exit_floor).
narrative_ontology:cs_drift_state('7f213ffe-61fb-4f2f-b936-723fbc8f6024', contemporary_workfare_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7f213ffe-61fb-4f2f-b936-723fbc8f6024', '').
narrative_ontology:cs_kernel_id(income_support_conditionality__freedom_floor_reading, income_support_conditionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_conditionality__freedom_floor_reading, low_wage_workers).
narrative_ontology:constraint_beneficiary(income_support_conditionality__freedom_floor_reading, workers_bound_by_work_requirements).
narrative_ontology:constraint_beneficiary(income_support_conditionality__freedom_floor_reading, unpaid_caregivers).
narrative_ontology:constraint_victim(income_support_conditionality__freedom_floor_reading, employers_reliant_on_labor_compulsion).
narrative_ontology:constraint_victim(income_support_conditionality__freedom_floor_reading, high_income_net_contributors).
narrative_ontology:constraint_victim(income_support_conditionality__freedom_floor_reading, work_requirement_caseworkers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_conditionality__freedom_floor_reading, high_income_net_contributors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receive the floor unconditionally and use it as a fallback. Their reservation wage rises, so a job paying less than the floor plus the disutility of the work no longer has to be accepted. They still face housing costs, discrimination, and thin local labor markets, so the exit is real but partial.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, low_wage_workers, beneficiary,
    powerless, biographical, constrained, national).

% Hold support only by satisfying hours requirements, reporting duties, and sanctions. Under the floor the conditionality that binds them is removed; under the present arrangement they must accept whatever job clears the requirement or lose subsistence. Their exit is from the conditionality regime, not from the labor market.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, workers_bound_by_work_requirements, beneficiary,
    powerless, biographical, trapped, national).

% Perform work the wage relation does not pay for. The floor is the only income that recognizes the work without requiring them to leave it. Their exit is blocked less by law than by the relationship itself: the person they care for cannot be handed off.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, unpaid_caregivers, beneficiary,
    powerless, biographical, identity_locked, national).

% Set terms in sectors where turnover is cheap and the fallback is destitution. The floor raises the wage they must offer and removes the sanction that made the offer takeable. They can absorb it, automate, relocate, or raise prices; their losses are concentrated in the low-wage margin, not in their existence.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, employers_reliant_on_labor_compulsion, payer,
    powerful, biographical, mobile, national).

% Pay more in tax than they receive in transfer. They also receive the demogrant and benefit from a less desperate labor market around them. Their net position is negative in cash and ambiguous in kind, and they can move or restructure income if the burden rises.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, high_income_net_contributors, payer,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(income_support_conditionality__freedom_floor_reading, high_income_net_contributors, beneficiary).

% Administer the conditions, verify hours, and impose sanctions. The floor removes their function while leaving them employed in an agency whose mandate shrinks. Their skills are specific to the apparatus they would lose.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, work_requirement_caseworkers, payer,
    moderate, biographical, constrained, regional).

% Set the level, the eligibility rules, and the conditions, and defend the program's legitimacy against both expansion and retrenchment. Their institutional survival is tied to the arrangement's continuation, which makes them a partial beneficiary of whatever form it takes.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, income_support_administrators, agenda_setter,
    institutional, generational, constrained, national).

% Measure reservation wages, labor supply responses, and incidence. Their estimates decide which reading gets empirical standing, and each reading hands them a different quantity to measure.
narrative_ontology:constraint_stakeholder(income_support_conditionality__freedom_floor_reading, labor_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_conditionality__freedom_floor_reading, low_wage_workers).
narrative_ontology:fixing_cost_class(income_support_conditionality__freedom_floor_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a common exit option: no one has to accept a job on any terms to avoid destitution. Individually, refusing a bad job is irrational when the alternative is loss of subsistence; held in common, refusal is affordable, and the reservation wage is set by the floor rather than by desperation. It also pays for care work that the wage relation does not.
% TRANSFER_FUNCTION: Moves income from net contributors, including the surplus employers capture from compelled labor, to all residents, and moves bargaining power from employers to workers by raising the fallback.
% ABSENT_VOICES: Non-citizen residents and undocumented workers, who under most floor designs are excluded from the transfer, would object from outside the conversation; so would future taxpayers if the floor is debt-financed. The 'dependent' of the sibling readings is present only as a statistic, not as a seat.
% DISAPPEARANCE_RATIONALE: If the floor vanished overnight, the reservation wage would fall back to the compulsion level within months: low-wage employers would restore terms the floor currently makes expensive, caregivers would return to unpaid dependency, and the work-requirement apparatus would regain its function. The labor market's terms of trade, not its existence, would rearrange.
% FOUNDING_PROBLEM: Wage labor with no alternative to employment forces workers to accept terms set by whoever controls access to subsistence, and the unemployed discipline the employed downward.
% FOUNDING_PROBLEM_CORROBORATION: Labor economists studying monopsony and reservation wages corroborate the mechanism from outside the beneficiary set, and employer associations attest the same mechanism while disputing its valence, describing it as labor shortage rather than compulsion. Comparisons of jurisdictions with and without a floor provide external attestation. No party outside the beneficiary set attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(income_support_conditionality__freedom_floor_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_conditionality__freedom_floor_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_conditionality__freedom_floor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_conditionality__freedom_floor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_conditionality__freedom_floor_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_conditionality__freedom_floor_reading_tests).
:- end_tests(income_support_conditionality__freedom_floor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Epsilon is 0.34: the transfer is real and someone pays for it, so extraction is not negligible, but under this reading most of it is corrective of a prior appropriation rather than rent layered on coordination. Suppression is 0.22: the floor imposes no work requirement, no behavioral condition, and no sanction, so its coercion is the tax and the administrative residue, not the governance of conduct. Theater is 0.36: delivery is cheap and functional, but the political production around the floor (pilots, framing, the perpetual demonstration project) runs well ahead of what is delivered. Accessibility collapse is 0.30: the floor opens alternatives rather than closing them; only the tax is inescapable. Resistance is 0.58: employers who rely on labor compulsion, workfare coalitions, and fiscal opponents actively contest it. The measurement series run on one shared grid, so every metric is authored at every examined time point and the final values are the base properties.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the low-wage worker seat the floor is an exit option; from the employer seat the same structure is a cost imposed by a transfer they cannot refuse; from the caseworker seat it is the dissolution of a function; from the administrator seat it is a mandate to defend. The reading's rope claim is the worker seat's description, and the employer seat's description of the same constraint is a snare in which they pay. Neither seat is wrong about the structure; they are positioned differently in it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get d near 0: low-wage workers, workers bound by work requirements, and unpaid caregivers all receive the floor and none of them administer it. Victims get d near 1: employers reliant on labor compulsion lose wage-setting power, high-income net contributors lose cash, and work-requirement caseworkers lose their function. The net contributor is the awkward seat, a payer in cash and a recipient of the same demogrant, so the derivation will place them nearer the target end than their felt position. gain_flow names low_wage_workers because the reading's specific claim is that the decommodification gain accrues to the seat with the least exit, even though the cash receipt is universal.
 *
 * MANDATROPHY ANALYSIS:
 *   The conditionality apparatus is the mandatrophic element in the surrounding system: its founding problem, that support might undermine work, is contested at best, and on this reading it is dead while the apparatus persists because it employs people and serves employer interests. The distinction matters for the R5 fields: founding_problem_status is 'live' here because the floor's own founding problem, labor compulsion, is live. The two founding problems must not be conflated, or the mismatch check would read a zombie in the wrong place.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the income_support_conditionality kernel describes the transfer''s incidence: decommodification (this reading), dependency (dependency_trap_reading), or employer subsidy (wage_subsidy_reading)?',
    'Quasi-experimental comparison of jurisdictions that introduce or remove unconditional transfers, measuring reservation wages, labor supply, and employer wage responses together rather than separately.',
    'If the dependency_trap reading holds, the constraint is a snare whose victims are the recipients; if the wage_subsidy reading holds, employers are beneficiaries rather than the payers named here, and the directionality inverts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, empirical, 'One reading of kernel income_support_conditionality; siblings are dependency_trap_reading and wage_subsidy_reading, and the disagreement is located at the incidence of the transfer.').

omega_variable(
    transfer_incidence,
    'Does the transfer raise the worker reservation wage, or is it absorbed into lower pre-transfer wages?',
    'Incidence estimates across labor markets with different degrees of monopsony; if employers absorb it, wages fall roughly one-for-one with the transfer.',
    'Absorption would move the employer seat from payer to beneficiary and invert this reading''s beneficiary/victim structure without changing the transfer''s amount.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transfer_incidence, empirical, 'Whether the recipient or the employer captures the transfer.').

omega_variable(
    employer_cost_status,
    'Is the cost borne by employers a genuine extraction, or the removal of an appropriation over labor they did not own?',
    'Normative analysis of the counterfactual baseline: whether the wage set under compulsion is a legitimate entitlement or a capture of the worker''s fallback gap.',
    'If the employer''s loss is removed appropriation, the victim set empties and the constraint is a pure rope; if it is extraction, the constraint is a tangled rope with employers as payers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(employer_cost_status, conceptual, 'Whether employer losses count as extraction or as the end of one.').

omega_variable(
    epsilon_referent_under_partial_conditionality,
    'Is the arrangement under contest the unconditional floor or the conditional regime that surrounds it?',
    'Fix the referent before comparing readings: assess the same instrument, floor or conditional program, across all three readings.',
    'Assessing the conditional regime would raise epsilon sharply and turn this into a snare claim; assessing the floor yields the moderate epsilon authored here.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(epsilon_referent_under_partial_conditionality, conceptual, 'Referent choice for epsilon in a partially conditional income support system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_conditionality__freedom_floor_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t0, income_support_conditionality__freedom_floor_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(inco_tr_t6, income_support_conditionality__freedom_floor_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(inco_tr_t12, income_support_conditionality__freedom_floor_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(inco_tr_t18, income_support_conditionality__freedom_floor_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(inco_tr_t24, income_support_conditionality__freedom_floor_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(inco_tr_t30, income_support_conditionality__freedom_floor_reading, theater_ratio, 30, 0.36).

% Extraction over time
narrative_ontology:measurement(inco_be_t0, income_support_conditionality__freedom_floor_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(inco_be_t6, income_support_conditionality__freedom_floor_reading, base_extractiveness, 6, 0.19).
narrative_ontology:measurement(inco_be_t12, income_support_conditionality__freedom_floor_reading, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(inco_be_t18, income_support_conditionality__freedom_floor_reading, base_extractiveness, 18, 0.28).
narrative_ontology:measurement(inco_be_t24, income_support_conditionality__freedom_floor_reading, base_extractiveness, 24, 0.31).
narrative_ontology:measurement(inco_be_t30, income_support_conditionality__freedom_floor_reading, base_extractiveness, 30, 0.34).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(income_support_conditionality__freedom_floor_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_conditionality__freedom_floor_reading, resource_allocation).
narrative_ontology:affects_constraint(income_support_conditionality__freedom_floor_reading, income_support_conditionality__dependency_trap_reading).
narrative_ontology:affects_constraint(income_support_conditionality__freedom_floor_reading, income_support_conditionality__wage_subsidy_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel income_support_conditionality. Family members share the referent, the income support arrangement, and differ in incidence assumptions, so they carry different epsilon values by the epsilon-invariance principle: the readings are not one constraint seen from three angles but three constraints over one arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
