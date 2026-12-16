% ============================================================================
% CONSTRAINT STORY: income_support_conditionality__dependency_trap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_conditionality__dependency_trap_reading, []).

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
 *   constraint_id: income_support_conditionality__dependency_trap_reading
 *   human_readable: Unconditional Income Transfer as Dependency Trap
 *   domain: political_economy/social_policy/labor_economics
 *
 * SUMMARY:
 *   Unconditional income support is a standing arrangement that pays cash to
 *   households without work requirements, behavioral conditions, or time
 *   limits, funded from general taxation and administering a consumption
 *   floor. This reading assesses the arrangement as a dependency trap. Its
 *   short-run relief is granted; the claim is that the long-run structure is
 *   extractive: the reduction schedule taxes new earnings at high effective
 *   rates, exiting the program forfeits the insurance that made exit
 *   survivable, and long spells out of work depreciate skills, references,
 *   and networks so that re-entry wages fall. On this account the arrangement
 *   persists because its benefits are concentrated in the administering
 *   agencies and the advocacy coalition that defend it, while its costs fall
 *   diffusely on taxpayers and are borne in human capital by the recipients
 *   themselves.
 *
 * KEY AGENTS:
 *   - long_term_transfer_recipients: primary target (powerless/trapped) - bear the cost in lost human capital and autonomy
 *   - new_transfer_recipients: secondary target (powerless/constrained) - enter with exit costly but still open
 *   - net_taxpayers: funder target (moderate/constrained) - bear the fiscal cost without control
 *   - transfer_administering_agencies: agenda setter and beneficiary (institutional/constrained) - administer and defend the program
 *   - transfer_advocacy_coalition: beneficiary (organized/mobile) - organized voice and funding tied to expansion
 *   - working_poor_non_recipients: excluded (powerless/constrained) - just above the threshold, pay without receiving
 *   - unpaid_caregivers: excluded (powerless/constrained) - use the transfer for work the dependency account does not count
 *   - labor_economists: analytical observer (analytical/analytical) - produce the contested labor-supply evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_conditionality__dependency_trap_reading, 0.63).
domain_priors:suppression_score(income_support_conditionality__dependency_trap_reading, 0.58).
domain_priors:theater_ratio(income_support_conditionality__dependency_trap_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_conditionality__dependency_trap_reading, extractiveness, 0.63).
narrative_ontology:constraint_metric(income_support_conditionality__dependency_trap_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(income_support_conditionality__dependency_trap_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_conditionality__dependency_trap_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(income_support_conditionality__dependency_trap_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_conditionality__dependency_trap_reading, snare).
narrative_ontology:human_readable(income_support_conditionality__dependency_trap_reading, "Unconditional Income Transfer as Dependency Trap").
narrative_ontology:topic_domain(income_support_conditionality__dependency_trap_reading, "political_economy/social_policy/labor_economics").

domain_priors:requires_active_enforcement(income_support_conditionality__dependency_trap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_conditionality__dependency_trap_reading, '5f039cb1-68b6-4ce5-b734-119892c251f6').
narrative_ontology:cs_kernel_codification('5f039cb1-68b6-4ce5-b734-119892c251f6', formalized).
narrative_ontology:cs_authority_grounding('5f039cb1-68b6-4ce5-b734-119892c251f6', lineage).
narrative_ontology:cs_interpretation_layer_present('5f039cb1-68b6-4ce5-b734-119892c251f6').
narrative_ontology:cs_reading_relation('5f039cb1-68b6-4ce5-b734-119892c251f6', income_support_conditionality__freedom_floor_reading, influences).
narrative_ontology:cs_reading_relation('5f039cb1-68b6-4ce5-b734-119892c251f6', income_support_conditionality__wage_subsidy_reading, coexists_with).
narrative_ontology:cs_axiom('5f039cb1-68b6-4ce5-b734-119892c251f6', foundational, unconditional_transfer_reduces_labor_supply).
narrative_ontology:cs_axiom_status(unconditional_transfer_reduces_labor_supply, holdable).
narrative_ontology:cs_axiom_grounding('5f039cb1-68b6-4ce5-b734-119892c251f6', unconditional_transfer_reduces_labor_supply, empirically_contingent).
narrative_ontology:cs_axiom('5f039cb1-68b6-4ce5-b734-119892c251f6', foundational, reciprocal_contribution_conditions_legitimate_support).
narrative_ontology:cs_axiom_status(reciprocal_contribution_conditions_legitimate_support, holdable).
narrative_ontology:cs_axiom_grounding('5f039cb1-68b6-4ce5-b734-119892c251f6', reciprocal_contribution_conditions_legitimate_support, deontological).
narrative_ontology:cs_axiom('5f039cb1-68b6-4ce5-b734-119892c251f6', secondary, long_spell_nonemployment_degrades_human_capital).
narrative_ontology:cs_axiom_status(long_spell_nonemployment_degrades_human_capital, holdable).
narrative_ontology:cs_axiom_grounding('5f039cb1-68b6-4ce5-b734-119892c251f6', long_spell_nonemployment_degrades_human_capital, empirically_contingent).
narrative_ontology:cs_reference_frame('5f039cb1-68b6-4ce5-b734-119892c251f6', work_incentive_preserving_safety_net).
narrative_ontology:cs_drift_state('5f039cb1-68b6-4ce5-b734-119892c251f6', contemporary_unconditional_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5f039cb1-68b6-4ce5-b734-119892c251f6', '').
narrative_ontology:cs_kernel_id(income_support_conditionality__dependency_trap_reading, income_support_conditionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_conditionality__dependency_trap_reading, transfer_administering_agencies).
narrative_ontology:constraint_beneficiary(income_support_conditionality__dependency_trap_reading, transfer_advocacy_coalition).
narrative_ontology:constraint_victim(income_support_conditionality__dependency_trap_reading, long_term_transfer_recipients).
narrative_ontology:constraint_victim(income_support_conditionality__dependency_trap_reading, new_transfer_recipients).
narrative_ontology:constraint_victim(income_support_conditionality__dependency_trap_reading, net_taxpayers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_conditionality__dependency_trap_reading, long_term_transfer_recipients).
narrative_ontology:constraint_beneficiary(income_support_conditionality__dependency_trap_reading, new_transfer_recipients).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receive unconditional cash as their primary income and have been out of paid work for long spells. The transfer keeps consumption above destitution, but the reduction schedule claws it back as earnings rise, and leaving the program forfeits the insurance that makes a job search survivable. Long absence from work has eroded skills, references, and networks, so the labor market they would re-enter prices them lower than when they left. They do not set the program's rules and have no organized voice in its design.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, long_term_transfer_recipients, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(income_support_conditionality__dependency_trap_reading, long_term_transfer_recipients, beneficiary).

% Enter the transfer after a job loss, a care obligation, or a health shock. The cash is a genuine stopgap and exit is still imaginable, but the effective tax on new earnings begins immediately and losing the transfer at the eligibility threshold makes full-time work a net income gamble. Time spent in the program is the variable that decides whether they end up in the long-term seat.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, new_transfer_recipients, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(income_support_conditionality__dependency_trap_reading, new_transfer_recipients, beneficiary).

% Fund the transfer through taxation and receive no direct payment. They are diffuse and unorganized, carry the fiscal cost, and can respond only through voting, relocation, or tax planning. They do not control the benefit schedule, and their cost is spread thinly enough that sustained organized opposition is hard to build.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, net_taxpayers, payer,
    moderate, biographical, constrained, national).

% Administer eligibility, disbursement, and evaluation of the transfer. Their budgets, headcount, and institutional mission scale with the program, and the performance measures they publish are the ones used to justify its continuation. They can tighten or loosen conditionality and are the seat with the operational power to change the arrangement.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, transfer_administering_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Nonprofits, advocacy organizations, and political coalitions that campaign for expansion and defend the program against conditionality. Their funding, staff, and political capital are tied to the program's size and to the narrative that recipients are helped rather than harmed. They are the organized voice that the diffuse taxpayer seat lacks.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, transfer_advocacy_coalition, beneficiary,
    organized, biographical, mobile, national).

% Earn just above the eligibility threshold, receive nothing, and pay taxes while adjacent households receive the transfer. They face the same benefit cliff from the other side and would object that the arrangement rewards non-work over low-wage work, but they have no seat in the design conversation.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, working_poor_non_recipients, excluded,
    powerless, biographical, constrained, national).

% Use the unconditional transfer to fund care for children, elders, or disabled relatives. Their labor never appears as employment in the statistics the dependency account reads, so they would object that the measured idleness is in fact unpaid work, but they are represented neither in the evaluation nor in the policy debate.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, unpaid_caregivers, excluded,
    powerless, biographical, constrained, national).

% Estimate labor-supply and human-capital responses using randomized transfer experiments, natural experiments, and administrative earnings records. Their estimates are the contested evidence every other seat relies on, and their published disagreements (income effect versus cliff effect versus duration effect) are the empirical core of the dispute.
narrative_ontology:constraint_stakeholder(income_support_conditionality__dependency_trap_reading, labor_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_conditionality__dependency_trap_reading, transfer_administering_agencies).
narrative_ontology:fixing_cost_class(income_support_conditionality__dependency_trap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a consumption floor and income insurance without the verification, sanction, and eligibility-policing machinery that conditional relief requires; it covers care work, disability, and irregular employment that conditionality screens out, and it solves the administrative problem of separating the deserving from the undeserving poor.
% TRANSFER_FUNCTION: Moves cash from net taxpayers to transfer recipients; over long spells it also moves labor-market attachment and human capital out of the recipient population; and it moves budget, headcount, and political capital to the administering agencies and the advocacy coalition that defend it.
% ABSENT_VOICES: Working-poor households just above the eligibility threshold, who pay for the transfer without receiving it and face the same cliff; unpaid caregivers whose labor is invisible to employment statistics; and future recipients who will bear the skill-atrophy cost of today's spells but have no seat at the design table. Recipients are present as a category but not as an organized voice.
% DISAPPEARANCE_RATIONALE: If the transfer vanished overnight, recipient household consumption would collapse, measured labor supply would rise (most sharply among long-term recipients and secondary earners), administering agencies and advocacy organizations would lose budget and mission, and the political coalition would reorganize. The dependency-trap account predicts partial skill recovery and a shrinking long-term dependent population; other observers predict destitution and increased coercion into low-wage work. All accounts agree the world rearranges.
% FOUNDING_PROBLEM: Industrial-era destitution and uncovered income risk: mass unemployment, old-age poverty, and the administrative impossibility of separating the deserving from the undeserving poor under discretionary and conditional relief.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the welfare state and the agencies' own statutory reports attest that the destitution problem was real and partly addressed. Conditionality advocates and labor economists outside the beneficiary set attest that the arrangement now persists beyond its founding function and produces dependency; the advocacy coalition and administering agencies dispute that. Defenders inside the beneficiary set attest the problem remains live; no independent party attests that it is fully solved.
narrative_ontology:disappearance_verdict(income_support_conditionality__dependency_trap_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_conditionality__dependency_trap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_conditionality__dependency_trap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_conditionality__dependency_trap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_conditionality__dependency_trap_reading, 0.63, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_conditionality__dependency_trap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(income_support_conditionality__dependency_trap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(income_support_conditionality__dependency_trap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is set at 0.63: the transfer is a real income floor, but the reading's claim is that the recipient's long-run net position is negative and the taxpayer cost is uncompensated. Suppression is 0.58 - there is no police coercion, but the benefit cliff, the loss of insurance on exit, and the depreciation of marketable skills suppress exits in the structural sense. Accessibility collapse is 0.52: the alternative (steady full-time work with independent insurance) is not destroyed, but it is made expensive exactly at the margin where the recipient would choose it. Resistance is 0.38: recipients resist stigma rather than the program, and the loudest opposition comes from taxpayers and conditionality advocates, which is opposition to the arrangement rather than resistance by its targets. Theater ratio is 0.42: the cash transfer itself is functional, while the self-sufficiency narrative and the evaluation apparatus are increasingly performative relative to measured outcomes. Both authored series share one seven-point time grid across the interval; no suppression_requirement series is authored because the enforcement picture is static and the scalar suppression value already carries it. Metrics and claim are authored independently: the metrics are what I believe descriptively true of the arrangement, the claim is what this reading holds structurally, and the engine measures the divergence.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is coordination: a floor that prevents destitution plus an administrative machine that delivers it. From the long-term recipient seat the same structure is a trap - the floor becomes a ceiling on the earnings path and exit costs rise with duration. From the taxpayer seat it is extraction with no visible beneficiary. The excluded seats see the reverse of the dependency claim: the working poor just above the threshold see non-work rewarded, and caregivers see unpaid work miscounted as idleness. The engine computes these per-seat classifications from role, power, and exit; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Recipients are declared victims because they bear human-capital and autonomy costs, so their directionality sits toward the target end, pushed further by trapped or constrained exit. They are also secondary beneficiaries - they receive cash - which keeps them below the full-target pole; the derivation encodes both facts. Net taxpayers are victims with constrained exit and no benefit, so they also sit near the target end. The administering agencies and the advocacy coalition are declared beneficiaries and sit near the beneficiary end, with the agencies' institutional power making their seat the one that captures the arrangement's budget and mandate. No directionality overrides are authored: the structural declarations plus exit options already distinguish the seats, and an override would assert a correction the story does not need.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - destitution and uncovered income risk - is not dead; whether the arrangement still answers it is contested. The reading's claim is that the mandate has mutated: persistence is explained by the arrangement's beneficiaries rather than by its function, which is the mandatrophy signature. The classification matters because the same structural data could be read as coordination if recipients are net beneficiaries, or as a wage subsidy if employers capture the gain. Keeping the claim (snare) separate from the metrics (moderate extraction) lets the engine measure which reading the structure supports instead of baking the conclusion into the scores. Fixing cost is prohibitive: the statute is administratively easy to change, but the political coalition defending it and the immediate harm to recipients make the cost of fixing exceed the benefit for whoever could act.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This constraint is one reading (dependency_trap_reading) of the kernel income_support_conditionality. Which structural element do the readings disagree about?',
    'Same-referent comparison: all readings assess the same unconditional-support arrangement. The freedom_floor reading reassigns recipients to the beneficiary seat (decommodification); the wage_subsidy reading reassigns the gain to low-wage employers (wage suppression). The disagreement is located in beneficiary/victim assignment and in the sign of the recipient''s directionality, not in the arrangement itself.',
    'If the freedom_floor reading is correct, recipient d falls toward 0.0 and effective extraction inverts for the recipient seat; if the wage_subsidy reading is correct, gain_flow moves from the administering agencies to employers while the recipient remains a target. This reading''s snare classification holds only if the recipient is a net target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Where the kernel readings diverge structurally: beneficiary assignment and the sign of recipient directionality.').

omega_variable(
    labor_supply_and_human_capital_magnitude,
    'How large and persistent is the labor-supply response to unconditional transfers, and how much of it is income effect, benefit-cliff effect, or human-capital depreciation?',
    'Meta-analysis of randomized transfer experiments (negative income tax trials, Finland, GiveDirectly, Alaska dividend) combined with long-run administrative earnings records of recipients after exit.',
    'Small and self-reversing effects would make the dependency trap mostly a political narrative and push the computed type toward rope; large and persistent effects would support the snare reading. The effect decomposition decides whether the trap is an incentive artifact (fixable by changing the reduction schedule) or a human-capital process (not fixable by cash alone).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_supply_and_human_capital_magnitude, empirical, 'Magnitude and composition of the recipient labor-supply and skill response.').

omega_variable(
    suppression_mechanism_structural_vs_internalized,
    'Is the exit-suppression in this arrangement structural (benefit cliffs, loss of insurance, administrative burden) or internalized (learned helplessness, stigma, identity fused with the recipient role)?',
    'Post-exit trajectories: if labor supply and earnings recover quickly once the transfer is removed or the reduction schedule is flattened, the suppression was structural; if they persist after the barrier is gone, part of it is internalized.',
    'If internalized, effective suppression is higher than the structural measure and the trap is deeper than the benefit schedule implies; if structural, the arrangement is more reversible than the reading claims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_vs_internalized, empirical, 'Whether the trap''s suppression is carried by the rules or by the recipient.').

omega_variable(
    beneficiary_incidence,
    'Who captures the arrangement''s gains: recipients'' consumption, low-wage employers, the administering agencies, or the advocacy coalition?',
    'Incidence accounting combining recipient consumption gains, employer wage effects, agency budgets, and advocacy funding against taxpayer cost.',
    'If recipients capture most of the gain, this reading is a coordination story with a labor-supply cost; if employers or the administrative coalition capture it, the snare classification is confirmed but the gain_flow seat changes. The wage_subsidy reading is the employer-capture variant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence, empirical, 'Where the transfer''s value actually lands.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_conditionality__dependency_trap_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t0, income_support_conditionality__dependency_trap_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(inco_tr_t10, income_support_conditionality__dependency_trap_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(inco_tr_t20, income_support_conditionality__dependency_trap_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(inco_tr_t30, income_support_conditionality__dependency_trap_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(inco_tr_t40, income_support_conditionality__dependency_trap_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(inco_tr_t50, income_support_conditionality__dependency_trap_reading, theater_ratio, 50, 0.38).
narrative_ontology:measurement(inco_tr_t60, income_support_conditionality__dependency_trap_reading, theater_ratio, 60, 0.42).

% Extraction over time
narrative_ontology:measurement(inco_be_t0, income_support_conditionality__dependency_trap_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(inco_be_t10, income_support_conditionality__dependency_trap_reading, base_extractiveness, 10, 0.36).
narrative_ontology:measurement(inco_be_t20, income_support_conditionality__dependency_trap_reading, base_extractiveness, 20, 0.43).
narrative_ontology:measurement(inco_be_t30, income_support_conditionality__dependency_trap_reading, base_extractiveness, 30, 0.49).
narrative_ontology:measurement(inco_be_t40, income_support_conditionality__dependency_trap_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(inco_be_t50, income_support_conditionality__dependency_trap_reading, base_extractiveness, 50, 0.59).
narrative_ontology:measurement(inco_be_t60, income_support_conditionality__dependency_trap_reading, base_extractiveness, 60, 0.63).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(income_support_conditionality__dependency_trap_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_conditionality__dependency_trap_reading, resource_allocation).
narrative_ontology:affects_constraint(income_support_conditionality__dependency_trap_reading, income_support_conditionality__freedom_floor_reading).
narrative_ontology:affects_constraint(income_support_conditionality__dependency_trap_reading, income_support_conditionality__wage_subsidy_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of income_support_conditionality: dependency_trap_reading (this file), freedom_floor_reading, wage_subsidy_reading. The three readings share the referent (the unconditional-support arrangement) and differ in beneficiary/victim assignment and in the sign of the recipient's net position; they are separate constraints with separate epsilon values, not one constraint viewed from three angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
