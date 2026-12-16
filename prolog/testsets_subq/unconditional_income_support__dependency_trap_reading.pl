% ============================================================================
% CONSTRAINT STORY: unconditional_income_support__dependency_trap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unconditional_income_support__dependency_trap_reading, []).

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
 *   constraint_id: unconditional_income_support__dependency_trap_reading
 *   human_readable: Unconditional Income Support as Dependency Trap
 *   domain: political_economy/social_policy/welfare_state_theory
 *
 * SUMMARY:
 *   Under this reading, unconditional income support is a financed transfer
 *   whose universality is a political device rather than a poverty
 *   instrument. Every adult receives the same payment, the payment is
 *   financed by broad taxation, and the programs that delivered more to the
 *   neediest are consolidated into it. The reading's claim is that the result
 *   rewards non-employment, crowds out targeted aid, and redistributes
 *   upward: households that need least receive the most in absolute terms,
 *   while the working poor lose benefits worth more than the flat amount.
 *   This file authors one reading of its kernel with its own extractiveness
 *   and its own beneficiary and victim structure, not an average across
 *   readings.
 *
 * KEY AGENTS:
 *   - affluent_transfer_recipients: beneficiary (powerful/arbitrage) - receive the payment without needing it and can structure their tax side
 *   - ubi_advocacy_coalition: beneficiary and agenda setter (organized/mobile) - accumulate political capital from universality
 *   - working_poor_households: primary target (powerless/constrained) - lose targeted aid worth more than the flat payment
 *   - net_taxpaying_households: payer (moderate/constrained) - finance the net cost and cannot individually opt out
 *   - welfare_state_policymakers: agenda setter (institutional/mobile) - design and administer the transfer
 *   - disability_support_claimants: excluded (powerless/trapped) - would object but are not seated at the table
 *   - pilot_evaluation_researchers: analytical observer (analytical/analytical) - estimate the effects both sides cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unconditional_income_support__dependency_trap_reading, 0.76).
domain_priors:suppression_score(unconditional_income_support__dependency_trap_reading, 0.58).
domain_priors:theater_ratio(unconditional_income_support__dependency_trap_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unconditional_income_support__dependency_trap_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(unconditional_income_support__dependency_trap_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(unconditional_income_support__dependency_trap_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unconditional_income_support__dependency_trap_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(unconditional_income_support__dependency_trap_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unconditional_income_support__dependency_trap_reading, snare).
narrative_ontology:human_readable(unconditional_income_support__dependency_trap_reading, "Unconditional Income Support as Dependency Trap").
narrative_ontology:topic_domain(unconditional_income_support__dependency_trap_reading, "political_economy/social_policy/welfare_state_theory").

domain_priors:requires_active_enforcement(unconditional_income_support__dependency_trap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unconditional_income_support__dependency_trap_reading, '58bad0a8-9c49-4237-b486-117d5ab6c136').
narrative_ontology:cs_kernel_codification('58bad0a8-9c49-4237-b486-117d5ab6c136', distributed).
narrative_ontology:cs_authority_grounding('58bad0a8-9c49-4237-b486-117d5ab6c136', extraction).
narrative_ontology:cs_interpretation_layer_present('58bad0a8-9c49-4237-b486-117d5ab6c136').
narrative_ontology:cs_reading_relation('58bad0a8-9c49-4237-b486-117d5ab6c136', unconditional_income_support__freedom_floor_reading, coexists_with).
narrative_ontology:cs_reading_relation('58bad0a8-9c49-4237-b486-117d5ab6c136', unconditional_income_support__universality_paradox_reading, influences).
narrative_ontology:cs_axiom('58bad0a8-9c49-4237-b486-117d5ab6c136', foundational, cash_without_condition_weakens_work_attachment).
narrative_ontology:cs_axiom_status(cash_without_condition_weakens_work_attachment, holdable).
narrative_ontology:cs_axiom_grounding('58bad0a8-9c49-4237-b486-117d5ab6c136', cash_without_condition_weakens_work_attachment, empirically_contingent).
narrative_ontology:cs_axiom('58bad0a8-9c49-4237-b486-117d5ab6c136', secondary, universal_payment_regressive_incidence).
narrative_ontology:cs_axiom_status(universal_payment_regressive_incidence, holdable).
narrative_ontology:cs_axiom_grounding('58bad0a8-9c49-4237-b486-117d5ab6c136', universal_payment_regressive_incidence, instrumental).
narrative_ontology:cs_reference_frame('58bad0a8-9c49-4237-b486-117d5ab6c136', conditional_targeted_safety_net).
narrative_ontology:cs_drift_state('58bad0a8-9c49-4237-b486-117d5ab6c136', universal_cash_expansion_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('58bad0a8-9c49-4237-b486-117d5ab6c136', '').
narrative_ontology:cs_kernel_id(unconditional_income_support__dependency_trap_reading, unconditional_income_support).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unconditional_income_support__dependency_trap_reading, affluent_transfer_recipients).
narrative_ontology:constraint_beneficiary(unconditional_income_support__dependency_trap_reading, ubi_advocacy_coalition).
narrative_ontology:constraint_victim(unconditional_income_support__dependency_trap_reading, working_poor_households).
narrative_ontology:constraint_victim(unconditional_income_support__dependency_trap_reading, net_taxpaying_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receive the same unconditional payment as every other adult while their tax exposure is manageable through structuring, timing, and professional advice. The payment is a windfall they do not need, and their political support is cheap because the net cost falls on the broad tax base rather than on them. They can shift income across years and jurisdictions, so the arrangement is close to a pure receipt from where they stand.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, affluent_transfer_recipients, beneficiary,
    powerful, biographical, arbitrage, national).

% Policy entrepreneurs, foundations, and advocacy organizations that accumulate agenda access, funding, and institutional standing from the universality of the benefit. They do not receive the cash as such; they receive political capital from the coalition that universality creates, and they shape which designs are considered. Their exit is mobile because they can pivot to another design or another issue if the coalition shifts.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, ubi_advocacy_coalition, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(unconditional_income_support__dependency_trap_reading, ubi_advocacy_coalition, agenda_setter).

% Net losers under this reading: the targeted programs they rely on (housing, food, care-linked support) are consolidated into a flat payment worth less than the package it replaces, while their tax exposure is not zero. They can move, work more, or organize, but each exit is costly and the replacement of targeted aid reduces their outside options. The arrangement presents itself to them as a benefit while narrowing what they can actually fall back on.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, working_poor_households, payer,
    powerless, biographical, constrained, national).

% Finance the net transfer after offsets, on the order of the reading's estimate of one point four trillion dollars. They cannot individually opt out of the tax base; exit means leaving the jurisdiction. Their costs are diffuse and their leverage runs through elections rather than direct refusal, which is why the arrangement can persist against their interest.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, net_taxpaying_households, payer,
    moderate, generational, constrained, national).

% Design and administer the transfer, set the benefit level, and decide which targeted programs are folded into it. They face the coalition's pressure and the fiscal constraint, and they are the seat that could change the arrangement, though the political cost of reversal is high. Their exit is mobile because they can alter the design or move to another institution.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, welfare_state_policymakers, agenda_setter,
    institutional, generational, mobile, national).

% Need-tiered claimants who would object that a flat payment cannot substitute for care-linked and disability-linked support. They are not seated in the design coalition, and their exit is effectively trapped because they cannot work their way into the universal payment's adequacy. Their objection reaches the record through advocates rather than through the negotiating table.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, disability_support_claimants, excluded,
    powerless, biographical, trapped, national).

% Study the pilots and estimate employment and distributional effects. They neither collect the transfer nor pay it; their authority is technical and contested, and their estimates feed both the coalition's case and the dependency-trap critique. They can analyze any design and leave any single policy dispute.
narrative_ontology:constraint_stakeholder(unconditional_income_support__dependency_trap_reading, pilot_evaluation_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unconditional_income_support__dependency_trap_reading, affluent_transfer_recipients).
narrative_ontology:fixing_cost_class(unconditional_income_support__dependency_trap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Delivers a simple, non-stigmatizing cash floor: one payment, no eligibility machinery, no cliff effects, and income continuity across job loss, caregiving, or self-employment. The coordination problem is income security with low administrative overhead and without paternalistic gatekeeping.
% TRANSFER_FUNCTION: Moves cash from the broad tax base to every adult, including affluent households, while consolidating or replacing targeted benefits that low-income households currently receive. The reading's claim is that the net movement runs upward rather than toward the poor, because the flat payment is smaller than the targeted package at the bottom and larger than the net tax at the top.
% ABSENT_VOICES: Disability and care claimants, and working-poor recipients themselves, would object that a flat payment is not equivalent to need-tiered support. They are not seated at the design table; their objections reach the record through advocates and benefit administrators rather than through the coalition.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would force reinstatement of means-tested programs, sharply reduce household income at the bottom of the distribution, and collapse the advocacy coalition. The welfare state would reorganize around targeted administration rather than around the universal payment.
% FOUNDING_PROBLEM: The welfare patchwork produced gaps, stigma, administrative burden, and cliff effects, and left people without income when work disappeared.
% FOUNDING_PROBLEM_CORROBORATION: The advocacy coalition attests the problem is live, and it collects political capital from that attestation. Outside the beneficiary set, labor economists and fiscal analysts document the employment and incidence effects, while working-poor households and disability claimants attest that the targeted programs being replaced addressed needs the flat payment does not. No independent source establishes that universality is required to solve the founding problem.
narrative_ontology:disappearance_verdict(unconditional_income_support__dependency_trap_reading, world_rearranges).
narrative_ontology:founding_problem_status(unconditional_income_support__dependency_trap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unconditional_income_support__dependency_trap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unconditional_income_support__dependency_trap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unconditional_income_support__dependency_trap_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unconditional_income_support__dependency_trap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unconditional_income_support__dependency_trap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unconditional_income_support__dependency_trap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high at 0.76 because, on this reading, the transfer's net effect is a movement of resources away from the intended beneficiaries and toward households with low need and high political access. Suppression is moderate at 0.58: there is no physical coercion, but tax liability is compulsory and the replacement of targeted programs removes alternatives for the people who depended on them. Theater is substantial at 0.35 because the dignity-and-simplicity framing performs a justification function distinct from the distributional effect it accompanies. Accessibility collapse sits near the midpoint at 0.50 because alternative designs such as a negative income tax, child allowances, wage subsidies, and targeted cash remain live and are implemented elsewhere; the constraint is political lock-in, not logical impossibility. Resistance is high at 0.62 because the arrangement is actively contested from both directions. The measurement series run on a single shared time grid so every tracked metric is authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   From the affluent recipient's seat the payment is a dividend and the tax a manageable cost; from the working-poor seat the same arrangement is a net loss dressed as a benefit; from the advocacy coalition's seat it is a beachhead whose value is political; from the taxpayer's seat it is a diffuse compulsory charge. The engine computes these per-seat classifications from the declared power, exit, and role data, and the reading's claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations put affluent recipients and the advocacy coalition near the beneficiary pole: the transfer is income to the first and political capital to the second. The victim declarations put working-poor households and net taxpayers near the target pole: the first lose targeted aid and the second finance the net cost. Exit options modulate the distances. The affluent seat is mobile and arbitrage-capable, so it sits nearest the beneficiary end. Working-poor households are constrained and disability claimants are excluded and trapped, so they sit near the full-target end. Taxpayers are moderate and constrained, sitting between. The agenda-setter seat is not a beneficiary declaration, but its institutional power and mobile exit keep its derived directionality well below the target pole.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement has a real coordination function in simple income delivery with no eligibility machinery, so the classification question is whether that function explains its persistence. On this reading it does not: the founding problem is contested, the coalition and the non-needy recipients are organized around the universal form, and the people the program was meant to serve are the ones who lose targeted support. If the labor-supply effect were near zero and the incidence progressive, the same structural data would read as a rope with transitional costs. If the effect is real and the incidence upward, the coordination story is cover for extraction. The omegas mark which of those the evidence still leaves open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does this reading locate its disagreement with the freedom-floor and universality-paradox readings of the same kernel?',
    'Structured comparison of the three readings'' beneficiary and victim declarations and extractiveness values on a shared referent, the standing unconditional-cash arrangement.',
    'If the disagreement is located in empirical labor-supply and incidence estimates it is resolvable by evidence; if it is located in the normative weight assigned to unconditionality it is not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis note: this constraint is one reading of the unconditional_income_support kernel, and sibling readings instantiate different constraints.').

omega_variable(
    labor_supply_effect_size,
    'How large is the employment reduction from unconditional cash, and does the meta-analytic estimate of roughly three percent generalize from large pilots to a national program?',
    'Pre-registered synthesis of pilot estimates with heterogeneous subgroups, natural experiments from existing child allowances and dividend programs, and attention to financing offsets that pilots often omit.',
    'A near-zero effect would move this reading toward rope; a sustained effect at national scale supports the snare claim and raises extractiveness.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(labor_supply_effect_size, empirical, 'Whether the work-attachment effect is large and general.').

omega_variable(
    net_incidence_after_replacement,
    'Who nets the transfer once it replaces targeted aid and is financed by taxes?',
    'Microsimulation of combined tax and benefit changes by decile with behavioral responses, plus distributional tables from existing universal child benefit schemes.',
    'If bottom deciles net lose and upper deciles net gain, the reading''s beneficiary and victim structure is confirmed; if net incidence is progressive, its central distributional claim fails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(net_incidence_after_replacement, empirical, 'The distributional incidence of the combined transfer-and-replacement package.').

omega_variable(
    framing_under_determination,
    'Is the arrangement best framed as a universal social floor or as a financed transfer whose universality is a political device?',
    'Compare classifications under both framings using the same structural data and examine whether the beneficiary set changes.',
    'If the two framings produce different commitment-system classifications, the reading''s snare claim is framing-dependent rather than structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(framing_under_determination, conceptual, 'Whether the universal-floor and financed-transfer framings pick out the same constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unconditional_income_support__dependency_trap_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unco_tr_t0, unconditional_income_support__dependency_trap_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(unco_tr_t4, unconditional_income_support__dependency_trap_reading, theater_ratio, 4, 0.18).
narrative_ontology:measurement(unco_tr_t8, unconditional_income_support__dependency_trap_reading, theater_ratio, 8, 0.22).
narrative_ontology:measurement(unco_tr_t12, unconditional_income_support__dependency_trap_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(unco_tr_t16, unconditional_income_support__dependency_trap_reading, theater_ratio, 16, 0.3).
narrative_ontology:measurement(unco_tr_t20, unconditional_income_support__dependency_trap_reading, theater_ratio, 20, 0.33).
narrative_ontology:measurement(unco_tr_t24, unconditional_income_support__dependency_trap_reading, theater_ratio, 24, 0.35).

% Extraction over time
narrative_ontology:measurement(unco_be_t0, unconditional_income_support__dependency_trap_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(unco_be_t4, unconditional_income_support__dependency_trap_reading, base_extractiveness, 4, 0.6).
narrative_ontology:measurement(unco_be_t8, unconditional_income_support__dependency_trap_reading, base_extractiveness, 8, 0.64).
narrative_ontology:measurement(unco_be_t12, unconditional_income_support__dependency_trap_reading, base_extractiveness, 12, 0.68).
narrative_ontology:measurement(unco_be_t16, unconditional_income_support__dependency_trap_reading, base_extractiveness, 16, 0.71).
narrative_ontology:measurement(unco_be_t20, unconditional_income_support__dependency_trap_reading, base_extractiveness, 20, 0.74).
narrative_ontology:measurement(unco_be_t24, unconditional_income_support__dependency_trap_reading, base_extractiveness, 24, 0.76).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(unconditional_income_support__dependency_trap_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unconditional_income_support__dependency_trap_reading, resource_allocation).
narrative_ontology:affects_constraint(unconditional_income_support__dependency_trap_reading, unconditional_income_support__freedom_floor_reading).
narrative_ontology:affects_constraint(unconditional_income_support__dependency_trap_reading, unconditional_income_support__universality_paradox_reading).

% DUAL FORMULATION NOTE:
% The unconditional_income_support kernel is decomposed into three readings. This file authors the dependency-trap reading with high extractiveness, beneficiaries in the affluent and advocacy seats, and victims in the working-poor and taxpayer seats. The freedom-floor reading authors a different beneficiary and victim structure and lower extractiveness. The universality-paradox reading authors the political-ambiguity analysis. They share the kernel but not the constraint: extractiveness is reading-indexed and must not be averaged across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
