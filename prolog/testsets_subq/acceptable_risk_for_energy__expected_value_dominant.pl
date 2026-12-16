% ============================================================================
% CONSTRAINT STORY: acceptable_risk_for_energy__expected_value_dominant
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_for_energy__expected_value_dominant, []).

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
 *   constraint_id: acceptable_risk_for_energy__expected_value_dominant
 *   human_readable: Expected-Value Acceptability Criterion for Energy Risk
 *   domain: risk assessment / energy policy / public safety governance
 *
 * SUMMARY:
 *   A regulatory decision criterion for energy technologies: a technology is
 *   acceptable when its annual expected costs, including probability-weighted
 *   accident consequences, are outweighed by its expected benefits, of which
 *   displaced fossil emissions are the largest single term. The criterion is
 *   administered by an energy regulator applying probabilistic risk
 *   assessment and cost-benefit analysis, and it governs who may operate a
 *   plant, who bears the residual, and who is compensated. Its genuine
 *   function is commensurability: it makes a reactor comparable to a coal
 *   plant rather than to zero risk. Its transfer is located in the weighting
 *   step: harms that are large, irreversible, and not repaid in the event are
 *   converted into small numbers by their probability, and the conversion is
 *   performed with probabilities authored by the party seeking the license.
 *   The constraint is claimed as tangled rope while the authored metrics
 *   describe an arrangement that is substantially, though not purely,
 *   extractive; the claim and the metrics are authored independently.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_for_energy__expected_value_dominant, 0.58).
domain_priors:suppression_score(acceptable_risk_for_energy__expected_value_dominant, 0.35).
domain_priors:theater_ratio(acceptable_risk_for_energy__expected_value_dominant, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__expected_value_dominant, extractiveness, 0.58).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__expected_value_dominant, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__expected_value_dominant, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_for_energy__expected_value_dominant, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_for_energy__expected_value_dominant, "Expected-Value Acceptability Criterion for Energy Risk").
narrative_ontology:topic_domain(acceptable_risk_for_energy__expected_value_dominant, "risk assessment / energy policy / public safety governance").

domain_priors:requires_active_enforcement(acceptable_risk_for_energy__expected_value_dominant).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_for_energy__expected_value_dominant, 'c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785').
narrative_ontology:cs_kernel_codification('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', formalized).
narrative_ontology:cs_authority_grounding('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', expertise).
narrative_ontology:cs_interpretation_layer_present('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785').
narrative_ontology:cs_reading_relation('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', acceptable_risk_for_energy__catastrophic_tail_dominant, coexists_with).
narrative_ontology:cs_reading_relation('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', acceptable_risk_for_energy__comparative_risk_dominant, influences).
narrative_ontology:cs_axiom('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', foundational, probability_weighted_consequence_is_the_acceptability_criterion).
narrative_ontology:cs_axiom_status(probability_weighted_consequence_is_the_acceptability_criterion, holdable).
narrative_ontology:cs_axiom_grounding('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', probability_weighted_consequence_is_the_acceptability_criterion, instrumental).
narrative_ontology:cs_axiom('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', foundational, climate_benefit_offsets_accident_expected_cost).
narrative_ontology:cs_axiom_status(climate_benefit_offsets_accident_expected_cost, holdable).
narrative_ontology:cs_axiom_grounding('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', climate_benefit_offsets_accident_expected_cost, empirically_contingent).
narrative_ontology:cs_reference_frame('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', commensurable_expected_net_benefit).
narrative_ontology:cs_drift_state('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', contemporary, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c3c1cf26-4c2e-4f5d-b0ca-5ec2b6371785', '').
narrative_ontology:cs_kernel_id(acceptable_risk_for_energy__expected_value_dominant, acceptable_risk_for_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__expected_value_dominant, nuclear_operators).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__expected_value_dominant, electricity_ratepayers).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__expected_value_dominant, quantitative_risk_analysts).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__expected_value_dominant, host_communities).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__expected_value_dominant, downstream_waste_communities).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__expected_value_dominant, non_evacuable_residents).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__expected_value_dominant, future_generations).
narrative_ontology:constraint_vindicates(acceptable_risk_for_energy__expected_value_dominant, commensurable_risk_comparison).
narrative_ontology:constraint_vindicates(acceptable_risk_for_energy__expected_value_dominant, probabilistic_risk_assessment_validity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the acceptability criterion: reviews license applications, requires probabilistic risk assessment and cost-benefit analysis, and issues or denies operating authority. Its legitimacy rests on the technical defensibility of the analysis rather than on the preference of any party. It does not collect the license value; it produces the commensurability on which the decision rests, and it is bound by statute and by judicial review of the record it builds.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, energy_regulator, agenda_setter,
    institutional, generational, constrained, national).

% Submit the risk assessments and the cost-benefit cases that determine whether their plants may operate or be extended. When the expected-value ledger is favorable they hold a license whose value is large and whose residual liabilities are capped and only partly insured. Their capital is sunk once built, but new construction can be shifted between jurisdictions.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, nuclear_operators, beneficiary,
    institutional, generational, constrained, national).

% Receive dispatchable low-carbon electricity and, where displaced fossil generation is counted as a credit, the climate benefit of the substitution. Pay for the plant through rates, including decommissioning and insurance components, without choosing the risk level they accept. They can move between service territories but not out of the grid or out of the risk pool.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, electricity_ratepayers, beneficiary,
    organized, biographical, constrained, regional).

% Produce the fault trees, dose estimates, and monetary valuations that the criterion consumes. Their methods define what counts as a consequence and how small a probability is still credible at the tail. The framework is the condition of their employment; they are mobile across domains, but their professional authority depends on the criterion remaining the accepted standard.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, quantitative_risk_analysts, beneficiary,
    moderate, biographical, mobile, national).

% Live within the emergency planning zone and absorb the residual: property-value exposure, evacuation obligations, and the probability-weighted chance of a loss that would not be repaid in the event. They receive tax revenue and employment while the plant operates. Their objection must be voiced through a proceeding whose currency is the very expected value that averages their loss to a small number.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, host_communities, payer,
    moderate, generational, trapped, local).

% Are asked to host or to live near interim storage and the eventual repository. The isolation burden extends over many thousands of years while the benefit was collected in the decades of operation. Their consent is sought late, and the compensation package is set against a calculation in which the long-dated cost is discounted to near zero.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, downstream_waste_communities, payer,
    powerless, generational, trapped, local).

% Are counted in the population-dose calculation but could not leave in the window the plan assumes: mobility-limited, institutionalized, or without a vehicle. The arithmetic treats them as an average dose over an average person. They have no seat in the proceeding, no expert of their own, and no way to contest the average that stands in for them.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, non_evacuable_residents, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_for_energy__expected_value_dominant, non_evacuable_residents, excluded).

% Inherit the waste and the residual tail without having been party to the decision. In the arithmetic they appear only through a discount rate: at conventional rates their losses count for a small fraction of a present benefit. No legal mechanism gives them standing, and no seat at the table represents them.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__expected_value_dominant, future_generations, payer,
    powerless, civilizational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_for_energy__expected_value_dominant, nuclear_operators).
narrative_ontology:fixing_cost_class(acceptable_risk_for_energy__expected_value_dominant, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes heterogeneous energy hazards commensurable on one scale so that a license, a subsidy, or a shutdown can be decided and reviewed: probability times consequence, plus the climate benefit of displaced fossil generation, compared against cost. Without a common currency, decisions across technologies with different hazard profiles are neither comparable nor judicially reviewable.
% TRANSFER_FUNCTION: Converts non-transferable and largely uninsurable harms (accident tails, waste isolation, evacuation burden, deferred cost) into a weighted number small enough to be outweighed, and assigns the residual to those who bear it, while assigning the license value, the insured liability cap, and the rate base to operators and their financiers.
% ABSENT_VOICES: People who could not evacuate in the assumed window, and future generations who inherit the waste, are outside the proceeding: no standing, no expert, no counsel. They would object that a loss which is not repaid in the event cannot be averaged by its probability. Where are they: in the emergency-plan annex and in the discount rate, which is where the arithmetic puts them.
% DISAPPEARANCE_RATIONALE: Licensing would fall back on case-by-case judgment or on a precautionary default; operators could not demonstrate acceptability in a common currency, and comparing a reactor to a coal plant would lose its language. The comparability function would be rebuilt in some other form, because the underlying problem does not go away, but the present allocation of risk and benefit would be renegotiated from scratch.
% FOUNDING_PROBLEM: How to decide whether an energy technology's risk is acceptable when the hazards are of different kinds and magnitudes, so that a regulator can license, a court can review, and the public can compare a reactor to a coal plant rather than to zero risk.
% FOUNDING_PROBLEM_CORROBORATION: The comparability problem is attested from outside the benefiting parties: by cost-benefit scholars who defend the criterion, by host-community and waste-site intervenors who concede the need to compare while contesting the metric, and by regulators in other jurisdictions who adopted variants. What is attested by no one outside the framework is that weighted expected value solves it: intervenors and several risk scholars attest that the founding problem is solved only for the hazards that can be priced.
narrative_ontology:disappearance_verdict(acceptable_risk_for_energy__expected_value_dominant, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_for_energy__expected_value_dominant, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_for_energy__expected_value_dominant, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_for_energy__expected_value_dominant, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_for_energy__expected_value_dominant, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_for_energy__expected_value_dominant_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_for_energy__expected_value_dominant, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_for_energy__expected_value_dominant_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 rather than higher because the coordination is real: the comparability the criterion supplies is not a pretext, and the alternative to it is not a benign world but a paralyzed or arbitrary one. It is not lower because the harms it converts are non-transferable: a community that is destroyed does not receive its expected value. Suppression is low (0.35) by the reading's own structure: tail-risk framing is not excluded from the proceeding but admitted and weighted, which is a more effective neutralization than exclusion and requires less visible coercion. Theater is moderate (0.38): the analysis is technically real, but the tail numbers rarely change a decision the license process has already framed. Accessibility collapse (0.55) reflects that the alternatives remain thinkable but are institutionally costly to hold. Resistance (0.45) is the intervenor and waste-site opposition plus the internal dissent of risk scholars. The measurement series run on one shared time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the criterion is a neutral commensurability device; from the operator's seat it is a license that a favorable ledger justifies. From the host community's seat the same arithmetic is the mechanism by which an unrecoverable loss is made small enough to be outweighed, and the community's objection must be expressed in the currency that devalues it. From the future generation's seat there is no seat: the discount rate is the only representation. The non-evacuable resident is not a party at all, only an average dose. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Operators, ratepayers, and risk analysts are beneficiaries: the license value, the electricity and climate benefit, and the professional demand flow to them, so their d sits toward the beneficiary end, modulated by their exit options. Host communities, waste communities, non-evacuable residents, and future generations are targets: they bear the residual, they cannot exit the risk pool, and their losses are non-transferable, so their d sits toward the full-target end. No directionality overrides are declared: the override mechanism keys on power atom, and this story contains several institutional agents with opposed roles (regulator and operator), so a per-atom override would necessarily misassign one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The criterion's mandate has not atrophied into pure theater, but it has drifted: the analysis that once opened the decision now closes it, and the founding comparability problem is contested rather than solved. Classifying it as simple coordination would miss that the weighting step transfers a real and unrecovered loss; classifying it as pure extraction would miss that the comparability it provides is genuine and would be rebuilt if it vanished. The tangled-rope claim holds both. The piton question is left open rather than asserted, because a concentrated beneficiary (the licensee) demonstrably exists and would maintain the arrangement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_expected_value_dominant,
    'This constraint is one reading of the kernel acceptable_risk_for_energy. Would a sibling reading classify the same standing arrangement differently?',
    'Compare against the sibling readings as separately authored constraints: catastrophic_tail_dominant moves nuclear into the victim set and raises extraction sharply by treating irreversibility as a constraint rather than a term; comparative_risk_dominant drops the absolute threshold and re-anchors acceptability on the coal-and-climate comparison, shifting the beneficiary set toward the fossil-displacement account. The disagreement is located at the weighting step: whether probability weighting is decisive for non-compensable loss.',
    'If tail dominance is the correct framing, this constraint is far more extractive than authored here and host communities are its primary targets rather than one payer among several. If the comparative framing is correct, extraction is lower and the beneficiary set is broader.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_expected_value_dominant, conceptual, 'Committer structure: this is the expected_value_dominant reading of the acceptable_risk_for_energy kernel; siblings would change the victim set and the extraction magnitude.').

omega_variable(
    discount_rate_intergenerational_weight,
    'At what discount rate are the waste isolation burden and the deferred accident tail weighed against present benefit?',
    'Sensitivity analysis over the discount rate, plus a stated ethical position on intergenerational weighting; the defensible range spans orders of magnitude.',
    'At conventional market rates future losses count near zero and the burden on future generations is invisible in the ledger; at near-zero rates the same losses dominate and the acceptability verdict inverts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(discount_rate_intergenerational_weight, preference, 'The discount rate, not the physics, decides how much future harm enters the expected value.').

omega_variable(
    noncompensable_loss_representability,
    'Can a non-transferable catastrophic loss be adequately represented by probability times consequence?',
    'Examination of whether expected-value ranking ever reverses between a low-probability catastrophic option and a high-probability incremental one when the loss is unrecoverable, plus the empirical evidence on how people actually value such losses.',
    'If it cannot, the transfer is structural rather than a matter of a conservative probability estimate: no refinement of the risk assessment closes the gap, and the payers'' objection is not an information deficit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(noncompensable_loss_representability, conceptual, 'Whether expected value can represent irreversible loss at all.').

omega_variable(
    risk_estimate_authorship_independence,
    'How much do the tail probabilities change under independent rather than licensee-produced analysis?',
    'Comparison of licensee probabilistic risk assessments with independent regulatory or academic re-estimates; the historic spread on core damage frequency is large.',
    'If independent estimates are materially higher at the tail, the acceptability verdict is sensitive to who authors the probability, and the burden on host communities is larger than the ledger shows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(risk_estimate_authorship_independence, empirical, 'Whether the probability term is independent of the party seeking the license.').

omega_variable(
    aggregation_necessity_vs_construct,
    'Is expected-value aggregation a mathematical necessity for any decision, or an institutional choice among defensible criteria?',
    'Formal analysis of whether any decision rule satisfying basic consistency axioms must be representable as expected value maximization, and whether those axioms are themselves normative choices.',
    'If necessity, the constraint has a fixed core and its transfer is the price of any decision at all; if a choice, the transfer is attributable to the criterion rather than to the problem.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(aggregation_necessity_vs_construct, conceptual, 'Whether the criterion is a limit of decision theory or a policy selection.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_for_energy__expected_value_dominant, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 0, 0.18).
narrative_ontology:measurement(acce_tr_t10, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 10, 0.22).
narrative_ontology:measurement(acce_tr_t20, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 20, 0.27).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 30, 0.31).
narrative_ontology:measurement(acce_tr_t40, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 40, 0.35).
narrative_ontology:measurement(acce_tr_t50, acceptable_risk_for_energy__expected_value_dominant, theater_ratio, 50, 0.38).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(acce_be_t10, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(acce_be_t20, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 20, 0.47).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 30, 0.52).
narrative_ontology:measurement(acce_be_t40, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(acce_be_t50, acceptable_risk_for_energy__expected_value_dominant, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(acce_su_t10, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 10, 0.24).
narrative_ontology:measurement(acce_su_t20, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 20, 0.27).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 30, 0.3).
narrative_ontology:measurement(acce_su_t40, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 40, 0.32).
narrative_ontology:measurement(acce_su_t50, acceptable_risk_for_energy__expected_value_dominant, suppression_requirement, 50, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_for_energy__expected_value_dominant, information_standard).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__expected_value_dominant, acceptable_risk_for_energy__catastrophic_tail_dominant).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__expected_value_dominant, acceptable_risk_for_energy__comparative_risk_dominant).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the acceptable_risk_for_energy kernel: this story is the expected_value_dominant reading. The sibling readings share the same standing arrangement but locate the weighting step differently, which changes the victim set and the extraction magnitude. The readings are linked rather than merged because their epsilon values differ under the epsilon-invariance test: measuring the arrangement by tail dominance yields clearly higher extraction than measuring it by expected value.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
