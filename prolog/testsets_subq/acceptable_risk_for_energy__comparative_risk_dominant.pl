% ============================================================================
% CONSTRAINT STORY: acceptable_risk_for_energy__comparative_risk_dominant
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_for_energy__comparative_risk_dominant, []).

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
 *   constraint_id: acceptable_risk_for_energy__comparative_risk_dominant
 *   human_readable: Comparative Energy-Risk Acceptability Criterion (no absolute threshold)
 *   domain: risk_assessment/energy_policy/public_safety_governance
 *
 * SUMMARY:
 *   This constraint is the comparative_risk_dominant reading of the kernel
 *   acceptable_risk_for_energy: a risk is acceptable only relative to the
 *   risks of the alternatives, and there is no absolute threshold. Its
 *   epsilon referent is the standing arrangement under contest, the
 *   comparative acceptability criterion as actually administered in energy
 *   licensing, assessed by this reading's own lights rather than against the
 *   arrangement the reading would prefer. The reading performs a genuine
 *   coordination function: it converts incommensurable hazard claims into an
 *   ordinal ranking, so that protective effort can be allocated across
 *   competing energy hazards and a low-mortality source can be substituted
 *   for a high-mortality one. It also performs asymmetric work: because
 *   acceptability is denominated in the harm of the comparator, the
 *   comparator's continued operation is structurally required for the
 *   verdict, and the residual risk is deposited on seats that never enter the
 *   comparison. The claim/metric split is deliberate; the reading presents
 *   itself as coordination while the metrics describe actively administered
 *   hybrid operation.
 *
 * KEY AGENTS:
 *   - energy_risk_regulators: agenda setter (institutional/constrained) - administers the comparison, selects comparators, and owns the reference points declared non-absolute
 *   - nuclear_operators: primary beneficiary (powerful/constrained) - receives the license and legitimacy the comparison produces
 *   - fossil_generation_incumbents: comparator beneficiary (powerful/mobile) - supplies the justifying harm and is protected by the no-absolute-threshold premise
 *   - host_and_waste_burden_communities: primary target (moderate/constrained) - bears siting, accident, and waste residuals the aggregate comparison discounts
 *   - future_generations: target (powerless/trapped) - inherits the waste inventory and cannot appear
 *   - climate_vulnerable_populations: target and invoked beneficiary (powerless/constrained) - their exposure justifies the substitution but they sit in no proceeding
 *   - absolute_limit_claimants: excluded (moderate/constrained) - their central argument is inadmissible under the criterion's grammar
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_for_energy__comparative_risk_dominant, 0.58).
domain_priors:suppression_score(acceptable_risk_for_energy__comparative_risk_dominant, 0.55).
domain_priors:theater_ratio(acceptable_risk_for_energy__comparative_risk_dominant, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__comparative_risk_dominant, extractiveness, 0.58).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__comparative_risk_dominant, accessibility_collapse, 0.46).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__comparative_risk_dominant, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_for_energy__comparative_risk_dominant, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_for_energy__comparative_risk_dominant, "Comparative Energy-Risk Acceptability Criterion (no absolute threshold)").
narrative_ontology:topic_domain(acceptable_risk_for_energy__comparative_risk_dominant, "risk_assessment/energy_policy/public_safety_governance").

domain_priors:requires_active_enforcement(acceptable_risk_for_energy__comparative_risk_dominant).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_for_energy__comparative_risk_dominant, 'aa9b87b7-185a-4c3b-b415-1fc0912cf033').
narrative_ontology:cs_kernel_codification('aa9b87b7-185a-4c3b-b415-1fc0912cf033', distributed).
narrative_ontology:cs_authority_grounding('aa9b87b7-185a-4c3b-b415-1fc0912cf033', expertise).
narrative_ontology:cs_interpretation_layer_present('aa9b87b7-185a-4c3b-b415-1fc0912cf033').
narrative_ontology:cs_reading_relation('aa9b87b7-185a-4c3b-b415-1fc0912cf033', acceptable_risk_for_energy__catastrophic_tail_dominant, influences).
narrative_ontology:cs_reading_relation('aa9b87b7-185a-4c3b-b415-1fc0912cf033', acceptable_risk_for_energy__expected_value_dominant, coexists_with).
narrative_ontology:cs_axiom('aa9b87b7-185a-4c3b-b415-1fc0912cf033', foundational, no_absolute_threshold_only_comparative_ordering).
narrative_ontology:cs_axiom_status(no_absolute_threshold_only_comparative_ordering, holdable).
narrative_ontology:cs_axiom_grounding('aa9b87b7-185a-4c3b-b415-1fc0912cf033', no_absolute_threshold_only_comparative_ordering, instrumental).
narrative_ontology:cs_axiom('aa9b87b7-185a-4c3b-b415-1fc0912cf033', foundational, fossil_comparator_sets_nuclear_acceptability).
narrative_ontology:cs_axiom_status(fossil_comparator_sets_nuclear_acceptability, holdable).
narrative_ontology:cs_axiom_grounding('aa9b87b7-185a-4c3b-b415-1fc0912cf033', fossil_comparator_sets_nuclear_acceptability, empirically_contingent).
narrative_ontology:cs_axiom('aa9b87b7-185a-4c3b-b415-1fc0912cf033', secondary, present_urgency_overrides_intergenerational_burden).
narrative_ontology:cs_axiom_status(present_urgency_overrides_intergenerational_burden, holdable).
narrative_ontology:cs_axiom_grounding('aa9b87b7-185a-4c3b-b415-1fc0912cf033', present_urgency_overrides_intergenerational_burden, instrumental).
narrative_ontology:cs_reference_frame('aa9b87b7-185a-4c3b-b415-1fc0912cf033', relative_risk_ordering_benchmark).
narrative_ontology:cs_drift_state('aa9b87b7-185a-4c3b-b415-1fc0912cf033', contemporary_climate_urgency_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('aa9b87b7-185a-4c3b-b415-1fc0912cf033', '').
narrative_ontology:cs_kernel_id(acceptable_risk_for_energy__comparative_risk_dominant, acceptable_risk_for_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__comparative_risk_dominant, nuclear_operators).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__comparative_risk_dominant, fossil_generation_incumbents).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__comparative_risk_dominant, host_and_waste_burden_communities).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__comparative_risk_dominant, future_generations).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__comparative_risk_dominant, climate_vulnerable_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__comparative_risk_dominant, climate_vulnerable_populations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the comparison that decides acceptability: selects which technologies count as comparators, which mortality and dose endpoints are counted, and which reference points are treated as non-absolute. Its authority rests on the comparison being accepted as the arbiter of acceptability; it could in principle change the comparator set, but doing so would reopen every licensing decision it has made. What flows through it is decisional authority, not revenue.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, energy_risk_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Builds and operates reactors and seeks licenses for new builds and for waste storage. The comparison hands it a favorable ordinal position, since its routine and accident mortality per unit of electricity is small against the coal comparator, and the operative output of the comparison is its license to operate. It supplies data and framing but does not administer the comparison. Its capital and sites are sunk, so exit is constrained: it could relocate the enterprise but not abandon the fleet within the horizon.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, nuclear_operators, beneficiary,
    powerful, generational, constrained, national).

% Operates the comparator fleet. Its harm is the currency in which acceptability is denominated, so its continued operation is structurally required for the verdict to be favorable, and the no-absolute-threshold premise protects it from being shut down on absolute grounds. It also pays in legitimacy, being the benchmark that justifies the alternative, and its assets are mobile across jurisdictions and fuels.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, fossil_generation_incumbents, beneficiary,
    powerful, biographical, mobile, national).

% Lives near reactors, uranium extraction sites, and waste facilities. Its local risk is compared against a coal comparator that is not near it, and its dose is judged acceptable because the alternative is worse. It can relocate at personal cost, but the waste stays, and its bargaining position inside the comparison is weak because the comparison is aggregate while its exposure is local.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, host_and_waste_burden_communities, payer,
    moderate, generational, constrained, local).

% Inherits the waste inventory and any long-lived contamination. They cannot appear in the proceeding, cannot consent, and cannot exit. What reaches them is the residual: whatever risk remains after the comparison has declared it acceptable, with their burden explicitly subordinated to present urgency.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, future_generations, payer,
    powerless, civilizational, trapped, global).

% Their exposure is the stated reason the comparison is said to favor the low-carbon source, but they sit in no proceeding. They gain if the criterion actually accelerates substitution away from fossil fuels, and they bear cost while the fossil comparator remains the baseline and substitution proceeds slowly, with their harm counted as a number in a ratio. Migration is possible but constrained.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, climate_vulnerable_populations, payer,
    powerless, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_for_energy__comparative_risk_dominant, climate_vulnerable_populations, beneficiary).

% Argue that some risks are unacceptable regardless of comparison: radiological-protection precaution advocates, anti-nuclear groups, and some affected communities. Under a no-absolute-threshold criterion their central argument is procedurally inadmissible, so they must recast it as a comparative claim to be heard, which concedes the frame. They are present in the room and absent from the decision's grammar.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__comparative_risk_dominant, absolute_limit_claimants, excluded,
    moderate, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_for_energy__comparative_risk_dominant, nuclear_operators).
narrative_ontology:fixing_cost_class(acceptable_risk_for_energy__comparative_risk_dominant, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common scale on which competing energy hazards can be ranked, so that protective effort goes where it does the most good and no single hazard is either fetishized or ignored; under this reading it also supplies the justification for substituting a low-mortality source for a high-mortality one.
% TRANSFER_FUNCTION: Moves the burden of proof and the burden of residual risk: from technologies with favorable comparisons onto the communities, future people, and populations that carry their residual and tail risks; and moves decisional authority from absolute-limit claimants to the bodies that administer the comparison.
% ABSENT_VOICES: Communities that would refuse any added dose; future generations who inherit the waste and cannot appear; climate-vulnerable populations invoked as the justification but never seated; and claimants for absolute limits, whose argument is inadmissible under the criterion's own grammar.
% DISAPPEARANCE_RATIONALE: If the criterion vanished overnight, licensing would fall back on absolute dose limits or precautionary refusal; the operating basis of the existing fleet, the waste-siting argument, and the climate-substitution justification would all lose their shared metric, and both nuclear and fossil operators would face a different burden of proof. The comparison apparatus is load-bearing for the regulatory world, not decorative.
% FOUNDING_PROBLEM: Risk decisions were being made by single-hazard alarm or by absolute intuition: a technology could be blocked by any nonzero hazard while a worse one passed unnoticed, and protective effort had no way to be allocated across competing energy hazards.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting set by public-health epidemiology, which independently confirms that comparative hazard ranking across energy sources was and is a real allocation problem (air-pollution mortality estimates for coal dwarf most other energy risks). Critics from environmental-justice scholarship and radiological-protection precaution argue the founding problem is now answered by the comparison yet the criterion persists as a legitimacy machine for incumbents. No party inside the benefiting set attests that the frame should be abandoned.
narrative_ontology:disappearance_verdict(acceptable_risk_for_energy__comparative_risk_dominant, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_for_energy__comparative_risk_dominant, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_for_energy__comparative_risk_dominant, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_for_energy__comparative_risk_dominant, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_for_energy__comparative_risk_dominant, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_for_energy__comparative_risk_dominant_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_for_energy__comparative_risk_dominant, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_for_energy__comparative_risk_dominant_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.58) because the criterion's operative product is the transfer of residual risk onto the seats that carry it, justified by an aggregate comparison they do not control. Suppression is near that level (0.55) because the comparative grammar is enforced procedurally: an absolute-limit objection must be recast as a comparative claim to be heard, which concedes the frame, and the licensing authority's standing rules govern who can make that recast. Theater is moderate (0.38): the comparison does real analytic work, but probabilistic risk assessments and optimization demonstrations are partly ritual, and the comparator set is a policy choice presented as a measurement. Accessibility collapse is middling (0.46): once the frame is accepted, absolute alternatives are hard to articulate, but they remain articulable from outside the institution. Resistance (0.58) is real and originates with the excluded seat, not with the beneficiaries. The measurement series runs on one shared time grid (t = 0, 10, 20, 30, 40, 50) so every metric is authored at every examined time point rather than backfilled.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the criterion is legitimate authority: it is the only basis on which competing hazards can be ranked and protective effort allocated. From nuclear operators it is a shield with a license attached; from fossil incumbents it is a shield with a sting, since their harm is the currency. From host communities, future generations, and climate-vulnerable populations it is a burden-shifting device: their risk is judged acceptable because someone else's is worse, and they cannot contest an aggregate with a local claim. The engine computes these divergences from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The regulator administers but does not collect, sitting near the middle and slightly beneficiary-side because its authority is constituted by the comparison. Nuclear operators sit near the beneficiary end: the comparison's operative output is their license to operate, and the receipt surface names them because that is the seat the gains demonstrably accrue to. Fossil incumbents are dual: protected by the no-absolute-threshold premise but delegitimized by being the benchmark, so their effective position is nearer the middle than their beneficiary declaration alone suggests. Host communities, future generations, and climate-vulnerable populations are targets: they bear the residual with constrained or trapped exit. Absolute-limit claimants are excluded rather than extracted from; their exclusion is the enforcement object itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, allocating protective effort across competing energy hazards, is still live, so this is not a mandatrophy case in the strict sense; the criterion is not a dead mandate kept theatrically. But the answer has drifted: the comparison now functions as a legitimacy machine for the comparator set rather than as an allocation mechanism, and the intergenerational and distributional terms have been subordinated to present urgency. Classifying it as tangled rope rather than snare preserves the real coordination work; classifying it as tangled rope rather than rope preserves the asymmetric burden-shifting. The piton reading fails on cost asymmetry: the administrators could change the comparator set, and the beneficiaries have every incentive to litigate any change, so persistence here is defended rather than inertial.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    comparator_selection,
    'Which technologies belong in the comparison set, and does the acceptability verdict survive changing it from coal to firmed renewables plus storage?',
    'Recompute acceptability against a low-carbon comparator portfolio (wind and solar plus storage) rather than against coal, using the same mortality, land-use, and waste endpoints.',
    'If the comparative advantage collapses against a decarbonized comparator, the residual-risk transfer is no longer justified by aggregate risk reduction and the constraint moves toward the extraction end; if the advantage survives, the coordination reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(comparator_selection, conceptual, 'Comparator-dependent acceptability of the risk being judged.').

omega_variable(
    climate_vulnerable_net_direction,
    'Are climate-vulnerable populations net beneficiaries or net bearers of this criterion?',
    'Estimate the marginal effect on decarbonization speed (build rates, coal substitution) against the delay imposed by keeping the fossil comparator in operation, and compare with the counterfactual policy path.',
    'If net bearers, their directionality sits near the target end and the victim declaration is confirmed; if net beneficiaries, they belong on the beneficiary side and the reading''s own justification is corroborated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(climate_vulnerable_net_direction, empirical, 'Net direction of the climate-vulnerable seat.').

omega_variable(
    kernel_reading_aggregation_operator,
    'This constraint is one reading (comparative_risk_dominant) of the kernel acceptable_risk_for_energy; where exactly do the sibling readings disagree with it?',
    'Hold the hazard evidence fixed and vary only the aggregation operator: ordinal comparison against a live alternative (this reading), lexicographic priority to catastrophic tails (catastrophic_tail_dominant), probability-weighted expected cost (expected_value_dominant).',
    'A sibling reading changes the metric (ordinal benchmark vs. tail severity vs. expected annual cost) and the foregrounded victim set (climate-vulnerable populations here; future generations under the tail reading). If the readings converge on the same licensing verdict, the disagreement is about justification rather than classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_aggregation_operator, conceptual, 'Committer structure: aggregation operator that differs across kernel readings.').

omega_variable(
    intergenerational_weighting,
    'Is the subordination of intergenerational waste burden to present urgency a factual claim about urgency or an implicit discount rate?',
    'Surface the discount rate implied by the criterion''s treatment of long-lived waste and compare it with the rate implied by its treatment of present air-pollution mortality.',
    'If an implicit discount is doing the work, the no-absolute-threshold premise is not neutral between present and future people, and future generations'' directionality is confirmed at the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intergenerational_weighting, preference, 'Whether urgency is empirical or a discount choice.').

omega_variable(
    absolute_threshold_residue,
    'Does the no-absolute-threshold premise describe the institution, given that hard dose and exposure limits remain in force?',
    'Audit licensing decisions for limits that function as absolute constraints (public dose limits, emergency planning thresholds) despite the comparative framing.',
    'If hard limits are operative, the constraint is a hybrid whose suppression is higher than the comparative rhetoric suggests and whose no-absolute-threshold claim is nominal.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(absolute_threshold_residue, empirical, 'Whether absolute thresholds survive in practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_for_energy__comparative_risk_dominant, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 0, 0.24).
narrative_ontology:measurement(acce_tr_t10, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 10, 0.28).
narrative_ontology:measurement(acce_tr_t20, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 20, 0.31).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 30, 0.35).
narrative_ontology:measurement(acce_tr_t40, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 40, 0.37).
narrative_ontology:measurement(acce_tr_t50, acceptable_risk_for_energy__comparative_risk_dominant, theater_ratio, 50, 0.38).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(acce_be_t10, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(acce_be_t20, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(acce_be_t40, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(acce_be_t50, acceptable_risk_for_energy__comparative_risk_dominant, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(acce_su_t10, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(acce_su_t20, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 30, 0.54).
narrative_ontology:measurement(acce_su_t40, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 40, 0.55).
narrative_ontology:measurement(acce_su_t50, acceptable_risk_for_energy__comparative_risk_dominant, suppression_requirement, 50, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_for_energy__comparative_risk_dominant, information_standard).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__comparative_risk_dominant, acceptable_risk_for_energy__catastrophic_tail_dominant).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__comparative_risk_dominant, acceptable_risk_for_energy__expected_value_dominant).

% DUAL FORMULATION NOTE:
% The kernel acceptable_risk_for_energy decomposes into three readings that share a referent (the standing arrangement of energy-risk acceptability) but not an epsilon: this reading assesses the arrangement by ordinal comparison against live alternatives, the tail reading by irreversible worst case, the expected-value reading by probability-weighted annual cost. They are linked here as a constraint family, not as measurement variants of one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
