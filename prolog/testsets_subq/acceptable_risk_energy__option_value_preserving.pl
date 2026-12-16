% ============================================================================
% CONSTRAINT STORY: acceptable_risk_energy__option_value_preserving
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_energy__option_value_preserving, []).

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
 *   constraint_id: acceptable_risk_energy__option_value_preserving
 *   human_readable: Option-Preserving Acceptable-Risk Portfolio Standard for Energy Pathways
 *   domain: risk_assessment/energy_policy/decision_theory
 *
 * SUMMARY:
 *   A national energy planning authority administers an acceptable-risk
 *   framework that keeps both the nuclear and the fossil pathway formally
 *   viable while uncertainty about costs, tail risks, and system integration
 *   remains unresolved. Risk thresholds are set per pathway rather than in
 *   one ranking; parallel licensing, feasibility work, and cost recovery
 *   continue for each; and the review cycle is structured so that no pathway
 *   is closed merely for being currently dominated. The framework's own
 *   justification is option value: under irreversibility and deep
 *   uncertainty, the value of being able to choose later is said to exceed
 *   the cost of carrying both options now. The metrics describe the
 *   arrangement as substantially extractive despite a real coordination
 *   function: the hedge is genuine, and the cost of carrying it falls on
 *   parties who are not in the room where the option is priced. The
 *   claim/metric gap is deliberate: the constraint is claimed as a tangled
 *   rope (coordination plus asymmetric extraction requiring active
 *   enforcement) and the metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - energy_planning_authority: agenda setter (institutional/constrained) â administers the portfolio and the review cycle
 *   - nuclear_generators: beneficiary (powerful/constrained) â site-locked assets preserved by the framework
 *   - fossil_generators: beneficiary (powerful/mobile) â retirement obligations deferred; capital can relocate
 *   - electricity_ratepayers: payer and partial beneficiary (organized/constrained) â fund the hedge, receive reliability
 *   - climate_exposed_populations: payer (powerless/trapped) â bear continued emissions exposure
 *   - nuclear_host_communities: payer (powerless/constrained) â bear waste, accident exposure, and economic dependence
 *   - renewable_scaleup_workforce: payer (organized/constrained) â bear the opportunity cost of deferred commitment
 *   - future_generations: excluded (powerless/trapped) â inherit the option set and the deferred risk
 *   - decision_theory_analysts: observer (analytical/analytical) â supply the technical legitimacy for deferral
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_energy__option_value_preserving, 0.52).
domain_priors:suppression_score(acceptable_risk_energy__option_value_preserving, 0.45).
domain_priors:theater_ratio(acceptable_risk_energy__option_value_preserving, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__option_value_preserving, extractiveness, 0.52).
narrative_ontology:constraint_metric(acceptable_risk_energy__option_value_preserving, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(acceptable_risk_energy__option_value_preserving, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__option_value_preserving, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(acceptable_risk_energy__option_value_preserving, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_energy__option_value_preserving, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_energy__option_value_preserving, "Option-Preserving Acceptable-Risk Portfolio Standard for Energy Pathways").
narrative_ontology:topic_domain(acceptable_risk_energy__option_value_preserving, "risk_assessment/energy_policy/decision_theory").

domain_priors:requires_active_enforcement(acceptable_risk_energy__option_value_preserving).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_energy__option_value_preserving, '3d53114e-5c81-49be-9290-4cf72d9728f4').
narrative_ontology:cs_kernel_codification('3d53114e-5c81-49be-9290-4cf72d9728f4', formalized).
narrative_ontology:cs_authority_grounding('3d53114e-5c81-49be-9290-4cf72d9728f4', expertise).
narrative_ontology:cs_interpretation_layer_present('3d53114e-5c81-49be-9290-4cf72d9728f4').
narrative_ontology:cs_reading_relation('3d53114e-5c81-49be-9290-4cf72d9728f4', acceptable_risk_energy__expected_value_dominant, coexists_with).
narrative_ontology:cs_reading_relation('3d53114e-5c81-49be-9290-4cf72d9728f4', acceptable_risk_energy__catastrophic_tail_dominant, influences).
narrative_ontology:cs_axiom('3d53114e-5c81-49be-9290-4cf72d9728f4', foundational, irreversibility_requires_option_preservation).
narrative_ontology:cs_axiom_status(irreversibility_requires_option_preservation, holdable).
narrative_ontology:cs_axiom_grounding('3d53114e-5c81-49be-9290-4cf72d9728f4', irreversibility_requires_option_preservation, instrumental).
narrative_ontology:cs_axiom('3d53114e-5c81-49be-9290-4cf72d9728f4', secondary, future_choice_sets_have_standalone_standing).
narrative_ontology:cs_axiom_status(future_choice_sets_have_standalone_standing, holdable).
narrative_ontology:cs_axiom_grounding('3d53114e-5c81-49be-9290-4cf72d9728f4', future_choice_sets_have_standalone_standing, deontological).
narrative_ontology:cs_reference_frame('3d53114e-5c81-49be-9290-4cf72d9728f4', deep_uncertainty_portfolio_standard).
narrative_ontology:cs_drift_state('3d53114e-5c81-49be-9290-4cf72d9728f4', contemporary_decarbonization_pressure, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3d53114e-5c81-49be-9290-4cf72d9728f4', '').
narrative_ontology:cs_kernel_id(acceptable_risk_energy__option_value_preserving, acceptable_risk_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__option_value_preserving, nuclear_generators).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__option_value_preserving, fossil_generators).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__option_value_preserving, energy_planning_authority).
narrative_ontology:constraint_victim(acceptable_risk_energy__option_value_preserving, climate_exposed_populations).
narrative_ontology:constraint_victim(acceptable_risk_energy__option_value_preserving, nuclear_host_communities).
narrative_ontology:constraint_victim(acceptable_risk_energy__option_value_preserving, renewable_scaleup_workforce).
narrative_ontology:constraint_victim(acceptable_risk_energy__option_value_preserving, electricity_ratepayers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__option_value_preserving, electricity_ratepayers).
narrative_ontology:constraint_vindicates(acceptable_risk_energy__option_value_preserving, irreversibility_matters_under_uncertainty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the acceptable-risk review: sets pathway-specific thresholds, funds parallel licensing and feasibility work, and decides each cycle whether a pathway remains viable. It collects mandate and budget from the arrangement and is exposed to blame in both directions, if a pathway is closed and later needed, and if a pathway is kept and later proves worthless. Its room to maneuver is set by statute and by whichever coalition controls oversight.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, energy_planning_authority, agenda_setter,
    institutional, generational, constrained, national).

% Operate long-lived, site-specific plants and hold licenses, waste liabilities, and capital that cannot be redeployed elsewhere. The framework keeps their pathway viable without requiring them to beat the alternative on cost, which preserves operating revenue, cost recovery, and license value. Exit for them means a write-off, which is why they defend option preservation as a principle rather than as a preference.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, nuclear_generators, beneficiary,
    powerful, generational, constrained, national).

% Operate assets across many jurisdictions and benefit when retirement obligations are deferred and cost recovery continues. Their capital is not tied to one site or one country, so they can reallocate if a jurisdiction commits against them; option preservation is valuable to them but not existential. They support the uncertainty framing that keeps their pathway in the portfolio while hedging their own exposure elsewhere.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, fossil_generators, beneficiary,
    powerful, generational, mobile, global).

% Pay for the hedge through rates: parallel licensing, feasibility studies, cost recovery for assets kept in limbo, and the price of maintained standby capacity. They also receive reliability and price stability when a pathway turns out to be needed, and their advocates have standing in the review. They cannot choose a different grid, so their only channel is the proceeding itself.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, electricity_ratepayers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_energy__option_value_preserving, electricity_ratepayers, beneficiary).

% Carry the emissions exposure that continued fossil viability permits. They are not participants in the review; their harm enters the record as a scenario among several, and deferral is recorded as prudent rather than as an allocation against them. They cannot leave the exposure, and they have no lever except political pressure on the authority's overseers.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, climate_exposed_populations, payer,
    powerless, generational, trapped, global).

% Live beside facilities that stay viable and unresolved: waste storage, accident exposure, and often local economic dependence on the plant. They bear cost whichever way the option resolves, and they have the least ability to force a resolution. Their position is genuinely double-sided, since closure removes both the hazard and the payroll.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, nuclear_host_communities, payer,
    powerless, generational, constrained, local).

% Would gain from a decisive commitment to fast-deployable pathways; instead capital and analytical attention are absorbed by maintaining the incumbents' viability. Every cycle in which the option stays open is a cycle of deployment that does not happen, and they bear that opportunity cost. They can move to other sectors or countries, which limits how much they can press their case.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, renewable_scaleup_workforce, payer,
    organized, biographical, constrained, national).

% Inherit whichever option set survives, along with the exposure and the stranded capital that go with it. They cannot appear in the review, though the framework's own justification names them as the reason to keep options open. Their interests are represented only by proxies who disagree sharply about what that representation requires.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, future_generations, excluded,
    powerless, generational, trapped, global).

% Model option value, compute regret across pathways, and testify in the review. They neither collect from the arrangement nor bear its costs; they supply the technical legitimacy that lets a deferral be described as analysis. They disagree among themselves about whether the uncertainty is irreducible or sustained by the framework's refusal to commit.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__option_value_preserving, decision_theory_analysts, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_energy__option_value_preserving, diffuse).
narrative_ontology:fixing_cost_class(acceptable_risk_energy__option_value_preserving, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a hedge against irreversible error: under deep uncertainty about costs, tail risks, and system integration, committing to one pathway risks regret that cannot be undone. The portfolio shares that risk across ratepayers and preserves the supply chains, workforces, and regulatory competencies needed for whichever pathway proves necessary; it also dampens the political oscillation that would otherwise reverse energy policy with each election.
% TRANSFER_FUNCTION: Moves money, attention, and option value: ratepayers fund parallel licensing, feasibility work, and continued cost recovery for both incumbents; incumbents receive avoided stranding and deferred obligations; the planning authority receives mandate and budget. In the other direction, host communities carry continuing exposure, climate-exposed populations carry the emissions that the fossil option's continued viability permits, and the renewable workforce carries the deployment that does not happen.
% ABSENT_VOICES: Future generations and the climate-exposed bear the largest share of the cost and cannot appear in the review. Host communities appear only as commenters, and the renewable workforce's opportunity cost has no party with standing. If present, they would argue that option value is a benefit to the present decision-maker and a liability to those who inherit the deferred decision.
% DISAPPEARANCE_RATIONALE: If the portfolio rule vanished, the planning authority would have to commit to pathway-specific outcomes within one investment cycle: capital would reallocate toward whichever pathway the political equilibrium favored, incumbent stranded-asset positions would resolve sharply, rates would move, and the political oscillation the hedge exists to dampen would return. Nothing about the underlying uncertainty would vanish; only the arrangement that absorbs it would.
% FOUNDING_PROBLEM: Long-lived energy capital under irreducible uncertainty combined with a zero-sum political choice: whichever pathway is chosen, the loser's costs are immediate and the winner's risks are deferred. The framework was built so that no single irreversible decision had to be made before the information to make it existed.
% FOUNDING_PROBLEM_CORROBORATION: The planning authority attests that uncertainty remains irreducible, citing tail risk and system-integration modeling, and independent decision-theory analysts corroborate that option value is real though disputed in magnitude. The renewable workforce and climate-exposed advocates attest that relative cost uncertainty has narrowed substantially and the founding problem is largely solved, making the framework a vehicle for deferral. No party outside the beneficiary set attests that deep uncertainty still warrants keeping both incumbents viable.
narrative_ontology:disappearance_verdict(acceptable_risk_energy__option_value_preserving, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_energy__option_value_preserving, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_energy__option_value_preserving, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_energy__option_value_preserving, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_energy__option_value_preserving, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_energy__option_value_preserving_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_energy__option_value_preserving, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_energy__option_value_preserving_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.52: the hedge is real, so not all of the transfer is rent, but cost recovery, deferred obligations, and the option premium fall on parties who do not set the agenda. Suppression is 0.45: nobody is coerced, yet the portfolio rule ensures that neither decisive coalition can close a pathway; both the nuclear-phaseout and fossil-phaseout positions are procedurally accommodated and substantively prevented, which is suppression by procedure rather than force. Theater is 0.38: a substantial share of the scenario work, stakeholder process, and option studies documents the option set without changing it, but the framework does make real decisions on thresholds and licenses, so it is not mostly performance. Accessibility collapse is 0.45 because a legislature can still close a pathway, but the review structure makes decisive action expensive; resistance is 0.5 because both extremes push back and each has something to lose from a decisive outcome. The three temporal series share one grid (t = 0, 6, 12, 18, 24, 30) so every metric is authored at every examined point: extraction rises as incumbents learn to use the framework, theater rises as the analytical apparatus outgrows the decisions it supports, and suppression requirement falls as the portfolio norm is internalized and overt coercion is replaced by procedure.
 *
 * PERSPECTIVAL GAP:
 *   From the planning authority's seat the framework is a regret-minimizing hedge that keeps blame symmetric. From the ratepayer seat it is a bill for optionality they do not control, partly offset by reliability. From the climate-exposed seat it is a deferred decision that spends their safety margin. From the nuclear host community it is limbo with a payroll attached. From the fossil generator it is a shield with a timer; from the nuclear generator it is a lifeline. The engine computes these divergences from power, exit, and role rather than from any authored perception.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the low end: nuclear generators are beneficiary with constrained exit, so they are the most subsidized seat; fossil generators are beneficiary with mobile exit, so their d is low but less extreme, since they can leave. The planning authority is the agenda setter and appears in neither list, so its d comes from the middle of the derivation. Victims sit toward the high end: climate-exposed populations are trapped, so they sit nearest full target; host communities and the renewable workforce are constrained, so they sit high but not at the extreme; ratepayers are payers with a secondary beneficiary position, so their d lands nearer symmetric. Same nominal power level does not produce the same d, because exit options differ: organized ratepayers and the organized renewable workforce share a power atom but not an exit profile.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: uncertainty about tail risk and system integration is not resolved, so the coordination function is not purely inertial, and the constraint does not qualify as an atrophied arrangement. But the drift series is on the atrophying trajectory: theater rises, extraction rises, and the suppressive force needed to hold the portfolio falls as the norm becomes self-sustaining. If the uncertainty premise were shown to be maintained by the framework's own refusal to commit, the same structural data would read as a deferral mechanism whose beneficiaries keep it funded, and the classification would move toward the extraction side; this is recorded as an omega rather than settled here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    risk_metric_underdetermination,
    'Which decision rule does ''acceptable risk'' name for this kernel: expected harm, catastrophic tail avoidance, or option preservation?',
    'Compare regulatory decisions across jurisdictions that adopted each rule and observe which pathways were closed when the models disagreed.',
    'This constraint is one reading (option_value_preserving) of kernel acceptable_risk_energy. If the governing metric is expected harm, the victim set collapses toward aggregate mortality and this reading''s extraction is largely rent; the expected_value_dominant sibling would re-score the portfolio by mortality per TWh. If the metric is tail avoidance, this reading is a hedge nested inside the catastrophic_tail_dominant sibling, and host communities move to the center of the victim set. If the metric is option preservation, the reading is a genuine coordination constraint with a distributional problem.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(risk_metric_underdetermination, conceptual, 'Kernel-level disagreement about what ''acceptable risk'' measures; this constraint is the option-preserving reading.').

omega_variable(
    endogenous_uncertainty,
    'Is the deep uncertainty that justifies option preservation irreducible, or is it partly maintained by the framework''s own refusal to commit?',
    'Test whether the uncertainty range narrows once a pathway is actually committed: if costs and risks become well characterized after commitment, the uncertainty was partly endogenous; if regret remains large and unresolvable, it was exogenous.',
    'If endogenous, the arrangement manufactures the condition it cites as justification and should be re-read toward the extraction side with high confidence; if exogenous, the coordination function is genuine and the measured extraction is mostly distributional.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(endogenous_uncertainty, empirical, 'Whether the uncertainty premise is exogenous or sustained by the arrangement.').

omega_variable(
    victim_set_boundary,
    'Should future generations and the climate-exposed be counted as victims of option preservation, or as beneficiaries of it?',
    'Ex ante regret analysis comparing the distribution of outcomes across pathways under each decision rule, with and without discounting.',
    'With a near-zero discount rate, option preservation is heavily victimizing for future generations and extraction is high; with conventional discounting, it reads as a hedging benefit and extraction is low. The classification changes with the discount rate rather than with new data, so the victim boundary is a preference question, not an empirical one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_boundary, preference, 'The victim set depends on the discount rate applied to deferred risk.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_energy__option_value_preserving, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_energy__option_value_preserving, theater_ratio, 0, 0.15).
narrative_ontology:measurement(acce_tr_t6, acceptable_risk_energy__option_value_preserving, theater_ratio, 6, 0.2).
narrative_ontology:measurement(acce_tr_t12, acceptable_risk_energy__option_value_preserving, theater_ratio, 12, 0.26).
narrative_ontology:measurement(acce_tr_t18, acceptable_risk_energy__option_value_preserving, theater_ratio, 18, 0.32).
narrative_ontology:measurement(acce_tr_t24, acceptable_risk_energy__option_value_preserving, theater_ratio, 24, 0.36).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_energy__option_value_preserving, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_energy__option_value_preserving, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(acce_be_t6, acceptable_risk_energy__option_value_preserving, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(acce_be_t12, acceptable_risk_energy__option_value_preserving, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(acce_be_t18, acceptable_risk_energy__option_value_preserving, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(acce_be_t24, acceptable_risk_energy__option_value_preserving, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_energy__option_value_preserving, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_energy__option_value_preserving, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(acce_su_t6, acceptable_risk_energy__option_value_preserving, suppression_requirement, 6, 0.57).
narrative_ontology:measurement(acce_su_t12, acceptable_risk_energy__option_value_preserving, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(acce_su_t18, acceptable_risk_energy__option_value_preserving, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(acce_su_t24, acceptable_risk_energy__option_value_preserving, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_energy__option_value_preserving, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_energy__option_value_preserving, resource_allocation).
narrative_ontology:affects_constraint(acceptable_risk_energy__option_value_preserving, acceptable_risk_energy__catastrophic_tail_dominant).
narrative_ontology:affects_constraint(acceptable_risk_energy__option_value_preserving, acceptable_risk_energy__expected_value_dominant).

% DUAL FORMULATION NOTE:
% Constraint family for the acceptable_risk_energy kernel: the same hazard data and cost estimates support three readings distinguished by decision rule (tail avoidance, expected value, option preservation). This story is the option-preserving reading; it influences the tail-dominant reading and coexists with the expected-value reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
