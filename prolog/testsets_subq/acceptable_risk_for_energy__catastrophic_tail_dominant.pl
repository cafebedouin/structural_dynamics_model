% ============================================================================
% CONSTRAINT STORY: acceptable_risk_for_energy__catastrophic_tail_dominant
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-07
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_for_energy__catastrophic_tail_dominant, []).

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
 *   constraint_id: acceptable_risk_for_energy__catastrophic_tail_dominant
 *   human_readable: Catastrophic-Tail-Dominant Acceptable Risk Standard for Energy
 *   domain: risk_assessment/energy_policy/public_safety_governance
 *
 * SUMMARY:
 *   This constraint is one reading of the acceptable_risk_for_energy kernel -
 *   the reading under which low-probability, high-consequence events dominate
 *   the risk calculus and irreversibility plus intergenerational burden
 *   outweigh expected-value optimization. Operationally it is the family of
 *   standards under which a reactor license, a repository certificate, or a
 *   dose limit is judged not by an annual probability-weighted cost but by
 *   whether a catastrophic tail is bounded at all and whether the future's
 *   option set survives. Three structural consequences follow, and all three
 *   are authored here: nuclear enters the victim set because the technology
 *   is judged by its tail rather than by its expected performance;
 *   probabilistic trade-off framing is heavily suppressed in the venue, since
 *   it is the commensurating device this reading refuses; and long-lived
 *   waste becomes a governing constraint rather than an engineering problem
 *   to be closed out. The reading is not a strawman - it is the
 *   decision-theoretic response to non-ergodic ruin, where the expectation
 *   may not converge and a single irreversible event destroys the option
 *   value on which every later choice depends - and it is also the reading
 *   under which the same arrangement is most extractive, for exactly that
 *   reason.
 *
 * KEY AGENTS:
 *   - nuclear_safety_regulatory_apparatus: agenda setter and secondary beneficiary (institutional/constrained) - administers the standard and gains mandate from its stringency
 *   - nuclear_operators: primary target (organized/constrained) - bears licensing, analysis, backfit, and delay cost
 *   - incumbent_dispatchable_generators: beneficiary (organized/mobile) - retains market position without the compliance burden
 *   - host_communities: target and local beneficiary (moderate/trapped) - hosts facilities and repositories, bears stigma and custody
 *   - future_generations: named protected class and structural target (powerless/trapped) - inherits waste and foreclosed options with no voice
 *   - electricity_ratepayers: target (moderate/constrained) - pays through prices and slower decarbonization
 *   - waste_repository_implementer: target (institutional/constrained) - carries the effectively permanent demonstration burden
 *   - probabilistic_risk_assessment_community: excluded (organized/constrained) - supplies the framing the venue filters out
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_for_energy__catastrophic_tail_dominant, 0.72).
domain_priors:suppression_score(acceptable_risk_for_energy__catastrophic_tail_dominant, 0.8).
domain_priors:theater_ratio(acceptable_risk_for_energy__catastrophic_tail_dominant, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__catastrophic_tail_dominant, extractiveness, 0.72).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_for_energy__catastrophic_tail_dominant, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(acceptable_risk_for_energy__catastrophic_tail_dominant, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_for_energy__catastrophic_tail_dominant, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_for_energy__catastrophic_tail_dominant, "Catastrophic-Tail-Dominant Acceptable Risk Standard for Energy").
narrative_ontology:topic_domain(acceptable_risk_for_energy__catastrophic_tail_dominant, "risk_assessment/energy_policy/public_safety_governance").

domain_priors:requires_active_enforcement(acceptable_risk_for_energy__catastrophic_tail_dominant).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_for_energy__catastrophic_tail_dominant, 'b5438c07-1dfe-49cd-ba52-51b7120b3245').
narrative_ontology:cs_kernel_codification('b5438c07-1dfe-49cd-ba52-51b7120b3245', distributed).
narrative_ontology:cs_authority_grounding('b5438c07-1dfe-49cd-ba52-51b7120b3245', lineage).
narrative_ontology:cs_interpretation_layer_present('b5438c07-1dfe-49cd-ba52-51b7120b3245').
narrative_ontology:cs_reading_relation('b5438c07-1dfe-49cd-ba52-51b7120b3245', acceptable_risk_for_energy__expected_value_dominant, influences).
narrative_ontology:cs_reading_relation('b5438c07-1dfe-49cd-ba52-51b7120b3245', acceptable_risk_for_energy__comparative_risk_dominant, coexists_with).
narrative_ontology:cs_axiom('b5438c07-1dfe-49cd-ba52-51b7120b3245', foundational, catastrophic_tail_irreversibility_primacy).
narrative_ontology:cs_axiom_status(catastrophic_tail_irreversibility_primacy, holdable).
narrative_ontology:cs_axiom_grounding('b5438c07-1dfe-49cd-ba52-51b7120b3245', catastrophic_tail_irreversibility_primacy, deontological).
narrative_ontology:cs_axiom('b5438c07-1dfe-49cd-ba52-51b7120b3245', secondary, expected_value_inadmissible_under_ruin).
narrative_ontology:cs_axiom_status(expected_value_inadmissible_under_ruin, holdable).
narrative_ontology:cs_axiom_grounding('b5438c07-1dfe-49cd-ba52-51b7120b3245', expected_value_inadmissible_under_ruin, empirically_contingent).
narrative_ontology:cs_reference_frame('b5438c07-1dfe-49cd-ba52-51b7120b3245', intergenerational_irreversibility_primacy).
narrative_ontology:cs_drift_state('b5438c07-1dfe-49cd-ba52-51b7120b3245', contemporary_risk_informed_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b5438c07-1dfe-49cd-ba52-51b7120b3245', '').
narrative_ontology:cs_kernel_id(acceptable_risk_for_energy__catastrophic_tail_dominant, acceptable_risk_for_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__catastrophic_tail_dominant, incumbent_dispatchable_generators).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__catastrophic_tail_dominant, nuclear_safety_regulatory_apparatus).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__catastrophic_tail_dominant, nuclear_operators).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__catastrophic_tail_dominant, host_communities).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__catastrophic_tail_dominant, future_generations).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__catastrophic_tail_dominant, electricity_ratepayers).
narrative_ontology:constraint_victim(acceptable_risk_for_energy__catastrophic_tail_dominant, waste_repository_implementer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__catastrophic_tail_dominant, host_communities).
narrative_ontology:constraint_beneficiary(acceptable_risk_for_energy__catastrophic_tail_dominant, future_generations).
narrative_ontology:constraint_vindicates(acceptable_risk_for_energy__catastrophic_tail_dominant, precautionary_principle).
narrative_ontology:constraint_vindicates(acceptable_risk_for_energy__catastrophic_tail_dominant, intergenerational_equity_norm).
narrative_ontology:constraint_vindicates(acceptable_risk_for_energy__catastrophic_tail_dominant, linear_no_threshold_dose_response).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the acceptable-risk standard: sets dose limits, reviews license applications, and interprets the irreversibility provisions of environmental statutes. Its budget, mandate, and interpretive discretion all grow with the standard's stringency, and it is the seat that decides which risk framing is admissible in the proceeding. It could in principle revise the standard, but revision means surviving judicial review and a hostile political coalition.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, nuclear_safety_regulatory_apparatus, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_for_energy__catastrophic_tail_dominant, nuclear_safety_regulatory_apparatus, beneficiary).

% Does not administer the rule and is not its target. Retains reliability-margin revenue and market share as nuclear projects are delayed or abandoned. Collects the constraint's opportunity cost without bearing its compliance burden, and can move capital across technologies as the standard shifts.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, incumbent_dispatchable_generators, beneficiary,
    organized, biographical, mobile, national).

% Bears the compliance cost: decade-scale licensing, severe-accident analysis, defense-in-depth backfits, and capital at risk while the standard is being interpreted. Cannot leave the venue without abandoning sunk assets; can litigate, lobby, or build abroad.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, nuclear_operators, payer,
    organized, generational, constrained, national).

% Hosts the facilities and candidate repositories. Receives payroll, tax base, and political attention, and bears siting stigma, accident risk, and long custody of the waste. Cannot move away from the site, and is consulted about siting but not about the standard that determines whether siting is possible at all.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, host_communities, payer,
    moderate, generational, trapped, local).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_for_energy__catastrophic_tail_dominant, host_communities, beneficiary).

% Named as the protected class, and inherits the waste inventory, the institutional surveillance obligations that come with it, and whichever energy system the present leaves behind. Has no voice in the proceeding. Whether the standard protects them or merely defers costs onto them is precisely what the readings of this kernel dispute.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, future_generations, payer,
    powerless, civilizational, trapped, global).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_for_energy__catastrophic_tail_dominant, future_generations, beneficiary).

% Pays for the standard through retail prices, slower decarbonization, and continued exposure to whatever generation fills the gap. Has no direct seat in the proceeding and is represented only by consumer advocates and state utility commissions.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, electricity_ratepayers, payer,
    moderate, biographical, constrained, regional).

% Must demonstrate compliance with a performance standard over a horizon longer than any institution's lifetime, while the intergenerational provisions make the demonstration burden effectively permanent. Under this reading the waste is a governing constraint rather than an engineering problem to be closed out.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, waste_repository_implementer, payer,
    institutional, generational, constrained, national).

% Produces the quantitative trade-off analyses that this reading admits only as supporting evidence, never as the decision rule. Its output is used while its framing is filtered out of the venue. It would argue that suppressing the expected-value comparison removes the only commensurable basis for choosing among energy technologies.
narrative_ontology:constraint_stakeholder(acceptable_risk_for_energy__catastrophic_tail_dominant, probabilistic_risk_assessment_community, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_for_energy__catastrophic_tail_dominant, incumbent_dispatchable_generators).
narrative_ontology:fixing_cost_class(acceptable_risk_for_energy__catastrophic_tail_dominant, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared decision rule for energy technologies whose worst outcomes are irreversible and whose costs fall on parties who cannot consent: a common burden of proof, a common vocabulary of irreversibility, and a common standard for what counts as bounded, so regulators, courts, and operators can coordinate without first agreeing on a probability model.
% TRANSFER_FUNCTION: Moves capital, licensing delay, siting burden, and long-lived waste custody onto nuclear operators, host communities, ratepayers, the repository implementer, and future generations. Moves market position and regulatory authority toward incumbent dispatchable generators and the safety apparatus.
% ABSENT_VOICES: Future generations cannot speak in a licensing proceeding and would contest the waste legacy left in their name. The probabilistic risk assessment community is procedurally filtered and would contest the suppression of the commensurable comparison. Host communities are heard on siting but not on the standard itself. Each absence is structural rather than accidental.
% DISAPPEARANCE_RATIONALE: If the tail-dominant standard vanished overnight, licensing would revert to expected-value or comparative frameworks within one rulemaking cycle: reactor orders, repository siting, and the generation mix would all shift, and the apparatus built around irreversibility (waste confidence, defense in depth, intergenerational review) would lose its mandate. The waste inventory would not vanish with it - that is the point of the contested founding-problem status.
% FOUNDING_PROBLEM: Nuclear energy produces harms that are rare, catastrophic, and long-lived, and the parties who would bear them cannot consent and cannot be compensated. A decision rule was needed for choices where the expected value is dominated by a tail and where a single event could foreclose the future's option set.
% FOUNDING_PROBLEM_CORROBORATION: The regulatory apparatus and precautionary advocacy bodies attest the problem is still live, citing the Fukushima aftermath and the unresolved waste question - the first of those is inside the beneficiary set, which is exactly why its attestation alone is insufficient. Nuclear operators, the probabilistic risk assessment community, and several national academies attest the problem is substantially solved by engineering and by comparison with fossil alternatives, with the comparative reading's advocates pointing to coal and climate mortality as the counterfactual. No party outside the beneficiary set attests that the standard as currently calibrated matches the problem it names.
narrative_ontology:disappearance_verdict(acceptable_risk_for_energy__catastrophic_tail_dominant, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_for_energy__catastrophic_tail_dominant, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_for_energy__catastrophic_tail_dominant, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_for_energy__catastrophic_tail_dominant, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_for_energy__catastrophic_tail_dominant, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_for_energy__catastrophic_tail_dominant_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_for_energy__catastrophic_tail_dominant, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_for_energy__catastrophic_tail_dominant_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.72 at the interval end) because the standard is not a marginal cost: it removes the commensurating device and imposes a demonstration burden that is, by construction, never discharged for a tail. Suppression is authored higher (0.80) because the reading does not merely outvote probabilistic framing, it filters it procedurally - probabilistic risk assessment output is admitted as supporting evidence and excluded as a decision rule. Theater is moderate (0.40) rather than high: defense-in-depth review and ALARA documentation do real analytical work, but a growing share of the process is the production of assurance records no party expects to be decisive. Accessibility collapse (0.55) and resistance (0.60) sit mid-range because the alternative framing is not destroyed, only venue-filtered, and operators plus the assessment community actively contest it. The temporal series share one grid (0, 10, 20, 30, 40, 50, 55 across a 1970-2025 interval) so each metric is authored at every examined point: extractiveness and suppression_requirement rise as the standards ratcheted (waste confidence rules, post-Fukushima severe-accident requirements, hardened judicial review), while theater_ratio drifts up more slowly as documentation accumulated. The suppression_requirement series is the enforcement-capacity story specifically, not a proxy for extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is coordination: a common burden of proof for technologies whose worst outcomes are irreversible, solved once instead of ad hoc. From the operator seat the same structure is asymmetric extraction: the burden of proof is one-sided while other energy technologies with comparable or larger expected mortality are not subjected to it. From the host community seat it appears as both at once - a protective rule that also conscripts the community into long custody. From the future-generations seat, which cannot speak, it appears as a promise made on their behalf that they cannot audit. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   On the beneficiary side, incumbent dispatchable generators collect market position while avoiding the compliance burden without administering anything, so their d sits near the beneficiary end; the regulatory apparatus both sets the rule and gains mandate from its stringency, so its d sits above a pure beneficiary but well below the target end. On the target side, nuclear operators pay licensing, analysis, backfit, and delay costs with constrained exit, so their d sits near the target end; the repository implementer bears an effectively permanent demonstration burden (high d); host communities bear siting, stigma, and custody while receiving local economic benefit (mid-high d, trapped). Future generations are the most extreme seat - no voice, no exit, inherited burden - so their d sits at the target end even though the reading names them the protected class. Ratepayers carry the standard through prices and slower decarbonization with constrained but non-zero exit (moderate-high d). The excluded assessment community is neither beneficiary nor target of the extraction; its exclusion is the suppression object itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk here is mislabeling in both directions. If the tail-dominant standard were pure extraction, the coordination story would be cover only - but ruin avoidance under non-ergodic uncertainty is a genuine coordination problem that expected value cannot solve, which is why tangled_rope rather than snare is claimed. If it were pure coordination, nobody would be paying - but operators, host communities, ratepayers, the repository implementer, and future generations are, and the probabilistic framing is suppressed to hold the structure. The R5 genealogy is authored contested rather than live or dead on purpose: the founding problem is neither demonstrably solved nor demonstrably unchanged, and a dead status paired with a world_rearranges verdict would be exactly the capture signal the mismatch consumer looks for. The receipt cell (named capturer plus prohibitive fixing cost) is snare-flavored under a tangled_rope claim, which is the honest description: the coordination function is real and the extraction is also real.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the catastrophic_tail_dominant, expected_value_dominant, and comparative_risk_dominant readings of acceptable_risk_for_energy actually sit?',
    'Comparative structural analysis across the three emitted reading constraints: the readings do not differ on dose-response or accident data, they differ on the decision rule layered above it (lexicographic tail priority vs. probability-weighted product vs. relative ranking against competing energy risks).',
    'If the disagreement is located in the decision rule, no additional data can adjudicate the kernel and the readings remain claims about values and decision theory. If it is located in tail-probability estimation, evidence could converge them.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis: this constraint is one reading of the acceptable_risk_for_energy kernel; the omega records what distinguishes it from its siblings.').

omega_variable(
    catastrophic_tail_estimability,
    'What is the true frequency and severity distribution of catastrophic releases from nuclear power, and can it be estimated at all from the observed record?',
    'Bayesian hierarchical modeling of severe-accident data combined with probabilistic risk assessment uncertainty bands, cross-checked against independent national analyses and operating-history base rates.',
    'If the tail is genuinely unestimable or heavy enough that the expectation fails to converge, the tail-dominant reading is strengthened on its own terms. If the tail is well bounded and small, the expected-value reading gains the stronger claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(catastrophic_tail_estimability, empirical, 'Whether the catastrophic tail is a measurable quantity or a structural unknown.').

omega_variable(
    waste_burden_governed_or_deferred,
    'Does the tail-dominant standard govern the long-lived waste burden, or does it defer that burden onto parties who have no voice in the decision?',
    'Repository performance assessment across ten-thousand-year horizons plus analysis of the institutional-control duration the standard presupposes but does not fund.',
    'If the burden is borne by future generations regardless of the standard''s stringency, the constraint''s claimed protection is partial and the class it names as protected is also in its victim set, which moves the classification toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waste_burden_governed_or_deferred, conceptual, 'Whether waste is a governed constraint or a deferred cost.').

omega_variable(
    precautionary_benefit_vs_incumbent_transfer,
    'Does the tail-dominant standard deliver net safety benefit to the public, or primarily transfer market position to incumbent generators while deferring decarbonization?',
    'Counterfactual energy-mix modeling of nuclear-blocked versus nuclear-permitted pathways over thirty years, with mortality, air-quality, and climate damages included on a common basis.',
    'If the transfer dominates, this constraint is extraction wearing a coordination story; if the safety benefit dominates, it is coordination bearing unavoidable cost. The authored tangled_rope claim sits between these and would move toward snare or rope respectively.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(precautionary_benefit_vs_incumbent_transfer, empirical, 'Whether the standard''s benefit lands on the public or on the incumbent fleet.').

omega_variable(
    intergenerational_discount_rate,
    'What weight should distant, irreversible harms receive relative to present costs - is any positive pure time discount admissible for catastrophic and irreversible outcomes?',
    'Normative debate among social discount rate specifications (Ramsey formulations, zero pure-time-preference positions, market-derived rates) applied consistently across energy technologies.',
    'At near-zero pure time preference the tail-dominant reading generalizes to every technology with long-lived externalities; at market rates it collapses toward the expected-value reading. The choice is a value commitment, not a measurement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intergenerational_discount_rate, preference, 'The discounting commitment that determines how much intergenerational burden weighs.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_for_energy__catastrophic_tail_dominant, 0, 55).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(acce_tr_t0, observed).
narrative_ontology:measurement(acce_tr_t10, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 10, 0.25).
narrative_ontology:measurement_basis(acce_tr_t10, observed).
narrative_ontology:measurement(acce_tr_t20, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 20, 0.3).
narrative_ontology:measurement_basis(acce_tr_t20, observed).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 30, 0.34).
narrative_ontology:measurement_basis(acce_tr_t30, observed).
narrative_ontology:measurement(acce_tr_t40, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 40, 0.37).
narrative_ontology:measurement_basis(acce_tr_t40, observed).
narrative_ontology:measurement(acce_tr_t50, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 50, 0.39).
narrative_ontology:measurement_basis(acce_tr_t50, observed).
narrative_ontology:measurement(acce_tr_t55, acceptable_risk_for_energy__catastrophic_tail_dominant, theater_ratio, 55, 0.4).
narrative_ontology:measurement_basis(acce_tr_t55, observed).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 0, 0.4).
narrative_ontology:measurement_basis(acce_be_t0, observed).
narrative_ontology:measurement(acce_be_t10, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 10, 0.48).
narrative_ontology:measurement_basis(acce_be_t10, observed).
narrative_ontology:measurement(acce_be_t20, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 20, 0.55).
narrative_ontology:measurement_basis(acce_be_t20, observed).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 30, 0.6).
narrative_ontology:measurement_basis(acce_be_t30, observed).
narrative_ontology:measurement(acce_be_t40, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 40, 0.64).
narrative_ontology:measurement_basis(acce_be_t40, observed).
narrative_ontology:measurement(acce_be_t50, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 50, 0.68).
narrative_ontology:measurement_basis(acce_be_t50, observed).
narrative_ontology:measurement(acce_be_t55, acceptable_risk_for_energy__catastrophic_tail_dominant, base_extractiveness, 55, 0.72).
narrative_ontology:measurement_basis(acce_be_t55, observed).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 0, 0.55).
narrative_ontology:measurement_basis(acce_su_t0, observed).
narrative_ontology:measurement(acce_su_t10, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 10, 0.6).
narrative_ontology:measurement_basis(acce_su_t10, observed).
narrative_ontology:measurement(acce_su_t20, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 20, 0.65).
narrative_ontology:measurement_basis(acce_su_t20, observed).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 30, 0.7).
narrative_ontology:measurement_basis(acce_su_t30, observed).
narrative_ontology:measurement(acce_su_t40, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 40, 0.74).
narrative_ontology:measurement_basis(acce_su_t40, observed).
narrative_ontology:measurement(acce_su_t50, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 50, 0.78).
narrative_ontology:measurement_basis(acce_su_t50, observed).
narrative_ontology:measurement(acce_su_t55, acceptable_risk_for_energy__catastrophic_tail_dominant, suppression_requirement, 55, 0.8).
narrative_ontology:measurement_basis(acce_su_t55, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_for_energy__catastrophic_tail_dominant, enforcement_mechanism).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__catastrophic_tail_dominant, acceptable_risk_for_energy__expected_value_dominant).
narrative_ontology:affects_constraint(acceptable_risk_for_energy__catastrophic_tail_dominant, acceptable_risk_for_energy__comparative_risk_dominant).

% DUAL FORMULATION NOTE:
% The acceptable_risk_for_energy kernel decomposes into three readings that share dose-response and accident data and differ on the decision rule: expected_value_dominant (probability-weighted annual cost), comparative_risk_dominant (relative ranking against competing energy risks, no absolute threshold), and catastrophic_tail_dominant (this story: irreversibility and intergenerational burden prior to expected value). Each is a separate constraint with its own epsilon. This reading influences the expected-value reading by changing its evidentiary conditions (severe-accident analysis, discounting contestation, non-monetized intergenerational terms) without foreclosing it, and coexists with the comparative reading, which stays live because tail weighting can be turned either toward or against nuclear depending on the comparator's own tail.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
