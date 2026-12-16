% ============================================================================
% CONSTRAINT STORY: liability_attribution__shared_liability
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_liability_attribution__shared_liability, []).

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
 *   constraint_id: liability_attribution__shared_liability
 *   human_readable: Joint Value-Chain Liability Attribution by Causal Contribution and Control
 *   domain: technology_governance/legal_theory/regulatory_design
 *
 * SUMMARY:
 *   Joint value-chain liability is the reading of the liability-attribution
 *   kernel in which responsibility for harm from an AI system is apportioned
 *   among the parties whose conduct contributed to it and who exercised
 *   control over the risk, rather than concentrated on the developer or the
 *   deployer alone. The constraint is the standing allocation arrangement
 *   under contest: a statutory-and-doctrinal rule administered by courts,
 *   priced by insurers, and shaped in practice by indemnification contracts.
 *   It does real coordination work: it gives claimants a recovery path and
 *   gives the value chain a price for risk. It also extracts: because causal
 *   contribution is hard to establish in opaque systems, allocation in
 *   practice tracks bargaining power, insurance capacity, and proximity to
 *   the end user. The claim and the metrics are authored independently; the
 *   engine computes the per-seat types.
 *
 * KEY AGENTS:
 *   - injured_claimants: beneficiary of the recovery path (powerless/constrained) - receive recoveries, bear litigation cost and delay
 *   - indemnity_insurers: beneficiary and de facto agenda setter (institutional/mobile) - price opacity and write the exclusions that decide who really pays
 *   - contract_advantaged_integrators: beneficiary (powerful/mobile) - shift the burden by contract and self-insure
 *   - model_developers: payer (institutional/constrained) - upstream contribution without deployment visibility
 *   - model_deployers: payer (organized/constrained) - customer-facing defendant with context control but no internals visibility
 *   - open_source_maintainers: payer (moderate/trapped) - liability without indemnity capacity
 *   - end_users: payer (powerless/constrained) - price pass-through and reduced availability
 *   - courts_and_legislatures: agenda setter (institutional/constrained) - set and administer the allocation rule
 *   - unrepresented_harm_victims: excluded (powerless/trapped) - harmed but absent from the allocation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(liability_attribution__shared_liability, 0.62).
domain_priors:suppression_score(liability_attribution__shared_liability, 0.55).
domain_priors:theater_ratio(liability_attribution__shared_liability, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(liability_attribution__shared_liability, extractiveness, 0.62).
narrative_ontology:constraint_metric(liability_attribution__shared_liability, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(liability_attribution__shared_liability, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(liability_attribution__shared_liability, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(liability_attribution__shared_liability, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(liability_attribution__shared_liability, tangled_rope).
narrative_ontology:human_readable(liability_attribution__shared_liability, "Joint Value-Chain Liability Attribution by Causal Contribution and Control").
narrative_ontology:topic_domain(liability_attribution__shared_liability, "technology_governance/legal_theory/regulatory_design").

domain_priors:requires_active_enforcement(liability_attribution__shared_liability).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(liability_attribution__shared_liability, 'dc800275-485d-4645-93b6-e8206497c845').
narrative_ontology:cs_kernel_codification('dc800275-485d-4645-93b6-e8206497c845', formalized).
narrative_ontology:cs_authority_grounding('dc800275-485d-4645-93b6-e8206497c845', practice).
narrative_ontology:cs_interpretation_layer_present('dc800275-485d-4645-93b6-e8206497c845').
narrative_ontology:cs_reading_relation('dc800275-485d-4645-93b6-e8206497c845', liability_attribution__developer_liability, influences).
narrative_ontology:cs_reading_relation('dc800275-485d-4645-93b6-e8206497c845', liability_attribution__deployer_liability, coexists_with).
narrative_ontology:cs_axiom('dc800275-485d-4645-93b6-e8206497c845', foundational, allocation_by_causal_contribution_and_control).
narrative_ontology:cs_axiom_status(allocation_by_causal_contribution_and_control, holdable).
narrative_ontology:cs_axiom_grounding('dc800275-485d-4645-93b6-e8206497c845', allocation_by_causal_contribution_and_control, deontological).
narrative_ontology:cs_axiom('dc800275-485d-4645-93b6-e8206497c845', foundational, control_is_distributed_across_the_value_chain).
narrative_ontology:cs_axiom_status(control_is_distributed_across_the_value_chain, holdable).
narrative_ontology:cs_axiom_grounding('dc800275-485d-4645-93b6-e8206497c845', control_is_distributed_across_the_value_chain, empirically_contingent).
narrative_ontology:cs_axiom('dc800275-485d-4645-93b6-e8206497c845', secondary, opacity_costs_follow_contractual_allocation).
narrative_ontology:cs_axiom_status(opacity_costs_follow_contractual_allocation, holdable).
narrative_ontology:cs_axiom_grounding('dc800275-485d-4645-93b6-e8206497c845', opacity_costs_follow_contractual_allocation, instrumental).
narrative_ontology:cs_reference_frame('dc800275-485d-4645-93b6-e8206497c845', chain_wide_causal_apportionment).
narrative_ontology:cs_drift_state('dc800275-485d-4645-93b6-e8206497c845', contemporary_general_purpose_model_deployment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('dc800275-485d-4645-93b6-e8206497c845', '').
narrative_ontology:cs_kernel_id(liability_attribution__shared_liability, liability_attribution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(liability_attribution__shared_liability, injured_claimants).
narrative_ontology:constraint_beneficiary(liability_attribution__shared_liability, indemnity_insurers).
narrative_ontology:constraint_beneficiary(liability_attribution__shared_liability, contract_advantaged_integrators).
narrative_ontology:constraint_victim(liability_attribution__shared_liability, model_developers).
narrative_ontology:constraint_victim(liability_attribution__shared_liability, model_deployers).
narrative_ontology:constraint_victim(liability_attribution__shared_liability, open_source_maintainers).
narrative_ontology:constraint_victim(liability_attribution__shared_liability, end_users).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% People and firms harmed by a deployed AI system. The joint-allocation rule gives them a claim against several parties instead of one, which is often the only reason a case can be pursued at all. They still carry years of litigation, expert costs, and the burden of showing contribution; their practical choice is to settle cheaply, join a class, or drop the claim.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, injured_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Underwrite the value chain and price model opacity into premiums, exclusions, and sublimits. Their underwriting terms decide in practice who carries which risk long before a court allocates anything. They can withdraw from a line or tighten terms, and they shape allocation by requiring insureds to pass liability through contracts.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, indemnity_insurers, beneficiary,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(liability_attribution__shared_liability, indemnity_insurers, agenda_setter).

% Large downstream platforms and enterprises that can negotiate indemnities, self-insure, and choose among suppliers. The vaguer the contribution standard, the more allocation follows the contracts they draft. They bear liability on paper and shift it through terms of service, procurement requirements, and insurance.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, contract_advantaged_integrators, beneficiary,
    powerful, generational, mobile, global).

% Build and release the base model. They have real control over capability, safeguards, and documentation but little visibility into how a downstream deployer configures or uses the system. Under shared allocation they are pulled into every downstream claim, must produce contribution evidence, and either indemnify deployers or lose business.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, model_developers, payer,
    institutional, generational, constrained, global).

% Operate the system in context: hospitals, banks, agencies, schools. They control deployment decisions and the human workflow around the model but cannot inspect its internals. They are the customer-facing defendant, so they absorb the first claims and then seek contribution upstream, often at a cost larger than the recovery.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, model_deployers, payer,
    organized, biographical, constrained, national).

% Release weights and code without legal resources, insurance, or indemnity capacity. The allocation rule treats them as contributors by the same standard as a firm, but they cannot price the risk or pass it on; their practical exit is to stop publishing, which removes the public good rather than the risk.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, open_source_maintainers, payer,
    moderate, biographical, trapped, global).

% Carry the cost through prices, insurance-loaded fees, and reduced availability of tools that become too liability-heavy to offer. They receive the service and have no seat in the allocation, though the premiums and settlements that fund it are priced back into what they pay.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, end_users, payer,
    powerless, biographical, constrained, national).

% Write the allocation rule and apply it case by case. They decide what counts as causal contribution, whether liability is joint and several, and how contractual indemnity interacts with statutory allocation. Their reasoning is the constraint's official text; the practical allocation emerges from settlements they never see.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, courts_and_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% Harmed by the system but outside the claim: diffuse injuries, future cohorts, people whose losses fall below the cost of proof. They would object to an allocation that distributes liability among well-lawyered parties while leaving them uncompensated, but they never enter the negotiation or the docket.
narrative_ontology:constraint_stakeholder(liability_attribution__shared_liability, unrepresented_harm_victims, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(liability_attribution__shared_liability, indemnity_insurers).
narrative_ontology:fixing_cost_class(liability_attribution__shared_liability, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one allocation rule for harms produced by multi-party AI systems so that courts, insurers, and contracting parties can value and settle claims without tracing every causal link. It defines who may be sued, in what proportion, and therefore what risk can be priced, insured, and resolved.
% TRANSFER_FUNCTION: Moves money and risk: recoveries flow to harmed claimants; judgments, settlements, premiums, and indemnities flow from value-chain parties found to have contributed. Contractual indemnity and underwriting terms move risk from smaller value-chain parties toward better-capitalized integrators and insurers, and price pass-through moves part of it to end users.
% ABSENT_VOICES: Harmed parties who never file (cost of proof exceeds recovery), future claimants not yet injured, and the public bearing price pass-through have no seat at the allocation table. Open-source maintainers are nominally liable but structurally absent from the indemnity negotiations that set the de facto allocation. Their absence is what makes an allocation 'by contribution' look consensual.
% DISAPPEARANCE_RATIONALE: If joint value-chain liability vanished overnight, claimants would revert to suing only the party nearest the harm (usually the deployer or service provider), upstream developers would become effectively immune for downstream misuse, the indemnity market for AI deployments would lose its pricing basis, and contracting would reorganize around local warranties instead of chain-wide allocation.
% FOUNDING_PROBLEM: Harms from AI systems emerge from a chain of contributors (data, base model, fine-tune, integration, deployment context) and no single party holds both the knowledge and the resources to answer for them. A liability rule was needed to give claimants a recovery path without requiring them to trace causation through opaque systems.
% FOUNDING_PROBLEM_CORROBORATION: Courts and claimants attest the problem is still live, citing opacity and deep-pocket gaps. Insurers and large integrators attest it is substantially solved by the current allocation and warn that expansion would chill deployment. Independent legal scholars and consumer advocates, outside the benefiting set, attest that allocation has shifted from contribution toward wherever the insurance and the contracts sit. No developer or deployer attests that the current allocation tracks actual control.
narrative_ontology:disappearance_verdict(liability_attribution__shared_liability, world_rearranges).
narrative_ontology:founding_problem_status(liability_attribution__shared_liability, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(liability_attribution__shared_liability, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(liability_attribution__shared_liability, 'none', 1).
narrative_ontology:epsilon_provenance(liability_attribution__shared_liability, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(liability_attribution__shared_liability_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(liability_attribution__shared_liability, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(liability_attribution__shared_liability_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.62) is high because the standard's central input, causal contribution, is not observable in general-purpose models: what gets allocated is the cost of risk, and risk is priced by capital and contract rather than by control. Suppression (0.55) is moderate because participation is compulsory - no party may opt out of tort liability - while contract, insurance, and jurisdiction remain outlets. Theater (0.42) is moderate: risk assessments, model documentation, and indemnification clauses are real work, but a large share of them allocates blame rather than reduces harm. Resistance (0.60) is high: developers and deployers resist expansion, open-source maintainers resist being named, claimants resist caps and contribution defenses. All three series share one grid (0, 6, 12, 18, 24, 30) so no metric is backfilled from its end state at earlier time points.
 *
 * PERSPECTIVAL GAP:
 *   From the claimant seat the arrangement is a thin but real recovery path. From the deployer seat it is a funnel that collects claims it cannot answer and then sends them upstream at its own cost. From the developer seat it is liability without context. From the insurer seat it is a pricing problem. From the integrator seat it is a contracting problem. These are one structure seen from different positions; the engine computes the divergence from power and exit rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   injured_claimants, indemnity_insurers, and contract_advantaged_integrators are declared beneficiaries: the first receives the recovery path, the second prices and collects the risk premium, the third can shift the burden by contract. model_developers, model_deployers, open_source_maintainers, and end_users are declared victims: each pays with constrained or trapped exit and without leverage to set the terms. No per-atom directionality override is authored, because the institutional power atom contains both a payer (model_developers) and a beneficiary (indemnity_insurers) - a single per-atom d would be wrong for one of them, and the structural derivation from beneficiary/victim plus exit is the better input.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification must separate a real coordination function from extraction riding on it. The coordination function is genuine: without an allocation rule there is no settlement value, no insurable risk, and no recovery for harms diffused across a chain. The extraction is equally real: allocation tracks bargaining power and insurance capacity because contribution is unmeasurable. A pure-snare reading would deny the coordination function and misdescribe why the rule persists; a pure-rope reading would deny that the parties bearing the costs are the parties with the least ability to set them. If the causal-contribution measurability omega resolves against measurability, the coordination story becomes cover and the constraint should reclassify toward snare for small value-chain parties; if it resolves for measurability, most of the measured extraction is administration cost and the rope component dominates.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_framing,
    'Is shared value-chain liability a distinct constraint, or the composition of the developer_liability and deployer_liability readings?',
    'Compare structural deltas: if this reading''s victim set is exactly the union of the siblings'' and its coordination costs are additive, it decomposes into them; if the allocation rule generates new structure (indemnity markets, contractual distribution of opacity burden), it is distinct.',
    'If decomposable, this reading should be modeled as a downstream composition of the sibling constraints rather than a peer reading; if distinct, its own epsilon and type stand.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_framing, conceptual, 'Whether the shared reading is a distinct constraint or a composition of the two primary readings.').

omega_variable(
    allocation_locus_disagreement,
    'Is the disagreement among the kernel''s readings located in the facts about who controls the risk, or in the normative unit of allocation?',
    'Empirical control analysis of real deployments: if one party controls all material risk decisions, the shared reading collapses into that sibling; if control is genuinely distributed, the shared reading is the only one whose unit matches the structure.',
    'If the disagreement is normative, the three readings are policy options and each classification is independent; if empirical, the losing readings are misdescriptions and their extraction values should be read as such.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(allocation_locus_disagreement, conceptual, 'Where the kernel disagreement is located: facts about control or the normative unit of allocation.').

omega_variable(
    causal_contribution_measurability,
    'Can causal contribution across a multi-party AI value chain be established with enough precision that allocation actually tracks it?',
    'Compare awarded shares against independent technical causal analysis in decided cases and settlements; if awards track contract structure, insurance limits, and proximity to the end user rather than contribution, the standard is allocating by leverage.',
    'If unmeasurable, the extraction is structural rather than incidental and the constraint is closer to a snare for small value-chain parties; if measurable, the extraction measured here is mostly administration cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_contribution_measurability, empirical, 'Whether the causal-contribution standard is administrable in opaque systems.').

omega_variable(
    insurance_capture_vs_pooling,
    'Do indemnity and insurance markets absorb the coordination benefit (stable risk pooling) or capture the extraction (premiums priced on opacity they do not reduce)?',
    'Loss-ratio and underwriting-profit analysis of AI liability lines against the risk-reduction investments insurers actually require of insureds.',
    'If capture dominates, gain_flow to insurers is confirmed and their seat moves toward agenda_setter; if pooling dominates, they are coordination infrastructure and the extraction sits with the contracting parties instead.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(insurance_capture_vs_pooling, empirical, 'Whether the insurance layer coordinates risk or captures rent.').

omega_variable(
    joint_and_several_allocation_form,
    'Is the liability joint and several (any solvent party can be made to pay the whole judgment) or several (each pays its apportioned share)?',
    'Jurisdictional comparison of enacted rules and of settlement patterns under each form.',
    'Joint and several concentrates recovery on deep pockets and drives indemnity contracting, raising extraction from capital-poor parties; several follows contribution more closely and narrows the insurance market''s scope.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(joint_and_several_allocation_form, preference, 'The structural form of the allocation rule.').

omega_variable(
    developer_deployer_boundary_stability,
    'Is the developer/deployer distinction stable for general-purpose models that downstream parties fine-tune, host, and configure?',
    'Case analysis of where material control actually resides in fine-tuned and hosted deployments.',
    'If unstable, the allocation standard''s referents dissolve and liability reverts to whoever is nearest the harm or deepest in pocket - the arrangement the reading was meant to replace.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(developer_deployer_boundary_stability, conceptual, 'Whether the allocation rule''s two principal categories remain distinguishable in practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(liability_attribution__shared_liability, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(liab_tr_t0, liability_attribution__shared_liability, theater_ratio, 0, 0.18).
narrative_ontology:measurement(liab_tr_t6, liability_attribution__shared_liability, theater_ratio, 6, 0.23).
narrative_ontology:measurement(liab_tr_t12, liability_attribution__shared_liability, theater_ratio, 12, 0.29).
narrative_ontology:measurement(liab_tr_t18, liability_attribution__shared_liability, theater_ratio, 18, 0.34).
narrative_ontology:measurement(liab_tr_t24, liability_attribution__shared_liability, theater_ratio, 24, 0.38).
narrative_ontology:measurement(liab_tr_t30, liability_attribution__shared_liability, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(liab_be_t0, liability_attribution__shared_liability, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(liab_be_t6, liability_attribution__shared_liability, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(liab_be_t12, liability_attribution__shared_liability, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(liab_be_t18, liability_attribution__shared_liability, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(liab_be_t24, liability_attribution__shared_liability, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(liab_be_t30, liability_attribution__shared_liability, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(liab_su_t0, liability_attribution__shared_liability, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(liab_su_t6, liability_attribution__shared_liability, suppression_requirement, 6, 0.37).
narrative_ontology:measurement(liab_su_t12, liability_attribution__shared_liability, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(liab_su_t18, liability_attribution__shared_liability, suppression_requirement, 18, 0.47).
narrative_ontology:measurement(liab_su_t24, liability_attribution__shared_liability, suppression_requirement, 24, 0.51).
narrative_ontology:measurement(liab_su_t30, liability_attribution__shared_liability, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(liability_attribution__shared_liability, enforcement_mechanism).
narrative_ontology:affects_constraint(liability_attribution__shared_liability, liability_attribution__developer_liability).
narrative_ontology:affects_constraint(liability_attribution__shared_liability, liability_attribution__deployer_liability).

% DUAL FORMULATION NOTE:
% liability_attribution is one kernel with three readings: developer_liability, deployer_liability, and shared_liability. Each reading is a separate constraint with its own epsilon and its own beneficiary/victim structure; they are not one constraint with a measurement parameter. This file is the shared_liability reading and links to its siblings rather than absorbing them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
