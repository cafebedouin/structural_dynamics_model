% ============================================================================
% CONSTRAINT STORY: liability_attribution__developer_liability
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_liability_attribution__developer_liability, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: liability_attribution__developer_liability
 *   human_readable: Developer-Primary Liability Attribution for Capability Harms
 *   domain: technology_governance/legal_theory/regulatory_design
 *
 * SUMMARY:
 *   This story is the developer_liability reading of the
 *   liability_attribution kernel: when a capability built upstream causes
 *   harm downstream, the creator of the capability is the primary bearer of
 *   liability. The reading has real coordination content - it concentrates
 *   responsibility on the party that builds and best understands the model,
 *   gives injured claimants a solvent defendant, and creates an incentive to
 *   test before release. It also has asymmetric extraction: the same rule
 *   that reaches a frontier lab with counsel and insurance reaches an
 *   unaffiliated open-source maintainer with neither, while deployers who
 *   choose the use, the user, and the context are relieved of the
 *   capability-level risk they would otherwise carry. The metrics describe
 *   that mixed operation; the claimed type is tangled_rope because both
 *   components are genuinely present and the enforcement machinery is what
 *   holds the allocation in place.
 *
 * KEY AGENTS:
 *   - frontier_ai_developers: Primary target (powerful/constrained) - bears primary liability for capability-level defects
 *   - open_source_maintainers: Primary target (powerless/trapped) - bears the same liability without the capacity to absorb it
 *   - downstream_deployers: Primary beneficiary (organized/mobile) - receives externalized capability risk
 *   - liability_insurers: Secondary beneficiary (institutional/arbitrage) - underwrites and prices the concentrated exposure
 *   - regulatory_agencies: Agenda setter (institutional/analytical) - allocates responsibility by statute
 *   - harm_claimants: Beneficiary and absent voice (powerless/constrained) - gains a solvent defendant but no seat at rulemaking
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(liability_attribution__developer_liability, 0.68).
domain_priors:suppression_score(liability_attribution__developer_liability, 0.45).
domain_priors:theater_ratio(liability_attribution__developer_liability, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(liability_attribution__developer_liability, extractiveness, 0.68).
narrative_ontology:constraint_metric(liability_attribution__developer_liability, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(liability_attribution__developer_liability, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(liability_attribution__developer_liability, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(liability_attribution__developer_liability, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(liability_attribution__developer_liability, tangled_rope).
narrative_ontology:human_readable(liability_attribution__developer_liability, "Developer-Primary Liability Attribution for Capability Harms").
narrative_ontology:topic_domain(liability_attribution__developer_liability, "technology_governance/legal_theory/regulatory_design").

domain_priors:requires_active_enforcement(liability_attribution__developer_liability).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(liability_attribution__developer_liability, '927ebb9c-bf5f-40b7-8680-a227af6b4200').
narrative_ontology:cs_kernel_codification('927ebb9c-bf5f-40b7-8680-a227af6b4200', formalized).
narrative_ontology:cs_authority_grounding('927ebb9c-bf5f-40b7-8680-a227af6b4200', practice).
narrative_ontology:cs_interpretation_layer_present('927ebb9c-bf5f-40b7-8680-a227af6b4200').
narrative_ontology:cs_reading_relation('927ebb9c-bf5f-40b7-8680-a227af6b4200', liability_attribution__deployer_liability, influences).
narrative_ontology:cs_reading_relation('927ebb9c-bf5f-40b7-8680-a227af6b4200', liability_attribution__shared_liability, coexists_with).
narrative_ontology:cs_axiom('927ebb9c-bf5f-40b7-8680-a227af6b4200', foundational, capability_creation_grounds_primary_duty).
narrative_ontology:cs_axiom_status(capability_creation_grounds_primary_duty, holdable).
narrative_ontology:cs_axiom_grounding('927ebb9c-bf5f-40b7-8680-a227af6b4200', capability_creation_grounds_primary_duty, deontological).
narrative_ontology:cs_axiom('927ebb9c-bf5f-40b7-8680-a227af6b4200', secondary, opacity_is_developer_burden).
narrative_ontology:cs_axiom_status(opacity_is_developer_burden, holdable).
narrative_ontology:cs_axiom_grounding('927ebb9c-bf5f-40b7-8680-a227af6b4200', opacity_is_developer_burden, empirically_contingent).
narrative_ontology:cs_reference_frame('927ebb9c-bf5f-40b7-8680-a227af6b4200', creator_responsibility_framework).
narrative_ontology:cs_drift_state('927ebb9c-bf5f-40b7-8680-a227af6b4200', contemporary_general_purpose_deployment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('927ebb9c-bf5f-40b7-8680-a227af6b4200', '').
narrative_ontology:cs_kernel_id(liability_attribution__developer_liability, liability_attribution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(liability_attribution__developer_liability, downstream_deployers).
narrative_ontology:constraint_beneficiary(liability_attribution__developer_liability, liability_insurers).
narrative_ontology:constraint_beneficiary(liability_attribution__developer_liability, harm_claimants).
narrative_ontology:constraint_victim(liability_attribution__developer_liability, frontier_ai_developers).
narrative_ontology:constraint_victim(liability_attribution__developer_liability, open_source_maintainers).
narrative_ontology:constraint_vindicates(liability_attribution__developer_liability, creator_responsibility_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build and release the general-purpose models whose behavior determines what harms are possible downstream. Under this allocation they are the primary defendant for capability-level defects, carrying damages, insurance, and disclosure duties. They can absorb or litigate the cost, shape the standard through lobbying and model documentation, and price the risk into API contracts; they cannot exit the liability regime, only negotiate its terms.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, frontier_ai_developers, payer,
    powerful, generational, constrained, global).

% Publish model weights and code without the legal, actuarial, or insurance infrastructure of a commercial developer. The same attribution that reaches the frontier lab reaches them, but they have no capacity to comply with documentation and testing duties, no indemnity from a deployer, and no realistic path to abandoning the artifacts their communities depend on. A single claim would end both them and the model.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, open_source_maintainers, payer,
    powerless, biographical, trapped, global).

% Integrate the capability into products and services and choose where, how, and on whom it is used. Under developer-primary attribution the capability-level risk they would otherwise carry is externalized upstream onto the party that produced the model, and their contractual indemnities from developers are strengthened. They can switch vendors, self-host open weights, or relocate operations; the liability that remains for them is deployment-specific and comparatively bounded.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, downstream_deployers, beneficiary,
    organized, biographical, mobile, national).

% Underwrite the exposure that developer-primary attribution concentrates into a small number of upstream firms. They collect premiums against capability-level risk, set the documentation and testing conditions that developers must satisfy to be insurable, and can withdraw coverage or reprice it. They bear no liability themselves while shaping what compliance looks like.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, liability_insurers, beneficiary,
    institutional, generational, arbitrage, global).

% Draft and enforce the statutory allocation of responsibility across the value chain, and investigate harms after the fact. They set who must disclose what, who must test, and who is presumed liable. Their mandate is public protection; their capacity is limited relative to the industry, and their interpretive choices determine which reading of liability attribution is operative.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, regulatory_agencies, agenda_setter,
    institutional, generational, analytical, national).

% Have been injured by a deployed system and seek recovery. Developer-primary attribution gives them a solvent, well-resourced defendant rather than an opaque deployment chain, which is a real advantage in court. They have no seat at the rulemaking table, cannot inspect the model, and depend on courts and counsel to translate their injury into a cognizable claim.
narrative_ontology:constraint_stakeholder(liability_attribution__developer_liability, harm_claimants, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(liability_attribution__developer_liability, harm_claimants, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(liability_attribution__developer_liability, downstream_deployers).
narrative_ontology:fixing_cost_class(liability_attribution__developer_liability, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns responsibility for capability-level harm to a definite party so that injured users have a solvent defendant, developers internalize some of the cost of unsafe release, and deployers can rely on a known upstream allocation when deciding what to build.
% TRANSFER_FUNCTION: Moves money - damages, insurance premiums, compliance and documentation costs - from developers toward harmed claimants and toward insurers, and moves capability-level risk from deployers onto developers.
% ABSENT_VOICES: People harmed by deployed systems, and open-source contributors who never negotiated the allocation, are absent from the rulemaking; they would object that the seat bearing the cost is not the seat that chose the use. The harm_claimants stakeholder is the partly-included version of that voice, admitted as a beneficiary of recovery but not as a participant.
% DISAPPEARANCE_RATIONALE: If developer-primary liability vanished overnight, deployers would immediately carry capability-level risk, insurance underwriting would reprice across the chain, indemnity and API contracts would be rewritten, and claimants would face a much more fragmented set of defendants - the arrangement of responsibility, not the technology, would reorganize.
% FOUNDING_PROBLEM: General-purpose capabilities produce harms that cannot be traced to a single deployment decision; some party must be responsible for defects that originate in the model itself.
% FOUNDING_PROBLEM_CORROBORATION: Developers and insurers attest that capability-level defects exist and are only visible upstream; deployers, some regulators, and economic analysts attest that harm is realized at deployment and that upstream attribution over-collects from creators. No independent evidence establishes that developer-primary attribution actually reduces harm - that claim is asserted by the benefiting and paying parties, not corroborated from outside them.
narrative_ontology:disappearance_verdict(liability_attribution__developer_liability, world_rearranges).
narrative_ontology:founding_problem_status(liability_attribution__developer_liability, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(liability_attribution__developer_liability, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(liability_attribution__developer_liability, 'none', 1).
narrative_ontology:epsilon_provenance(liability_attribution__developer_liability, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(liability_attribution__developer_liability_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(liability_attribution__developer_liability, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(liability_attribution__developer_liability_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.68: liability costs are decoupled from any single developer's marginal contribution and are concentrated on whoever ships the weights. Suppression 0.45: a developer cannot opt out of tort exposure; compliance takes the form of documentation, evaluation, and insurance conditions rather than formal coercion, so suppression is moderate but real. Theater 0.42: a growing share of developer compliance activity is disclosure and model-card production whose safety effect is unverified, while the functional core - testing before release - remains real. Accessibility collapse 0.5: alternatives (contractual indemnity, open-weight self-hosting, jurisdictional arbitrage) remain partly open. Resistance 0.62: developers, open-source communities, and deployer advocates all contest the allocation. The measurement series (base_extractiveness, theater_ratio, suppression_requirement) are authored on one shared seven-point grid over the interval so no metric is sampled on a grid another metric does not share.
 *
 * PERSPECTIVAL GAP:
 *   From the developer seat the regime is an enforced transfer with an unpayable tail; from the deployer seat it is relief from the risk of using the capability; from the insurer seat it is a premium pool with underwriting leverage; from the claimant seat it is a rare solvent path to recovery. The same structure computes differently by seat because directionality is derived from beneficiary/victim declarations and exit options, not from the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Frontier developers are declared victims/payers: they pay damages, insurance, and compliance costs and cannot exit the regime (constrained), though their power to shape terms is real - the directionality override for the powerful atom (0.62 rather than near 1.0) records that they are targets who partly write the rules, not trapped targets. Open-source maintainers are the same nominal role with no shaping capacity at all (powerless/trapped), so they sit near the full-target end. Deployers are mobile and organized and receive the externalized risk, so they sit near the beneficiary end. Insurers are institutional with arbitrage-grade exit; they collect premiums without bearing the liability. Claimants are beneficiaries of the recovery path but structurally excluded from rulemaking.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. It prevents a pure-extraction mislabel (snare) because the coordination function is real: claimants do recover, and developers do test more when they bear the cost of failure. It also prevents a pure-coordination mislabel (rope) because the allocation is not costless for the parties it lands on and is held in place by enforcement and insurance rather than by the participants' agreement - open-source maintainers pay without having been part of any bargain. The founding problem (capability-level harm with no single deployment to blame) remains contested; if it were judged dead while the arrangement persisted, the R5 mismatch consumer would flag a captured/zombie regime and the theater ratio would be the evidence to check.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_seat_allocation,
    'Which seat in the value chain bears primary liability for a harm produced by a general-purpose capability - the creator of the capability, the party that controls deployment, or both in proportion to contribution?',
    'This story instantiates the developer_liability reading of the liability_attribution kernel. The sibling readings (deployer_liability, shared_liability) are separate constraints with their own epsilon, beneficiary sets, and stakeholder surfaces; comparing their computed classifications resolves which reading the structural evidence supports in a given jurisdiction.',
    'If deployment-context control dominates causal contribution, the deployer_liability reading absorbs this one and the developer victim set inverts into a beneficiary set; if causal contribution dominates, this reading stands and deployers remain externalized-risk beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_seat_allocation, conceptual, 'Which seat bears primary liability - one reading of the liability_attribution kernel.').

omega_variable(
    opacity_burden_allocation,
    'Is the opacity of a model the developer''s burden to manage or disclose, or an irreducible property shared by everyone who uses it?',
    'Evidence that interpretability, evaluation, and documentation practices materially reduce harm at the developer stage; or evidence that harms are determined by deployment context that developers cannot observe.',
    'If opacity is irreducible, developer-primary liability penalizes creators for information they cannot possess and pushes toward shared liability; if it is manageable, the developer is the cheapest cost avoider and this reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(opacity_burden_allocation, empirical, 'Whether opacity is a developer-controlled variable.').

omega_variable(
    open_source_liability_incidence,
    'Does developer-primary liability actually land on open-source maintainers, or is it absorbed by downstream commercial deployers through indemnity and contract?',
    'Insurance underwriting data and litigation records showing which party named in claims against open-weight models actually pays.',
    'If incidence stays upstream, the extractiveness and suppression of this reading are higher than the nominal victim set suggests; if downstream absorption occurs, the beneficiary structure is closer to deployer_liability in practice.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(open_source_liability_incidence, empirical, 'Whether liability incidence matches the formal allocation.').

omega_variable(
    liability_cost_pass_through,
    'Can developers pass liability costs to deployers through pricing, API terms, and indemnity, inverting the beneficiary structure?',
    'Comparison of contract terms and price movements after liability-relevant regulatory changes; actuarial analysis of who ultimately funds premiums.',
    'Full pass-through would make deployers the real payers and developers nominal targets, moving this constraint toward a rope-like classification; no pass-through leaves the developer as the true target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liability_cost_pass_through, empirical, 'Whether liability costs flow back downstream.').

omega_variable(
    causal_contribution_vs_control_axis,
    'Should attribution follow causal contribution to the capability or control over the deployment decision?',
    'Comparative analysis of jurisdictions that have adopted each principle and of the outcomes for harm reduction and recovery.',
    'This axis is where this reading diverges from its siblings: contribution favors developer_liability, control favors deployer_liability, and a documented split favors shared_liability.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_contribution_vs_control_axis, conceptual, 'The allocation principle separating the kernel readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(liability_attribution__developer_liability, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(liab_tr_t0, liability_attribution__developer_liability, theater_ratio, 0, 0.18).
narrative_ontology:measurement(liab_tr_t2, liability_attribution__developer_liability, theater_ratio, 2, 0.22).
narrative_ontology:measurement(liab_tr_t4, liability_attribution__developer_liability, theater_ratio, 4, 0.26).
narrative_ontology:measurement(liab_tr_t6, liability_attribution__developer_liability, theater_ratio, 6, 0.3).
narrative_ontology:measurement(liab_tr_t8, liability_attribution__developer_liability, theater_ratio, 8, 0.34).
narrative_ontology:measurement(liab_tr_t10, liability_attribution__developer_liability, theater_ratio, 10, 0.38).
narrative_ontology:measurement(liab_tr_t12, liability_attribution__developer_liability, theater_ratio, 12, 0.42).

% Extraction over time
narrative_ontology:measurement(liab_be_t0, liability_attribution__developer_liability, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(liab_be_t2, liability_attribution__developer_liability, base_extractiveness, 2, 0.45).
narrative_ontology:measurement(liab_be_t4, liability_attribution__developer_liability, base_extractiveness, 4, 0.51).
narrative_ontology:measurement(liab_be_t6, liability_attribution__developer_liability, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(liab_be_t8, liability_attribution__developer_liability, base_extractiveness, 8, 0.61).
narrative_ontology:measurement(liab_be_t10, liability_attribution__developer_liability, base_extractiveness, 10, 0.65).
narrative_ontology:measurement(liab_be_t12, liability_attribution__developer_liability, base_extractiveness, 12, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(liab_su_t0, liability_attribution__developer_liability, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(liab_su_t2, liability_attribution__developer_liability, suppression_requirement, 2, 0.24).
narrative_ontology:measurement(liab_su_t4, liability_attribution__developer_liability, suppression_requirement, 4, 0.29).
narrative_ontology:measurement(liab_su_t6, liability_attribution__developer_liability, suppression_requirement, 6, 0.33).
narrative_ontology:measurement(liab_su_t8, liability_attribution__developer_liability, suppression_requirement, 8, 0.38).
narrative_ontology:measurement(liab_su_t10, liability_attribution__developer_liability, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(liab_su_t12, liability_attribution__developer_liability, suppression_requirement, 12, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(liability_attribution__developer_liability, enforcement_mechanism).
narrative_ontology:affects_constraint(liability_attribution__developer_liability, deployer_liability).
narrative_ontology:affects_constraint(liability_attribution__developer_liability, shared_liability).

% DUAL FORMULATION NOTE:
% The liability_attribution kernel decomposes into deployer_liability, developer_liability, and shared_liability. They share a referent - the standing arrangement of responsibility for capability harms - but differ in the seat assigned the payer role, so each has its own epsilon and its own beneficiary/victim declaration. The three are linked by affects_constraints so that a change in one reading's legitimacy propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(liability_attribution__developer_liability, powerful, 0.62).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
