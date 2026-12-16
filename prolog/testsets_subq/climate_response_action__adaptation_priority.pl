% ============================================================================
% CONSTRAINT STORY: climate_response_action__adaptation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_action__adaptation_priority, []).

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
 *   constraint_id: climate_response_action__adaptation_priority
 *   human_readable: Adaptation-First Climate Response Finance Regime
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   This file is one reading of the climate_response_action kernel. The
 *   adaptation_priority reading holds that committed warming is now large
 *   enough that the response should be organized around protecting
 *   populations from hazards rather than around further abatement, and that
 *   protection of the most vulnerable is the first obligation. It is
 *   instantiated by the UNFCCC adaptation articles, the Paris Article 7
 *   architecture, national adaptation plans, and the multilateral funds that
 *   disburse roughly $50-100B/yr against an assessed $540B/yr need for
 *   universal protection. Its sibling readings are mitigation_priority
 *   (abatement under growth-based technological substitution) and
 *   degrowth_transformation (sufficiency and throughput reduction). It is a
 *   separate constraint from either sibling because its beneficiary/victim
 *   structure and its extractiveness differ: the transfer runs from
 *   developed-country budgets and capital markets to infrastructure
 *   providers, insurers, fund administrators, and creditors, while recipient
 *   states carry debt service and residual risk. The $350B North-South
 *   financing gap is the structural signature of the reading rather than a
 *   financing detail: the arrangement protects what can pay to be protected
 *   and indebts what cannot.
 *
 * KEY AGENTS:
 *   - developed_nation_fiscal_authorities: agenda setter with secondary beneficiary position (institutional/constrained) - authorize and condition the transfer, retain abatement flexibility
 *   - adaptation_infrastructure_providers: beneficiary (organized/mobile) - collect from every dollar disbursed, bear no hazard
 *   - multilateral_adaptation_funds: beneficiary with secondary agenda-setter position (institutional/constrained) - administer accreditation and overhead
 *   - insured_coastal_asset_holders: beneficiary (powerful/mobile) - protection follows insurable assets
 *   - adaptation_finance_creditors: beneficiary (institutional/mobile) - hold the debt the transfer creates
 *   - climate_vulnerable_developing_nations: primary target (moderate/constrained) - bear hazard, receive loans, repay
 *   - small_island_low_lying_states: target (powerless/trapped) - territorial risk, minimal finance
 *   - subsistence_agricultural_communities: target (powerless/trapped) - least auditable, least funded
 *   - future_generations: target (powerless/trapped) - inherit accepted warming and the debt
 *   - indigenous_land_stewards: excluded (powerless/constrained) - outside the accredited pipeline
 *   - assessment_science_bodies: analytical observer (analytical/analytical) - assess, bind no one
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_action__adaptation_priority, 0.58).
domain_priors:suppression_score(climate_response_action__adaptation_priority, 0.52).
domain_priors:theater_ratio(climate_response_action__adaptation_priority, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_action__adaptation_priority, extractiveness, 0.58).
narrative_ontology:constraint_metric(climate_response_action__adaptation_priority, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(climate_response_action__adaptation_priority, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_action__adaptation_priority, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_response_action__adaptation_priority, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_action__adaptation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_action__adaptation_priority, "Adaptation-First Climate Response Finance Regime").
narrative_ontology:topic_domain(climate_response_action__adaptation_priority, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_response_action__adaptation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_action__adaptation_priority, '04cc820c-dadc-4df5-8ede-93b9cc03b129').
narrative_ontology:cs_kernel_codification('04cc820c-dadc-4df5-8ede-93b9cc03b129', formalized).
narrative_ontology:cs_authority_grounding('04cc820c-dadc-4df5-8ede-93b9cc03b129', distributed).
narrative_ontology:cs_reading_relation('04cc820c-dadc-4df5-8ede-93b9cc03b129', climate_response_action__mitigation_priority, influences).
narrative_ontology:cs_reading_relation('04cc820c-dadc-4df5-8ede-93b9cc03b129', climate_response_action__degrowth_transformation, coexists_with).
narrative_ontology:cs_axiom('04cc820c-dadc-4df5-8ede-93b9cc03b129', foundational, residual_warming_is_unavoidable).
narrative_ontology:cs_axiom_status(residual_warming_is_unavoidable, holdable).
narrative_ontology:cs_axiom_grounding('04cc820c-dadc-4df5-8ede-93b9cc03b129', residual_warming_is_unavoidable, empirically_contingent).
narrative_ontology:cs_axiom('04cc820c-dadc-4df5-8ede-93b9cc03b129', foundational, protection_of_vulnerable_populations_is_the_primary_obligation).
narrative_ontology:cs_axiom_status(protection_of_vulnerable_populations_is_the_primary_obligation, holdable).
narrative_ontology:cs_axiom_grounding('04cc820c-dadc-4df5-8ede-93b9cc03b129', protection_of_vulnerable_populations_is_the_primary_obligation, deontological).
narrative_ontology:cs_axiom('04cc820c-dadc-4df5-8ede-93b9cc03b129', secondary, adaptation_finance_is_owed_by_historical_emitters).
narrative_ontology:cs_axiom_status(adaptation_finance_is_owed_by_historical_emitters, holdable).
narrative_ontology:cs_axiom_grounding('04cc820c-dadc-4df5-8ede-93b9cc03b129', adaptation_finance_is_owed_by_historical_emitters, conventional).
narrative_ontology:cs_reference_frame('04cc820c-dadc-4df5-8ede-93b9cc03b129', vulnerability_protection_primacy).
narrative_ontology:cs_drift_state('04cc820c-dadc-4df5-8ede-93b9cc03b129', contemporary_post_paris, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('04cc820c-dadc-4df5-8ede-93b9cc03b129', '').
narrative_ontology:cs_kernel_id(climate_response_action__adaptation_priority, climate_response_action).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_action__adaptation_priority, adaptation_finance_creditors).
narrative_ontology:constraint_beneficiary(climate_response_action__adaptation_priority, adaptation_infrastructure_providers).
narrative_ontology:constraint_beneficiary(climate_response_action__adaptation_priority, developed_nation_fiscal_authorities).
narrative_ontology:constraint_beneficiary(climate_response_action__adaptation_priority, insured_coastal_asset_holders).
narrative_ontology:constraint_beneficiary(climate_response_action__adaptation_priority, multilateral_adaptation_funds).
narrative_ontology:constraint_victim(climate_response_action__adaptation_priority, climate_vulnerable_developing_nations).
narrative_ontology:constraint_victim(climate_response_action__adaptation_priority, future_generations).
narrative_ontology:constraint_victim(climate_response_action__adaptation_priority, small_island_low_lying_states).
narrative_ontology:constraint_victim(climate_response_action__adaptation_priority, subsistence_agricultural_communities).
narrative_ontology:constraint_vindicates(climate_response_action__adaptation_priority, differentiated_responsibility_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authorize and condition the adaptation transfer, set the accounting rules that let loans count as support, and decide how much of the response goes to protection versus abatement. Their own populations are insured and engineered, so the hazard they personally bear is small while the leverage the arrangement preserves is large. Leaving the agenda they convene is politically costly but physically open.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, developed_nation_fiscal_authorities, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(climate_response_action__adaptation_priority, developed_nation_fiscal_authorities, beneficiary).

% Design and build sea walls, irrigation, early-warning systems, and cooling infrastructure with the disbursed capital. They collect a share of every dollar spent and bear none of the hazard they are hired against; the same capabilities would serve any climate policy or none, so their exit is easy.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, adaptation_infrastructure_providers, beneficiary,
    organized, biographical, mobile, global).

% Administer accredited finance: vet projects, set eligibility criteria, and take overhead from each allocation. Their mandate and budget depend on the adaptation framing continuing, and donor preferences shape what they approve, so their authority is real but derivative. Dissolution is not theirs to choose.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, multilateral_adaptation_funds, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(climate_response_action__adaptation_priority, multilateral_adaptation_funds, agenda_setter).

% Own the ports, property, and productive assets that adaptation spending most reliably protects. Their assets are insurable and their governments can finance defenses, so a hazard that is existential for a farmer is for them a capital-allocation problem. They can relocate or divest, and protection follows their assets because their assets can pay for it.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, insured_coastal_asset_holders, beneficiary,
    powerful, biographical, mobile, national).

% Hold the debt issued to finance protection. Every loan rather than grant enlarges their claim on the future fiscal capacity of the states least able to service it. They bear almost none of the hazard themselves; their risk is credit risk, which they price and can shed by selling.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, adaptation_finance_creditors, beneficiary,
    institutional, generational, mobile, global).

% Bear the hazard and most of the fiscal burden of protecting their own populations. They receive finance on terms they rarely set, often as loans that add to debt service, and must co-finance projects from strained budgets. They can refuse a loan but cannot refuse the storm; their leverage is numbers and standing, not exit.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, climate_vulnerable_developing_nations, payer,
    moderate, generational, constrained, national).

% Face inundation as a territorial question rather than an insurance one, with almost no domestic capacity to finance protection. What reaches them is small grants and post-disaster relief while the physical risk is existential. They have voice in negotiations and no exit: no defense preserves territory if warming continues.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, small_island_low_lying_states, payer,
    powerless, generational, trapped, national).

% Depend directly on rainfall, soil, and seasonal predictability, and lack the titles, credit history, and audit capacity that accredited funds require. Projects that reach them are smaller and later than those reaching titled assets, while their losses are immediate. Exit means migration, which usually means losing the land base.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, subsistence_agricultural_communities, payer,
    powerless, biographical, trapped, local).

% Inherit the warming this reading accepts as inevitable together with the debt contracted to finance protection. They receive the residual risk that protected assets do not absorb and hold no seat where the trade-off is set; their only representation is through proxies who discount them.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Manage land and coastal systems that often protect more cheaply than engineered alternatives, but sit outside the accredited pipeline for lack of the legal and accounting forms funds require. They are consulted rather than seated, and their proposals are ranked by criteria they did not write.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, indigenous_land_stewards, excluded,
    powerless, generational, constrained, regional).

% Assess the hazard, the protection gap, and the effectiveness of adaptation spending. They produce the evidence every other seat cites, but they allocate nothing and bear no hazard; their reports are read by all and bind none.
narrative_ontology:constraint_stakeholder(climate_response_action__adaptation_priority, assessment_science_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_action__adaptation_priority, adaptation_finance_creditors).
narrative_ontology:fixing_cost_class(climate_response_action__adaptation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces shared protection against a hazard no household can manage alone: early-warning systems, coastal and river defenses, water storage, heat response, drought-tolerant agriculture, and risk pooling. The hazard is physical and the protection is a public good with real returns, which is why the arrangement recruits genuine participation and not only compliance.
% TRANSFER_FUNCTION: Moves roughly $50-100B/yr of public and private capital (against an assessed $540B/yr need for universal protection) from developed-country budgets and capital markets into infrastructure contracts, insurance, and fund administration, and increasingly into sovereign debt service paid by the states receiving it. Protection flows toward assets that can be insured and co-financed; residual risk stays with the populations that cannot.
% ABSENT_VOICES: Future generations, who bear the warming this reading accepts and the debt it contracts, and Indigenous land stewards, whose often cheaper protection proposals fall outside accredited pipelines. Also absent in practice though present in the room are subsistence communities whose priorities are ranked by criteria they did not write; abatement constituencies argue the inevitability framing forecloses their option but do not control allocation.
% DISAPPEARANCE_RATIONALE: If the transfer and its protection apparatus vanished overnight, exposed populations would lose early-warning and defense systems, insured assets would reprice, funds and their implementing contractors would dissolve, and climate-vulnerable states would face immediate humanitarian and fiscal shock. The physical hazard would be unchanged, which is precisely why the arrangement is durable and why its composition matters.
% FOUNDING_PROBLEM: Industrial emissions created climate hazards that fall hardest on populations with the least capacity to absorb them, and no mechanism existed to finance protection for those who could not pay for it.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting set by small-island and least-developed-country negotiators, by IPCC Working Group II assessments documenting a widening adaptation finance gap, and by independent finance-accounting analysts who find that much reported adaptation support is relabelled development aid or non-concessional lending. The benefiting seats attest the same founding problem, which is why the external attestation is the load-bearing part.
narrative_ontology:disappearance_verdict(climate_response_action__adaptation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_action__adaptation_priority, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_action__adaptation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_action__adaptation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_action__adaptation_priority, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_action__adaptation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_action__adaptation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_action__adaptation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: the transfer is real protection, but a large share is captured en route as overhead, contractor margin, and interest, and the protection that arrives correlates with ability to co-finance rather than with hazard exposure. Suppression is 0.52 and is not scaled by anything - it describes the arrangement's foreclosure of alternatives, not its size. The foreclosure is fiscal and discursive rather than violent: 'temperature rise as inevitable' removes abatement from the agenda, and loan conditionality removes the no-debt option from recipient budgets. Theater is 0.44 because pledges, doubling commitments, and resilience accounting run well ahead of delivered, needs-based, grant-based protection. Accessibility collapse is 0.45 because abatement alternatives remain partly available and actively advocated, so the collapse is incomplete. Resistance is 0.55 from debt-justice campaigns, small-island negotiators, abatement constituencies, and community organizations. The measurement series run on one shared time grid (0, 6, 12, 18, 24, 30) with every metric authored at every point: rising base_extractiveness tracks the shift from grant to loan finance and toward asset protection, rising theater_ratio tracks the pledged-versus-delivered gap, and the suppression_requirement series tracks the hardening of accreditation, measurement, and conditionality over the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the fund administrator's seat this is a functioning multilateral mechanism: projects are vetted, safeguards applied, and capital moved where no other capital exists. From the small-island seat the same structure is a rationing device: assessed need is many multiples of what arrives, what arrives is often a small grant or relief after the event, and the residual risk is territorial. From the creditor's seat the debt is an asset; from the subsistence community's seat it is a claim on a budget that could have been a well. These are not opinions about one fact but positions relative to one structure, and the engine computes them from the structural data rather than from this text.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiary groups sit at the low-d end: creditors, infrastructure providers, developed-country fiscal authorities, insured asset holders, and the funds are subsidized by the arrangement. The declared victim groups sit at the high-d end, and exit modulation pushes them further - all four have constrained or trapped exit, and identity_locked is unnecessary because the lock is physical exposure and fiscal dependence, not identity. What makes this a hybrid rather than pure extraction is that the same transfer that pays the beneficiaries also protects some of the victims: the coordination function is genuine, and the asymmetry is in the composition and incidence of the transfer rather than in its existence.
 *
 * MANDATROPHY ANALYSIS:
 *   The mislabeling risk here runs both ways. Read as pure coordination ('we are protecting the vulnerable'), the arrangement's asset bias, loan composition, and $350B gap disappear. Read as pure extraction ('a debt vehicle with green branding'), the early-warning systems and defenses that demonstrably save lives disappear. The structural data supports the hybrid: genuine protection plus asymmetric incidence. The R5 genealogy is the discriminator - if the founding problem were dead while the arrangement persisted, this would be a vestige or a capture case; the founding problem is live, which is why it remains a working hybrid that could be reformed rather than a husk that should be abolished.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    inevitability_premise_status,
    'Is ''temperature rise as inevitable'' a physical constraint or a political framing that forecloses the mitigation reading?',
    'Compare committed warming under current policies against warming achievable under rapid abatement; if a substantial fraction of projected warming remains avoidable, the inevitability premise is a framing claim rather than a physical one.',
    'If the premise is political, this reading suppresses mitigation_priority rather than coexisting with it, and the extractiveness measured here understates the burden shifted onto future generations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inevitability_premise_status, conceptual, 'Whether the reading''s central premise is physical or chosen.').

omega_variable(
    financing_incidence_across_readings,
    'How would the $350B North-South financing gap and the $540B annual requirement differ under the mitigation_priority or degrowth_transformation readings?',
    'Model the capital requirement and its incidence under each reading''s allocation rule, then compare who bears the transfer in each case.',
    'If the gap is larger under adaptation_priority than under its siblings, the reading''s claim to prioritize vulnerable populations is undercut by its own fiscal structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(financing_incidence_across_readings, empirical, 'Cross-reading comparison of the financing burden.').

omega_variable(
    loan_versus_grant_composition,
    'What share of adaptation finance is concessional grant rather than debt, and does debt service leave recipient fiscal space net negative?',
    'Biennial assessment data with net-flow accounting that subtracts debt service from disbursements, disaggregated by recipient income group.',
    'A debt-heavy composition converts a coordination transfer into a durable claim on the states least able to service it, raising effective extraction for the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(loan_versus_grant_composition, empirical, 'Whether the transfer is a grant or a loan.').

omega_variable(
    protection_versus_asset_bias,
    'Does adaptation spending reduce harm to people, or does it mostly protect insurable assets?',
    'Attribution studies of adaptation projects against counterfactual harm, disaggregated by the income and hazard exposure of the protected population.',
    'If spending is asset-biased, the coordination function is weaker than claimed and the constraint moves toward the extraction end for the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protection_versus_asset_bias, empirical, 'Whether protection follows hazard or ability to pay.').

omega_variable(
    adaptation_mitigation_moral_hazard,
    'Does prioritizing adaptation reduce abatement ambition, and by how much?',
    'Compare abatement pledges and finance across policy regimes with differing degrees of adaptation emphasis, controlling for hazard exposure and income.',
    'If the effect is substantial, the higher future warming accepted by this reading lands on future generations, whose directionality sits at the target end with no exit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adaptation_mitigation_moral_hazard, empirical, 'Whether adaptation priority displaces mitigation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_action__adaptation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_action__adaptation_priority, theater_ratio, 0, 0.18).
narrative_ontology:measurement(clim_tr_t6, climate_response_action__adaptation_priority, theater_ratio, 6, 0.24).
narrative_ontology:measurement(clim_tr_t12, climate_response_action__adaptation_priority, theater_ratio, 12, 0.3).
narrative_ontology:measurement(clim_tr_t18, climate_response_action__adaptation_priority, theater_ratio, 18, 0.36).
narrative_ontology:measurement(clim_tr_t24, climate_response_action__adaptation_priority, theater_ratio, 24, 0.41).
narrative_ontology:measurement(clim_tr_t30, climate_response_action__adaptation_priority, theater_ratio, 30, 0.44).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_action__adaptation_priority, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(clim_be_t6, climate_response_action__adaptation_priority, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(clim_be_t12, climate_response_action__adaptation_priority, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(clim_be_t18, climate_response_action__adaptation_priority, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(clim_be_t24, climate_response_action__adaptation_priority, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(clim_be_t30, climate_response_action__adaptation_priority, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_action__adaptation_priority, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(clim_su_t6, climate_response_action__adaptation_priority, suppression_requirement, 6, 0.45).
narrative_ontology:measurement(clim_su_t12, climate_response_action__adaptation_priority, suppression_requirement, 12, 0.47).
narrative_ontology:measurement(clim_su_t18, climate_response_action__adaptation_priority, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(clim_su_t24, climate_response_action__adaptation_priority, suppression_requirement, 24, 0.51).
narrative_ontology:measurement(clim_su_t30, climate_response_action__adaptation_priority, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_action__adaptation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_response_action__adaptation_priority, climate_response_action__mitigation_priority).
narrative_ontology:affects_constraint(climate_response_action__adaptation_priority, climate_response_action__degrowth_transformation).

% DUAL FORMULATION NOTE:
% One kernel (climate_response_action) decomposed into three readings under the invariance principle: adaptation_priority centres protection of the vulnerable under accepted warming; mitigation_priority centres abatement under growth-based technological substitution; degrowth_transformation centres sufficiency and throughput reduction. The three have different beneficiary/victim structures and different extractiveness, so they are separate constraints rather than one constraint with a measurement parameter. The edges are directional: this reading reallocates finance and legitimacy away from the mitigation reading while coexisting with the degrowth reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
