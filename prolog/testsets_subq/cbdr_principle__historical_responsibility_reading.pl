% ============================================================================
% CONSTRAINT STORY: cbdr_principle__historical_responsibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_cbdr_principle__historical_responsibility_reading, []).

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
 *   constraint_id: cbdr_principle__historical_responsibility_reading
 *   human_readable: Binding historical-responsibility allocation of mitigation burdens and loss-and-damage finance
 *   domain: international_climate_governance/treaty_law/development_economics
 *
 * SUMMARY:
 *   This constraint is the historical-responsibility reading of the
 *   common-but-differentiated-responsibilities principle: developed parties
 *   owe binding emissions reductions calibrated to cumulative historical
 *   emissions, plus loss-and-damage and adaptation finance for the states
 *   most exposed to warming. It allocates a common-pool resource and is
 *   carried by treaty language (UNFCCC Article 3.1, the 1997 quantified
 *   targets, the 2022 loss-and-damage decision and the 2023 fund) and by the
 *   machinery of COPs, the Green Climate Fund, and the Loss and Damage Fund.
 *   Structurally it is a burden-sharing arrangement with a real coordination
 *   function and an asymmetric distribution: transfers and abatement costs
 *   flow from a small set of economies toward a much larger set of claimants,
 *   while a third set of large emitters is exempt by classification.
 *   Developed parties are at once rule-makers and obligated payers;
 *   vulnerable states are moral claimants and recipients; large emerging
 *   emitters are beneficiaries of the annex binary.
 *
 * KEY AGENTS:
 *   - annex_i_developed_state_parties: obligated payers and co-architects (institutional/constrained) â bear abatement and transfer duties
 *   - developed_nation_taxpayers: final incidence of the transfer (organized/constrained) â pay without a negotiating seat
 *   - carbon_intensive_industry_in_developed_economies: organized capital with relocation options (powerful/arbitrage) â passes cost downward
 *   - climate_vulnerable_claimant_states: moral claimants and finance recipients (organized/constrained) â cannot exit exposure
 *   - recipient_state_governments: disbursement controllers (organized/constrained) â mediate what reaches populations
 *   - large_emerging_emitter_states: exempt by classification and finance-eligible (powerful/mobile) â the sharpest asymmetry
 *   - climate_vulnerable_populations: intended beneficiaries outside the conversation (powerless/trapped)
 *   - unfccc_secretariat_and_fund_boards: administrators of eligibility and disbursement (institutional/constrained)
 *   - indigenous_and_local_community_representatives: excluded from allocation decisions (powerless/constrained)
 *   - international_courts_and_advisory_bodies: analytical observers that can re-describe the obligation (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(cbdr_principle__historical_responsibility_reading, 0.52).
domain_priors:suppression_score(cbdr_principle__historical_responsibility_reading, 0.4).
domain_priors:theater_ratio(cbdr_principle__historical_responsibility_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(cbdr_principle__historical_responsibility_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(cbdr_principle__historical_responsibility_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(cbdr_principle__historical_responsibility_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(cbdr_principle__historical_responsibility_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(cbdr_principle__historical_responsibility_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(cbdr_principle__historical_responsibility_reading, tangled_rope).
narrative_ontology:human_readable(cbdr_principle__historical_responsibility_reading, "Binding historical-responsibility allocation of mitigation burdens and loss-and-damage finance").
narrative_ontology:topic_domain(cbdr_principle__historical_responsibility_reading, "international_climate_governance/treaty_law/development_economics").

domain_priors:requires_active_enforcement(cbdr_principle__historical_responsibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(cbdr_principle__historical_responsibility_reading, 'a6963df4-5442-4eff-acf5-2fb95634ebca').
narrative_ontology:cs_kernel_codification('a6963df4-5442-4eff-acf5-2fb95634ebca', fixed_text).
narrative_ontology:cs_authority_grounding('a6963df4-5442-4eff-acf5-2fb95634ebca', lineage).
narrative_ontology:cs_interpretation_layer_present('a6963df4-5442-4eff-acf5-2fb95634ebca').
narrative_ontology:cs_reading_relation('a6963df4-5442-4eff-acf5-2fb95634ebca', cbdr_principle__voluntary_commitment_reading, influences).
narrative_ontology:cs_axiom('a6963df4-5442-4eff-acf5-2fb95634ebca', foundational, cumulative_historical_emissions_ground_binding_allocations).
narrative_ontology:cs_axiom_status(cumulative_historical_emissions_ground_binding_allocations, holdable).
narrative_ontology:cs_axiom_grounding('a6963df4-5442-4eff-acf5-2fb95634ebca', cumulative_historical_emissions_ground_binding_allocations, deontological).
narrative_ontology:cs_axiom('a6963df4-5442-4eff-acf5-2fb95634ebca', foundational, loss_and_damage_finance_is_compensation_not_assistance).
narrative_ontology:cs_axiom_status(loss_and_damage_finance_is_compensation_not_assistance, holdable).
narrative_ontology:cs_axiom_grounding('a6963df4-5442-4eff-acf5-2fb95634ebca', loss_and_damage_finance_is_compensation_not_assistance, deontological).
narrative_ontology:cs_axiom('a6963df4-5442-4eff-acf5-2fb95634ebca', secondary, developed_party_duties_are_quantified_obligations).
narrative_ontology:cs_axiom_status(developed_party_duties_are_quantified_obligations, holdable).
narrative_ontology:cs_axiom_grounding('a6963df4-5442-4eff-acf5-2fb95634ebca', developed_party_duties_are_quantified_obligations, conventional).
narrative_ontology:cs_reference_frame('a6963df4-5442-4eff-acf5-2fb95634ebca', historical_responsibility_allocation_framework).
narrative_ontology:cs_drift_state('a6963df4-5442-4eff-acf5-2fb95634ebca', paris_implementation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a6963df4-5442-4eff-acf5-2fb95634ebca', '').
narrative_ontology:cs_kernel_id(cbdr_principle__historical_responsibility_reading, cbdr_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(cbdr_principle__historical_responsibility_reading, climate_vulnerable_claimant_states).
narrative_ontology:constraint_beneficiary(cbdr_principle__historical_responsibility_reading, recipient_state_governments).
narrative_ontology:constraint_beneficiary(cbdr_principle__historical_responsibility_reading, large_emerging_emitter_states).
narrative_ontology:constraint_victim(cbdr_principle__historical_responsibility_reading, annex_i_developed_state_parties).
narrative_ontology:constraint_victim(cbdr_principle__historical_responsibility_reading, developed_nation_taxpayers).
narrative_ontology:constraint_victim(cbdr_principle__historical_responsibility_reading, carbon_intensive_industry_in_developed_economies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(cbdr_principle__historical_responsibility_reading, climate_vulnerable_populations).
narrative_ontology:constraint_vindicates(cbdr_principle__historical_responsibility_reading, polluter_pays_principle).
narrative_ontology:constraint_vindicates(cbdr_principle__historical_responsibility_reading, common_but_differentiated_responsibilities_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Governments of the industrialized parties that carry quantified mitigation duties calibrated to cumulative historical emissions and are obligated to appropriate adaptation and loss-and-damage finance. They negotiate the rules, sign the texts, and then must deliver domestic legislation and budget appropriations. Withdrawal from the agreements is formally legal and has happened, but exit carries market-access, reputational, and diplomatic costs, and no state can leave the atmosphere. They are simultaneously the architects of the rules and the obligated payers under them.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, annex_i_developed_state_parties, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(cbdr_principle__historical_responsibility_reading, annex_i_developed_state_parties, agenda_setter).

% Households and workers in donor economies who ultimately fund the transfers through taxation and bear the pass-through of abatement costs in energy, transport, and goods prices. They hold no seat at the negotiations; they can change governments but cannot opt out of commitments those governments assume. Their exposure is diffuse per capita but concentrated in energy-intensive regions and in the fiscal burden of pledged contributions.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, developed_nation_taxpayers, payer,
    organized, biographical, constrained, national).

% Firms in power, steel, cement, shipping, and aviation whose assets are devalued by binding mitigation and by the prospect of carbon border adjustment. They hold organized lobbying power and can relocate production and capital to jurisdictions with lighter obligations, so the constraint reaches them unevenly while workers and communities stay put.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, carbon_intensive_industry_in_developed_economies, payer,
    powerful, biographical, arbitrage, global).

% Small-island, least-developed, and drought-exposed states that organized into negotiating blocs to turn historical responsibility and loss-and-damage compensation into enforceable claims. They carry moral authority and treaty language but little material leverage, cannot relocate their territories, and face adaptation costs that rise regardless of how the negotiations resolve.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, climate_vulnerable_claimant_states, beneficiary,
    organized, generational, constrained, global).

% Governments of developing countries that receive adaptation, mitigation, and loss-and-damage finance and that lobby or sit on the fund boards. They control project pipelines and allocation decisions, and the money arrives as grants, loans, and guarantees that mix with ordinary development assistance. What reaches their populations depends on their own institutions.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, recipient_state_governments, beneficiary,
    organized, biographical, constrained, national).

% Large middle-income emitters classified as developing under the convention. Applied through the existing annex structure, the historical-responsibility criterion assigns them no quantified mitigation obligation while leaving them eligible for finance; their cumulative emissions are substantial and rising, which makes their position the sharpest asymmetry in the arrangement. They can act as claimants and recipients at once and shift alignment by forum.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, large_emerging_emitter_states, beneficiary,
    powerful, generational, mobile, global).

% People in exposed places who experience the floods, heat, and crop failures the finance is meant to address. They rarely govern the funds that arrive in their name; adaptation projects reach them through state and multilateral intermediaries. They cannot exit their exposure except by migration, and they hold no negotiating seat.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, climate_vulnerable_populations, excluded,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(cbdr_principle__historical_responsibility_reading, climate_vulnerable_populations, beneficiary).

% The Secretariat and the boards of the Green Climate Fund and the Loss and Damage Fund, which translate political commitments into eligibility rules, project approvals, and disbursements. They administer a structure whose revenue depends on donor pledges they cannot compel. Their institutional standing is tied to the arrangement's continued legitimacy.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, unfccc_secretariat_and_fund_boards, agenda_setter,
    institutional, generational, constrained, global).

% Representatives of indigenous peoples and local communities with land tenure, traditional knowledge, and direct stakes in forest and adaptation projects. They enter some fund processes as observers or through dedicated windows but do not vote in COP decisions or board allocations. They would object that state-level allocation ignores tenure and consent rights.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, indigenous_and_local_community_representatives, excluded,
    powerless, generational, constrained, local).

% Judicial and quasi-judicial bodies, including ICJ advisory proceedings, ITLOS, the European Court of Human Rights, and national climate litigation, that state the legal character of climate obligations. They administer nothing, but their opinions can re-describe the arrangement as a duty of prevention and compensation, shifting what claimant states can demand and what developed states must defend.
narrative_ontology:constraint_stakeholder(cbdr_principle__historical_responsibility_reading, international_courts_and_advisory_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(cbdr_principle__historical_responsibility_reading, recipient_state_governments).
narrative_ontology:fixing_cost_class(cbdr_principle__historical_responsibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one shared allocative rule for a common-pool resource: it assigns mitigation obligations and adaptation/loss finance according to a stated responsibility criterion, so that parties do not each free-ride on the atmosphere while demanding that others abate, and so that finance reaches the most exposed states without bilateral bargaining over each case.
% TRANSFER_FUNCTION: Moves abatement duties and financial resources from historically high-emitting developed states and their taxpayers toward climate-vulnerable and developing states, and allocates the residual global mitigation burden across parties by a responsibility-and-capability standard.
% ABSENT_VOICES: Populations of recipient states who do not control the money received in their name; indigenous and local communities without votes on fund boards; future generations; and the taxpayers of donor states who bear transfers without direct consent. The indigenous and community seat is the one structurally excluded from allocation decisions.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would remove both the allocative rule and the finance channel: developed parties would face no quantified mitigation obligation, vulnerable states would lose the claims they have institutionalized, and the COP/fund/MRV architecture would collapse into bilateral deals or club arrangements. The atmospheric commons itself would remain, so the coordination problem would be re-solved by some other, likely less redistributive, rule.
% FOUNDING_PROBLEM: Industrial-era emissions accumulated in the atmosphere with no allocative rule for the shared carbon budget, and the states most exposed to the consequences were the ones least responsible for them; the parties needed a burden-sharing criterion reconciling formal sovereign equality with sharply unequal responsibility and vulnerability.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the beneficiary set by developed-state governments (which argue the founding problem has become a global-emissions problem requiring action by all major emitters), by IPCC assessments attributing most historical warming to a small set of emitters, and by ICJ advisory proceedings on climate obligations. The claimant states' own attestation is not independent: they sit inside the beneficiary set, so their account is corroborated only by these external sources.
narrative_ontology:disappearance_verdict(cbdr_principle__historical_responsibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(cbdr_principle__historical_responsibility_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(cbdr_principle__historical_responsibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(cbdr_principle__historical_responsibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(cbdr_principle__historical_responsibility_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(cbdr_principle__historical_responsibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(cbdr_principle__historical_responsibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(cbdr_principle__historical_responsibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are authored independently of the claimed type. Extraction 0.52: the arrangement moves real resources and imposes real abatement costs, yet delivered finance is small relative to the obligated economies and far below the stated obligation, so it is neither negligible nor a pure rent. Suppression 0.40: participation is formally voluntary and withdrawal is legal, but exit is costly, the atmospheric commons offers no alternative, and border adjustment now adds external pressure. Theater 0.50: summitry, pledges, and reporting consume a large share of activity while adaptation projects and some abatement are functional. Accessibility collapse 0.30: alternatives stay available and are actively promoted by obligated parties. Resistance 0.60: the obligated economies contest the binding historical criterion, and the criterion's application is itself disputed. The temporal series runs on a single shared grid (1992, 1997, 2001, 2009, 2015, 2021, 2025) so every metric is authored at every examined point: extraction rises as the regime moves from framework to targets to finance mechanisms; theater peaks around the Paris cycle and declines slightly as the loss-and-damage fund becomes a disbursement channel; suppression rises with the turn to trade-based enforcement.
 *
 * PERSPECTIVAL GAP:
 *   From the developed-state seat the arrangement is a negotiated rule it administers and funds, with self-determined elements; from the claimant-state seat it is an unfulfilled legal obligation; from the taxpayer seat it is a transfer assumed without direct consent; from the large-emerging-emitter seat it is a protective classification; from the vulnerable-population seat it is a promise routed around them. The engine computes each seat's classification from role, power, and exit, and the divergence is the measurement the story exists to take.
 *
 * DIRECTIONALITY LOGIC:
 *   Developed-state payers sit toward the target end in the financial dimension because transfers and abatement duties are imposed on them, but they are also architects, which damps their d. Developed-nation taxpayers bear the final incidence with no negotiating seat and constrained exit, so they sit nearest the target end. Carbon-intensive firms sit closer to the beneficiary end than other developed-economy seats because arbitrage remains open to them: capital relocates, so part of the cost is passed to workers and consumers. Claimant states are beneficiaries of the finance and the legal claim, but the constraint does not relieve their exposure, so their benefit is partial. Large emerging emitters are beneficiaries by classification with mobile exit, letting them shift between claimant and payer positions. Vulnerable populations are intended beneficiaries whose receipt is mediated, so their seat should not read as fully subsidized.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabellings have to be avoided. Reading the arrangement as pure coordination would miss that the finance obligation is a one-way transfer held in place by political pressure rather than mutual benefit, and that the exemption of the largest emerging emitters is an asymmetry the coordination story does not explain. Reading it as pure extraction would miss that alternatives are not suppressed, that the claimants are genuinely exposed, and that some allocation rule is necessary for any commons governance. Tangled rope holds both: a genuine coordination function with asymmetric extraction that requires active enforcement. Theater at 0.50 keeps a degradation question open: if bindingness became entirely performative and no party profited from maintaining it, the structure would slide toward inertial maintenance; that concentrated recipients and obligated payers still fight over it argues against that.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the disagreement between this reading and its sibling located in the bindingness of developed-party obligations, in the allocation criterion, or in the primacy of finance versus technology transfer?',
    'Compare the readings'' structural outputs: this reading seats developed states as obligated payers and grants vulnerable states compensatory finance; the sibling keeps contributions self-determined and channels the developed obligation into technology transfer.',
    'If the disagreement is only about the mechanism (finance versus technology transfer), the readings are compatible layers of one framework; if it is about bindingness, they cannot govern the same allocation decision at once.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the disagreement between the historical-responsibility and voluntary-commitment readings is located.').

omega_variable(
    annex_binary_vs_cumulative_accounting,
    'Do obligations attach to the Annex I binary inherited from 1992, or to a continuously computed cumulative-emissions share?',
    'Recompute obligations under cumulative emissions inclusive of non-Annex I parties since 1990, and under per-capita convergence, then compare with the annex-based allocation.',
    'Under continuous accounting large emerging emitters leave the beneficiary set and enter the payer set, widening the extraction base; under the annex binary they stay exempt.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(annex_binary_vs_cumulative_accounting, conceptual, 'The implementation of the responsibility criterion determines who pays.').

omega_variable(
    finance_additionality_and_concessionality,
    'Are the transfers additional to pre-existing development assistance and concessional, or are loans, guarantees, and relabelled aid counted as climate finance?',
    'Independent audit of donor reporting against OECD-DAC baselines with grant-equivalent accounting.',
    'If much of the finance is non-additional loans, the extraction from developed payers is real while the benefit to vulnerable states is far smaller, raising effective extraction and pulling the recipient seats toward the payer side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(finance_additionality_and_concessionality, empirical, 'Whether the arrangement is a genuine net transfer.').

omega_variable(
    bindingness_vs_externalized_enforcement,
    'Is the arrangement''s bindingness carried by the treaty itself, or by external instruments such as border adjustment and litigation that operate outside consensus?',
    'Trace compliance where the treaty has no sanction: compare abatement in jurisdictions exposed to carbon border adjustment with those not exposed.',
    'If enforcement is externalized, the treaty''s binding form is largely performative (theater should be read higher) and effective extraction is driven by trade policy rather than by the climate regime.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(bindingness_vs_externalized_enforcement, empirical, 'Where the constraint''s actual coercive force comes from.').

omega_variable(
    loss_and_damage_attribution_baseline,
    'What baseline separates anthropogenic loss from natural variability, and does it set the size of the compensatory obligation?',
    'Event-attribution studies and methodology reviewed by the fund board.',
    'A strict attribution baseline shrinks the obligation toward zero; a precautionary one expands it without a limit, changing the transfer''s magnitude by an order of magnitude.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(loss_and_damage_attribution_baseline, empirical, 'How the compensation is sized.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(cbdr_principle__historical_responsibility_reading, 1992, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cbdr_tr_t1992, cbdr_principle__historical_responsibility_reading, theater_ratio, 1992, 0.28).
narrative_ontology:measurement(cbdr_tr_t1997, cbdr_principle__historical_responsibility_reading, theater_ratio, 1997, 0.38).
narrative_ontology:measurement(cbdr_tr_t2001, cbdr_principle__historical_responsibility_reading, theater_ratio, 2001, 0.45).
narrative_ontology:measurement(cbdr_tr_t2009, cbdr_principle__historical_responsibility_reading, theater_ratio, 2009, 0.52).
narrative_ontology:measurement(cbdr_tr_t2015, cbdr_principle__historical_responsibility_reading, theater_ratio, 2015, 0.55).
narrative_ontology:measurement(cbdr_tr_t2021, cbdr_principle__historical_responsibility_reading, theater_ratio, 2021, 0.52).
narrative_ontology:measurement(cbdr_tr_t2025, cbdr_principle__historical_responsibility_reading, theater_ratio, 2025, 0.5).

% Extraction over time
narrative_ontology:measurement(cbdr_be_t1992, cbdr_principle__historical_responsibility_reading, base_extractiveness, 1992, 0.24).
narrative_ontology:measurement(cbdr_be_t1997, cbdr_principle__historical_responsibility_reading, base_extractiveness, 1997, 0.33).
narrative_ontology:measurement(cbdr_be_t2001, cbdr_principle__historical_responsibility_reading, base_extractiveness, 2001, 0.32).
narrative_ontology:measurement(cbdr_be_t2009, cbdr_principle__historical_responsibility_reading, base_extractiveness, 2009, 0.37).
narrative_ontology:measurement(cbdr_be_t2015, cbdr_principle__historical_responsibility_reading, base_extractiveness, 2015, 0.42).
narrative_ontology:measurement(cbdr_be_t2021, cbdr_principle__historical_responsibility_reading, base_extractiveness, 2021, 0.48).
narrative_ontology:measurement(cbdr_be_t2025, cbdr_principle__historical_responsibility_reading, base_extractiveness, 2025, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(cbdr_su_t1992, cbdr_principle__historical_responsibility_reading, suppression_requirement, 1992, 0.22).
narrative_ontology:measurement(cbdr_su_t1997, cbdr_principle__historical_responsibility_reading, suppression_requirement, 1997, 0.28).
narrative_ontology:measurement(cbdr_su_t2001, cbdr_principle__historical_responsibility_reading, suppression_requirement, 2001, 0.26).
narrative_ontology:measurement(cbdr_su_t2009, cbdr_principle__historical_responsibility_reading, suppression_requirement, 2009, 0.29).
narrative_ontology:measurement(cbdr_su_t2015, cbdr_principle__historical_responsibility_reading, suppression_requirement, 2015, 0.33).
narrative_ontology:measurement(cbdr_su_t2021, cbdr_principle__historical_responsibility_reading, suppression_requirement, 2021, 0.36).
narrative_ontology:measurement(cbdr_su_t2025, cbdr_principle__historical_responsibility_reading, suppression_requirement, 2025, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(cbdr_principle__historical_responsibility_reading, resource_allocation).
narrative_ontology:affects_constraint(cbdr_principle__historical_responsibility_reading, cbdr_principle__voluntary_commitment_reading).

% DUAL FORMULATION NOTE:
% Kernel-reading family: this story and cbdr_principle__voluntary_commitment_reading are two readings of the same treaty principle (UNFCCC Article 3.1) rather than two claims about different physical facts. They share a referent and diverge on the allocation criterion and on whether developed-party obligations are binding in form; the edge records that this reading's legitimacy claims bear on the sibling's operating environment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
