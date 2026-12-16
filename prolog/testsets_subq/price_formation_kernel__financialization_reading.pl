% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__financialization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__financialization_reading, []).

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
 *   constraint_id: price_formation_kernel__financialization_reading
 *   human_readable: Credit-Capitalized Housing Price Formation
 *   domain: political_economy/housing_markets
 *
 * SUMMARY:
 *   This constraint is the mortgage-credit price-formation regime as the
 *   financialization reading sees it: the market price of shelter is set at
 *   the margin by how much credit a buyer can raise against appraised
 *   collateral, by expectations of further appreciation that justify more
 *   leverage, and by demand for housing as a leveraged store of value, so
 *   that the price level is only loosely tethered to what the dwelling would
 *   rent for or cost to replace. The reading is one of four over the
 *   price_formation_kernel. Its epsilon referent is the standing arrangement
 *   under contest - the existing mortgage-credit system - not the
 *   de-financialized alternative the reading would prefer. Under this reading
 *   the arrangement coordinates a real problem (funding long-lived,
 *   indivisible shelter out of short-horizon incomes) while simultaneously
 *   transferring future household income and capitalized credit to
 *   intermediaries and incumbent asset holders, which is why it is claimed as
 *   tangled rope rather than as pure snare or pure rope. Suppression here is
 *   structural-economic rather than police coercion: shelter is non-optional,
 *   credit exclusion and foreclosure are the sanctions, and exit from the
 *   housing market is not available to anyone who needs to live somewhere.
 *
 * KEY AGENTS:
 *   - mortgage_credit_intermediaries: primary beneficiary and rule-writer (institutional / arbitrage)
 *   - asset_holding_households: beneficiary (organized / constrained)
 *   - debt_servicing_households: payer (moderate / constrained)
 *   - prospective_first_time_buyers: payer (powerless / constrained)
 *   - renters: payer and excluded voice (powerless / trapped)
 *   - central_banks_and_macroprudential_regulators: agenda setter (institutional / constrained)
 *   - housing_economists_and_analysts: analytical observer (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__financialization_reading, 0.76).
domain_priors:suppression_score(price_formation_kernel__financialization_reading, 0.58).
domain_priors:theater_ratio(price_formation_kernel__financialization_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__financialization_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(price_formation_kernel__financialization_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(price_formation_kernel__financialization_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__financialization_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(price_formation_kernel__financialization_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__financialization_reading, tangled_rope).
narrative_ontology:human_readable(price_formation_kernel__financialization_reading, "Credit-Capitalized Housing Price Formation").
narrative_ontology:topic_domain(price_formation_kernel__financialization_reading, "political_economy/housing_markets").

domain_priors:requires_active_enforcement(price_formation_kernel__financialization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__financialization_reading, '9999b752-17ed-4801-b9c3-bdc048c9935d').
narrative_ontology:cs_kernel_codification('9999b752-17ed-4801-b9c3-bdc048c9935d', implicit).
narrative_ontology:cs_authority_grounding('9999b752-17ed-4801-b9c3-bdc048c9935d', practice).
narrative_ontology:cs_interpretation_layer_present('9999b752-17ed-4801-b9c3-bdc048c9935d').
narrative_ontology:cs_reading_relation('9999b752-17ed-4801-b9c3-bdc048c9935d', price_formation_kernel__naturalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('9999b752-17ed-4801-b9c3-bdc048c9935d', price_formation_kernel__institutional_reading, influences).
narrative_ontology:cs_reading_relation('9999b752-17ed-4801-b9c3-bdc048c9935d', price_formation_kernel__georgist_reading, coexists_with).
narrative_ontology:cs_axiom('9999b752-17ed-4801-b9c3-bdc048c9935d', foundational, credit_creation_determines_asset_price_level).
narrative_ontology:cs_axiom_status(credit_creation_determines_asset_price_level, holdable).
narrative_ontology:cs_axiom_grounding('9999b752-17ed-4801-b9c3-bdc048c9935d', credit_creation_determines_asset_price_level, empirically_contingent).
narrative_ontology:cs_axiom('9999b752-17ed-4801-b9c3-bdc048c9935d', secondary, collateral_appraisal_feedback_endogenizes_expectations).
narrative_ontology:cs_axiom_status(collateral_appraisal_feedback_endogenizes_expectations, holdable).
narrative_ontology:cs_axiom_grounding('9999b752-17ed-4801-b9c3-bdc048c9935d', collateral_appraisal_feedback_endogenizes_expectations, empirically_contingent).
narrative_ontology:cs_reference_frame('9999b752-17ed-4801-b9c3-bdc048c9935d', credit_capitalized_price_formation).
narrative_ontology:cs_drift_state('9999b752-17ed-4801-b9c3-bdc048c9935d', post_2008_macroprudential_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('9999b752-17ed-4801-b9c3-bdc048c9935d', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__financialization_reading, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(price_formation_kernel__financialization_reading, mortgage_credit_intermediaries).
narrative_ontology:constraint_beneficiary(price_formation_kernel__financialization_reading, asset_holding_households).
narrative_ontology:constraint_victim(price_formation_kernel__financialization_reading, debt_servicing_households).
narrative_ontology:constraint_victim(price_formation_kernel__financialization_reading, prospective_first_time_buyers).
narrative_ontology:constraint_victim(price_formation_kernel__financialization_reading, renters).
narrative_ontology:constraint_vindicates(price_formation_kernel__financialization_reading, credit_capitalization_of_asset_prices).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Originate, fund, service, and securitize loans sized against appraised collateral rather than against rent or replacement cost. They earn on volume and spread, so they gain when credit expands and prices rise, while default losses are shared with investors and, in a crisis, with the public balance sheet. They can shift exposure across products and jurisdictions, and their underwriting standards decide who is able to bid.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, mortgage_credit_intermediaries, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(price_formation_kernel__financialization_reading, mortgage_credit_intermediaries, agenda_setter).

% Own existing homes and small rental holdings whose value is set at the margin by what a leveraged buyer can pay. Appreciation arrives without effort, their equity is the collateral that supports further borrowing, and they are politically organized to resist policies that would lower prices. They cannot exit without selling into the same price level.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, asset_holding_households, beneficiary,
    organized, biographical, constrained, national).

% Carry mortgages sized against the appraised price rather than the shelter cost, paying interest and principal out of future income for decades. They bear both payment shock and price collapse; selling means giving up the shelter and paying transaction costs, and default means foreclosure and credit exclusion. Many are also owners, so they experience the same structure as benefit and as burden at once.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, debt_servicing_households, payer,
    moderate, biographical, constrained, national).

% Bid against the existing stock at a price set by how much credit other buyers can raise, paying for a price level whose appreciation they did not receive. Their options are to delay, to over-borrow, to move where credit is scarcer, or to rent, which routes income to owners. They have no seat in setting underwriting standards, rates, or land use.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, prospective_first_time_buyers, payer,
    powerless, biographical, constrained, national).

% Pay rents that track the capitalized value of the same asset without holding the collateral. Their rent is the closest available measure of the shelter service being capitalized, yet they are absent from the price-formation conversation. Exit means competing for scarce units, accepting displacement, or leaving the region.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, renters, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(price_formation_kernel__financialization_reading, renters, excluded).

% Set the price of credit, the terms of leverage, and act as lender of last resort to the mortgage system. Their models treat house prices as a financial-stability variable; they cannot exit a system they backstop, and their mandates commit them to the payment system more than to shelter outcomes. They acknowledge the credit-price link in stability reports without accepting the full decoupling claim.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, central_banks_and_macroprudential_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Model price formation and testify to regulators, courts, and the press. They disagree about what sets prices, and their models decide what counts as a fundamental. They neither collect the credit rents nor carry the debt, but their classifications feed the legitimacy of the arrangement.
narrative_ontology:constraint_stakeholder(price_formation_kernel__financialization_reading, housing_economists_and_analysts, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(price_formation_kernel__financialization_reading, mortgage_credit_intermediaries).
narrative_ontology:fixing_cost_class(price_formation_kernel__financialization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools fragmented savings into long-lived, indivisible shelter investment: maturity transformation from short-horizon deposits and wholesale funding into multi-decade loans, diversification of default risk across borrowers, and standardized title, appraisal, and payment systems that let a household commit future income to present housing. It also channels capital into construction and maintenance.
% TRANSFER_FUNCTION: Moves future household income (interest, origination fees, servicing, securitization spread) to credit intermediaries, and capitalizes credit availability into the resale value of existing assets, transferring purchasing power from non-owners and future buyers to incumbent owners. Renters transfer income to landlords whose asset values ride the same credit-capitalized price level.
% ABSENT_VOICES: Renters and unhoused households are not in the price-formation conversation even though they pay the capitalized rents; future cohorts cannot bid at the table; credit-excluded households (thin files, low incomes) would argue for credit access rather than credit expansion. Their absence is structural: the policy conversation is organized around owners and lenders.
% DISAPPEARANCE_RATIONALE: If leverage-driven price formation and its supporting institutions vanished overnight, nominal house prices would reset toward rent multiples and replacement cost; homeowner equity, construction finance, and the revenue of intermediaries would all reorganize. Many households would gain access while existing owners would face severe equity loss; only the physical shelter service would be unchanged.
% FOUNDING_PROBLEM: Financing long-lived, indivisible shelter for households with shorter income horizons and fragmented savings without requiring cash purchase, and enabling construction to be paid for before occupancy.
% FOUNDING_PROBLEM_CORROBORATION: The intermediaries attest that the problem is still live (access to credit). Central banks' financial-stability reports and independent housing economists attest that the arrangement now allocates primarily toward asset-price appreciation and leverage, which supports the contested reading. No beneficiary-independent source attests that asset-price formation is required to solve the shelter-finance problem.
narrative_ontology:disappearance_verdict(price_formation_kernel__financialization_reading, world_rearranges).
narrative_ontology:founding_problem_status(price_formation_kernel__financialization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__financialization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(price_formation_kernel__financialization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__financialization_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__financialization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(price_formation_kernel__financialization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(price_formation_kernel__financialization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.76 at the end of the interval) because the price level, not the shelter service, is the object that debt service is sized against: a household pays interest on a capitalized credit supply it did not create, and intermediaries earn on volume and spread regardless of rent yield. Suppression is moderate (0.58): the arrangement needs no violence, because non-payment triggers foreclosure, credit exclusion, and displacement, and because no one can opt out of needing shelter. Theater is 0.40: risk screening, appraisal, and price discovery are partly real services and partly the ritual that certifies whatever price the leverage can support; the performative share rises through the boom years and falls back after 2008 without approaching zero. Accessibility collapse (0.55) and resistance (0.45) are authored for a hybrid rather than a natural law: alternatives (public provision, rent regulation, credit controls, cooperative tenure) exist but are heavily disadvantaged, and tenant and housing-justice resistance is real though weakly positioned. The temporal series share one grid (1990-2025) so every metric is authored at every examined point: extraction rises with credit liberalization to a 2008 peak, dips during deleveraging, then reflates; suppression_requirement tracks the enforcement-capacity cycle - light pre-crisis supervision, post-2008 macroprudential build-up, and the 2022 tightening - which is the enforcement history this story actually traces.
 *
 * PERSPECTIVAL GAP:
 *   From the intermediaries' seat this is coordination: they transform short-horizon savings into multi-decade shelter loans, diversify default risk, and operate the payment system, and the spread is the price of that service. From the renters' and first-time buyers' seats it is extraction: they bid against a price level inflated by others' leverage and pay rent that tracks a capitalized value they do not own. From the incumbent owner's seat it is wealth: appreciation arrives without effort, and any policy that lowers prices is experienced as expropriation. From the central bank's seat it is a stability problem whose costs are concentrated in the balance sheets it backstops. The engine computes these divergences from the structural data; this reading does not resolve them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations put mortgage_credit_intermediaries and asset_holding_households at the low-d end: intermediaries collect fees, spread, and servicing on every expansion and enjoy arbitrage-grade mobility across products and jurisdictions; incumbent owners collect capitalized appreciation without running the machinery. The victim declarations put debt_servicing_households, prospective_first_time_buyers, and renters at the high-d end: they pay the capitalized price in interest, bid, or rent, and their exit options are constrained or trapped. Households are genuinely dual-positioned - a leveraged owner is both beneficiary and payer - which is why the same person appears on both sides of the ledger and why household directionality sits nearer the middle than the intermediaries'. Central banks are agenda setters with constrained exit: they set the price of credit and backstop the system, but cannot leave it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - financing shelter across mismatched income horizons - is at least partly solved, while the arrangement persists and grows because intermediaries and incumbent owners are organized around its continuation. Classifying it as tangled rope rather than snare keeps the genuine coordination component visible (maturity transformation, risk pooling, title and appraisal standardization) and prevents the analysis from dismissing the access function; classifying it as tangled rope rather than rope keeps the asymmetric extraction visible (credit rents, capitalized price levels, foreclosure sanctions) and prevents the coordination story from being taken as cover. The omega on household incidence is what would move the classification: if households were net beneficiaries the coordination component dominates; if net payers the extraction component does.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which element of the price-formation kernel does this reading fix, and what would a sibling reading change?',
    'Comparative analysis across the kernel family: naturalist_reading locates price in scarcity and preference; institutional_reading in zoning, lending standards, tax treatment, and platforms; georgist_reading in the separation of land rent from improvement value; financialization_reading in credit creation and collateral feedback. Each reading is authored separately with its own beneficiaries and epsilon.',
    'The naturalist reading would leave no concentrated beneficiary and lower epsilon; the georgist reading would place the beneficiary at landowners and treat the price increment as pure rent capture; the institutional reading would distribute agency across regulators, platforms, and intermediaries. This story''s epsilon is indexed to the financialization reading only and is not averaged across the family.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of price_formation_kernel; the omega records where the readings disagree and what each sibling would change.').

omega_variable(
    credit_share_of_price_variation,
    'How much of house-price variation is attributable to credit supply expansion rather than to income, construction cost, and preference shifts?',
    'Credit-supply instruments (lender deregulation shocks, loan-to-value limit changes, cross-regional credit expansion), rent-price ratio decompositions, and the post-2008 deleveraging natural experiment.',
    'A large credit share supports this reading''s high extractiveness and tangled-rope classification; a small share would shift the constraint toward the naturalist reading and lower extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(credit_share_of_price_variation, empirical, 'Decomposition of price variation into credit supply versus fundamentals.').

omega_variable(
    shelter_value_decoupling,
    'Is the price level decoupled from shelter value (imputed rent, replacement cost), or does credit expansion merely anticipate rent growth?',
    'Long-run rent-price and price-to-replacement-cost series across credit regimes, compared between elastic- and inelastic-supply markets.',
    'If decoupled, the victim set includes renters and future buyers whose costs rise with the capitalized price; if credit anticipates rents, much of the transfer is among owners and the naturalist reading gains force.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(shelter_value_decoupling, empirical, 'Whether price reflects capitalized shelter service or leverage availability.').

omega_variable(
    household_net_incidence,
    'Do households taken together bear net extraction, or do they capture most of the capitalized value as owners?',
    'Cohort distributional accounts: net housing wealth by age and income decile, debt-service flows, and losses in downturns.',
    'If households are net beneficiaries, the household seats move toward the beneficiary end of directionality and the coordination component grows; if net payers, the extraction component dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(household_net_incidence, empirical, 'Net incidence of the credit-capitalized price level across household cohorts.').

omega_variable(
    access_versus_stability_objective,
    'Should the arrangement be judged on credit access, price stability, or shelter affordability?',
    'Normative choice, not empirical resolution; it determines which seats count as victims when the objectives conflict.',
    'Under an access objective the intermediaries'' function is weighted positively; under an affordability objective the capitalized price level is the harm; under a stability objective household debt is the risk.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(access_versus_stability_objective, preference, 'Which objective governs the classification of the arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__financialization_reading, 1990, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t1990, price_formation_kernel__financialization_reading, theater_ratio, 1990, 0.15).
narrative_ontology:measurement(pric_tr_t1997, price_formation_kernel__financialization_reading, theater_ratio, 1997, 0.2).
narrative_ontology:measurement(pric_tr_t2003, price_formation_kernel__financialization_reading, theater_ratio, 2003, 0.28).
narrative_ontology:measurement(pric_tr_t2008, price_formation_kernel__financialization_reading, theater_ratio, 2008, 0.36).
narrative_ontology:measurement(pric_tr_t2012, price_formation_kernel__financialization_reading, theater_ratio, 2012, 0.4).
narrative_ontology:measurement(pric_tr_t2019, price_formation_kernel__financialization_reading, theater_ratio, 2019, 0.43).
narrative_ontology:measurement(pric_tr_t2022, price_formation_kernel__financialization_reading, theater_ratio, 2022, 0.39).
narrative_ontology:measurement(pric_tr_t2025, price_formation_kernel__financialization_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(pric_be_t1990, price_formation_kernel__financialization_reading, base_extractiveness, 1990, 0.5).
narrative_ontology:measurement(pric_be_t1997, price_formation_kernel__financialization_reading, base_extractiveness, 1997, 0.56).
narrative_ontology:measurement(pric_be_t2003, price_formation_kernel__financialization_reading, base_extractiveness, 2003, 0.64).
narrative_ontology:measurement(pric_be_t2008, price_formation_kernel__financialization_reading, base_extractiveness, 2008, 0.71).
narrative_ontology:measurement(pric_be_t2012, price_formation_kernel__financialization_reading, base_extractiveness, 2012, 0.66).
narrative_ontology:measurement(pric_be_t2019, price_formation_kernel__financialization_reading, base_extractiveness, 2019, 0.74).
narrative_ontology:measurement(pric_be_t2022, price_formation_kernel__financialization_reading, base_extractiveness, 2022, 0.78).
narrative_ontology:measurement(pric_be_t2025, price_formation_kernel__financialization_reading, base_extractiveness, 2025, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(pric_su_t1990, price_formation_kernel__financialization_reading, suppression_requirement, 1990, 0.3).
narrative_ontology:measurement(pric_su_t1997, price_formation_kernel__financialization_reading, suppression_requirement, 1997, 0.34).
narrative_ontology:measurement(pric_su_t2003, price_formation_kernel__financialization_reading, suppression_requirement, 2003, 0.3).
narrative_ontology:measurement(pric_su_t2008, price_formation_kernel__financialization_reading, suppression_requirement, 2008, 0.28).
narrative_ontology:measurement(pric_su_t2012, price_formation_kernel__financialization_reading, suppression_requirement, 2012, 0.48).
narrative_ontology:measurement(pric_su_t2019, price_formation_kernel__financialization_reading, suppression_requirement, 2019, 0.5).
narrative_ontology:measurement(pric_su_t2022, price_formation_kernel__financialization_reading, suppression_requirement, 2022, 0.58).
narrative_ontology:measurement(pric_su_t2025, price_formation_kernel__financialization_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(price_formation_kernel__financialization_reading, resource_allocation).
narrative_ontology:affects_constraint(price_formation_kernel__financialization_reading, price_formation_kernel__institutional_reading).
narrative_ontology:affects_constraint(price_formation_kernel__financialization_reading, price_formation_kernel__georgist_reading).
narrative_ontology:affects_constraint(price_formation_kernel__financialization_reading, price_formation_kernel__naturalist_reading).

% DUAL FORMULATION NOTE:
% The price_formation_kernel decomposes into four readings that are separate constraints, not one constraint viewed from four angles: their epsilon values, beneficiary sets, and failure modes differ. This financialization reading capitalizes credit into price; the naturalist reading treats price as scarcity and preference equilibrium; the institutional reading treats it as constructed by rules and platforms; the georgist reading separates land rent from improvement value. Each is authored and linked within the family rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
