% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__institutional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__institutional_reading, []).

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
 *   constraint_id: price_formation_kernel__institutional_reading
 *   human_readable: Institutional Construction of Housing Price Formation
 *   domain: political_economy/housing_markets
 *
 * SUMMARY:
 *   In this reading, housing prices are the output of an institutional
 *   assembly rather than a natural equilibrium: the supply envelope is drawn
 *   by zoning and land-use administration, demand for the stock is rationed
 *   by underwriting standards and securitization rules, the after-tax return
 *   to holding is set by the tax code, and the matching and information layer
 *   is operated by listing platforms, appraisers, and brokerage
 *   intermediaries. The reading does not deny scarcity or credit; it claims
 *   that the scarcity is administratively produced and the credit
 *   administratively channeled. The constraint is the arrangement that
 *   produces this price, and it is materially extractive: renters and
 *   first-time buyers pay for a stock whose appreciation they do not own,
 *   while incumbents, lenders, and intermediaries collect the capitalized
 *   difference. It persists because it also does genuine coordination work
 *   (nuisance separation, collateral standardization, title certainty) and
 *   because it is enforced through permitting, licensing, and lending rules
 *   rather than persuasion.
 *
 * KEY AGENTS:
 *   - incumbent_homeowners: primary beneficiary (organized/biographical) â wealth is the capitalization of restricted supply and favorable credit and tax treatment
 *   - mortgage_lenders: beneficiary (institutional/biographical) â earn spreads on volume secured by appreciating collateral
 *   - real_estate_intermediaries: beneficiary (organized/biographical) â fees scale with price level and turnover
 *   - renters: primary target (powerless/constrained) â pay the excluded-ownership premium with no claim on appreciation
 *   - first_time_buyers: target (moderate/constrained) â bid into the price envelope credit standards permit
 *   - local_zoning_authorities: agenda setter (institutional/constrained) â set the supply envelope
 *   - prudential_regulators: agenda setter (institutional/constrained) â set who may borrow and on what terms
 *   - tax_policy_authorities: agenda setter (institutional/constrained) â set the after-tax return to holding
 *   - housing_advocacy_coalitions: excluded (moderate/constrained) â would argue for supply and tenure alternatives without standing
 *   - housing_economists: analytical observer (analytical/analytical) â decompose price into restriction, credit, tax, and demand components
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__institutional_reading, 0.62).
domain_priors:suppression_score(price_formation_kernel__institutional_reading, 0.55).
domain_priors:theater_ratio(price_formation_kernel__institutional_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__institutional_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(price_formation_kernel__institutional_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(price_formation_kernel__institutional_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__institutional_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(price_formation_kernel__institutional_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__institutional_reading, tangled_rope).
narrative_ontology:human_readable(price_formation_kernel__institutional_reading, "Institutional Construction of Housing Price Formation").
narrative_ontology:topic_domain(price_formation_kernel__institutional_reading, "political_economy/housing_markets").

domain_priors:requires_active_enforcement(price_formation_kernel__institutional_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__institutional_reading, '3a57e376-faaa-4ee0-97c4-93585f47b2e9').
narrative_ontology:cs_kernel_codification('3a57e376-faaa-4ee0-97c4-93585f47b2e9', distributed).
narrative_ontology:cs_authority_grounding('3a57e376-faaa-4ee0-97c4-93585f47b2e9', distributed).
narrative_ontology:cs_reading_relation('3a57e376-faaa-4ee0-97c4-93585f47b2e9', price_formation_kernel__naturalist_reading, influences).
narrative_ontology:cs_reading_relation('3a57e376-faaa-4ee0-97c4-93585f47b2e9', price_formation_kernel__georgist_reading, coexists_with).
narrative_ontology:cs_reading_relation('3a57e376-faaa-4ee0-97c4-93585f47b2e9', price_formation_kernel__financialization_reading, influences).
narrative_ontology:cs_axiom('3a57e376-faaa-4ee0-97c4-93585f47b2e9', foundational, price_is_constituted_by_enforceable_institutional_rules).
narrative_ontology:cs_axiom_status(price_is_constituted_by_enforceable_institutional_rules, holdable).
narrative_ontology:cs_axiom_grounding('3a57e376-faaa-4ee0-97c4-93585f47b2e9', price_is_constituted_by_enforceable_institutional_rules, empirically_contingent).
narrative_ontology:cs_axiom('3a57e376-faaa-4ee0-97c4-93585f47b2e9', secondary, capitalized_regulatory_gain_accrues_to_incumbent_holders).
narrative_ontology:cs_axiom_status(capitalized_regulatory_gain_accrues_to_incumbent_holders, holdable).
narrative_ontology:cs_axiom_grounding('3a57e376-faaa-4ee0-97c4-93585f47b2e9', capitalized_regulatory_gain_accrues_to_incumbent_holders, empirically_contingent).
narrative_ontology:cs_reference_frame('3a57e376-faaa-4ee0-97c4-93585f47b2e9', institutionally_constituted_price_formation).
narrative_ontology:cs_drift_state('3a57e376-faaa-4ee0-97c4-93585f47b2e9', contemporary_financialized_housing_market, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3a57e376-faaa-4ee0-97c4-93585f47b2e9', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__institutional_reading, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(price_formation_kernel__institutional_reading, incumbent_homeowners).
narrative_ontology:constraint_beneficiary(price_formation_kernel__institutional_reading, mortgage_lenders).
narrative_ontology:constraint_beneficiary(price_formation_kernel__institutional_reading, real_estate_intermediaries).
narrative_ontology:constraint_victim(price_formation_kernel__institutional_reading, renters).
narrative_ontology:constraint_victim(price_formation_kernel__institutional_reading, first_time_buyers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the use-map that decides how much land may hold housing, of what type, and where. They answer to the residents who attend hearings and can be preempted or sued by higher levels of government. Every price downstream is set against the supply envelope they draw.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, local_zoning_authorities, agenda_setter,
    institutional, generational, constrained, local).

% Set capital requirements, underwriting rules, and the terms on which loans may be originated and securitized. Their mandate is safety and soundness plus broad credit access; the standards they write determine who may enter the market as a borrower and how much credit can bid for the stock.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, prudential_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Legislatures and tax administrators set how owner-occupied housing, mortgage interest, capital gains, and rental income are treated. Preferences in the code raise the after-tax return to holding, and the incidence of the property tax decides who carries the cost of local services.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, tax_policy_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Hold the existing stock and see its value supported by restricted supply, favorable tax treatment, and credit access. They vote, attend hearings, and often oppose new construction nearby. Their wealth is the capitalization of the arrangement; selling realizes the gain.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, incumbent_homeowners, beneficiary,
    organized, generational, mobile, national).

% Originate, fund, and service loans secured by housing collateral. They earn on volume and on the spread between funding cost and lending rate, and their balance sheets are protected by underwriting standards that ration who can borrow. Capital can move to other asset classes, but the mortgage book is central to their earnings.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, mortgage_lenders, beneficiary,
    institutional, biographical, mobile, national).

% Brokerages, listing platforms, appraisers, and title services earn fees proportional to transaction volume and price level. They control the information and access through which buyers reach inventory; both higher prices and restricted turnover feed their revenue.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, real_estate_intermediaries, beneficiary,
    organized, biographical, mobile, national).

% Pay rent that tracks the price of the stock they are excluded from owning. They have little standing in zoning hearings and bear the cost of restricted supply most directly, with no claim on the appreciation. Moving is possible but typically to another constrained market.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, renters, payer,
    powerless, biographical, constrained, local).

% Enter the market at prices set by the supply envelope and by what credit standards let peers bid. They carry large loans, compete against investors, and often need family transfers to clear a down payment. Their choice is to pay, to keep renting, or to leave the metro.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, first_time_buyers, payer,
    moderate, biographical, constrained, national).

% Tenant unions and pro-housing groups would argue for supply and tenure alternatives but rarely hold a seat at the zoning board or the lending rulemaking table. Their proposals are treated as one comment among many while owners' objections are treated as standing.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, housing_advocacy_coalitions, excluded,
    moderate, biographical, constrained, regional).

% Estimate how much of the price level is attributable to supply restriction, credit conditions, tax treatment, and agglomeration demand. Their decompositions are cited by every other seat; the disagreement is over shares, not over whether institutions matter.
narrative_ontology:constraint_stakeholder(price_formation_kernel__institutional_reading, housing_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(price_formation_kernel__institutional_reading, incumbent_homeowners).
narrative_ontology:fixing_cost_class(price_formation_kernel__institutional_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates land use, service capacity, collateral standardization, and title certainty across fragmented jurisdictions: it separates incompatible uses, makes a durable asset financeable and insurable, and gives lenders a common basis for valuing security.
% TRANSFER_FUNCTION: Moves capitalized value from those who need shelter (renters, first-time buyers) to those who already hold the asset and those who intermediate it (owners, lenders, brokerages and platforms), through restricted supply, tax preferences, and credit rationing.
% ABSENT_VOICES: Unsheltered households, would-be residents of excluded neighborhoods, and non-market housing providers are structurally absent from zoning hearings and lending rulemaking; they would argue for supply and tenure alternatives, but the venues are dominated by incumbent owners and supervised institutions.
% DISAPPEARANCE_RATIONALE: If zoning, lending standards, tax treatment, and platform intermediation vanished overnight, prices would reprice sharply in restricted metros, mortgage credit would seize for lack of prudential standards, and title transfer would lose its trusted record. The arrangement is load-bearing even for those who dispute its distribution.
% FOUNDING_PROBLEM: Rapid urban growth needed noxious uses separated from housing, a stable collateral standard so long-lived assets could be financed, and a trusted record of ownership after repeated credit collapses.
% FOUNDING_PROBLEM_CORROBORATION: Municipal planners and fire and health officials attest that nuisance and safety functions remain live; housing economists, tenant advocates, and fair-housing enforcement records attest that the exclusionary and price-maintenance functions have outlived the founding problem. The beneficiaries attest only the first. No single seat attests both.
narrative_ontology:disappearance_verdict(price_formation_kernel__institutional_reading, world_rearranges).
narrative_ontology:founding_problem_status(price_formation_kernel__institutional_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__institutional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(price_formation_kernel__institutional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__institutional_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__institutional_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(price_formation_kernel__institutional_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(price_formation_kernel__institutional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: a substantial share of the price is a capitalized administrative scarcity, but not all of it, since agglomeration productivity and construction cost are real. Suppression is 0.55: the arrangement is enforced through permitting, licensing, and underwriting rather than direct coercion, and alternatives (other tenure forms, other jurisdictions) remain partly accessible, which is why accessibility_collapse is 0.6 rather than higher. Resistance is 0.5: tenant and pro-housing coalitions contest it, and some jurisdictions have upzoned. Theater is 0.45: the stated functions (fire safety, infrastructure capacity, prudential soundness) are partly real and partly serve to justify exclusion and price maintenance. The claimed type is tangled_rope because the coordination and the extraction run through the same machinery; the metrics are authored independently of that claim. The interval is a normalized historical span: T=0 is the institutionalization era, T=100 the present, and all three metrics are sampled on one shared grid.
 *
 * PERSPECTIVAL GAP:
 *   From the owner's seat the arrangement looks like prudent stewardship of a neighborhood and of household wealth; from the renter's seat it looks like an administered exclusion with a rent attached; from the lender's seat it looks like a well-collateralized market with sensible underwriting; from the regulator's seat it looks like a risk-management regime that happens to have distributional side effects. The engine computes each seat separately from the authored power, exit, and role data; the claim type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Incumbent homeowners, lenders, and intermediaries sit near the beneficiary end: the constraint subsidizes them through capitalized scarcity, tax preference, and credit access, and their exit (selling, reallocating capital) realizes the gain rather than escaping the constraint. Renters and first-time buyers sit near the target end: they pay the price the arrangement sets and have constrained exit, with renters nearer full target because they hold no appreciation claim and less standing. Zoning authorities, regulators, and tax authorities sit near symmetric or slightly beneficiary-side: they administer the arrangement under political and legal constraint without collecting its rents directly. Advocacy coalitions are excluded rather than targeted, and economists occupy the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading could be mislabeled in two directions. As pure extraction (snare), because the exclusionary and price-maintaining effects are stark and the victims are identifiable. As pure coordination (rope), because title recording, prudential standards, and nuisance separation are genuine public goods that would be missed. Tangled rope holds both: the coordination function is real and the extraction rides through the same enforcement machinery, which is why active enforcement is required to keep the two fused rather than letting upzoning or alternative tenure peel them apart.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the price_formation_kernel; which reading is it, and where is the disagreement located?',
    'Compare against the sibling constraint stories on the same referent (the standing arrangement of urban housing price formation), holding the referent fixed and varying only the causal premise.',
    'If the readings converge on the same extractiveness and beneficiary structure, the kernel is not contested and the family should collapse to one story; if they diverge, the family is the correct representation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Declared reading: institutional_reading of price_formation_kernel.').

omega_variable(
    naturalist_reading_delta,
    'What would the naturalist reading change structurally?',
    'Hold the referent fixed and adopt the premise that price is an equilibrium of objective scarcity and preference: extraction should then attribute to scarcity itself, and the agenda-setter seats should carry no extraction because they coordinate a fact rather than construct one.',
    'Under the naturalist reading extractiveness would be lower and the zoning, lending, and tax seats would move to the beneficiary side of the derivation; the difference between the two values is the extraction attributable to institutional construction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naturalist_reading_delta, conceptual, 'Structural delta if the naturalist reading were adopted.').

omega_variable(
    georgist_reading_delta,
    'What would the georgist reading change structurally?',
    'Decompose sale prices into location rent and improvement value using assessment data and repeat-sales methods, then compare the extraction attributed to each component.',
    'If most of the capitalized gain is location rent, the beneficiary set shifts toward landowners as a class and supports land-value capture remedies; if most is improvement value, the lender and intermediary beneficiaries carry more weight.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(georgist_reading_delta, empirical, 'Structural delta if the georgist reading were adopted.').

omega_variable(
    financialization_reading_delta,
    'What would the financialization reading change structurally?',
    'Test whether price growth is predicted by credit availability and asset-price feedback (mortgage flows, leverage, investor share) independently of the supply envelope, comparing restricted and unrestricted metros across a credit cycle.',
    'If credit expansion dominates, the causal seat shifts from zoning authorities toward prudential regulators and lenders and the extraction becomes more cyclical; if the supply envelope dominates, this reading''s distribution stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(financialization_reading_delta, empirical, 'Structural delta if the financialization reading were adopted.').

omega_variable(
    restriction_vs_agglomeration_share,
    'How much of the price level is attributable to regulatory restriction as opposed to agglomeration productivity?',
    'Cross-metro comparison of prices against wages, construction costs, and regulatory indices, plus natural experiments from upzonings and exogenous demand shocks.',
    'A small restriction share weakens the extraction attribution to zoning authorities and lowers extractiveness for this constraint; a large share strengthens it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restriction_vs_agglomeration_share, empirical, 'Decomposition of price into restriction and productivity components.').

omega_variable(
    incidence_ambiguity,
    'Who ultimately bears the extraction: current renters, first-time buyers, or future owners who pay the price?',
    'Track tenure transitions and rent-to-price ratios over time and compare renter-cohort with owner-cohort outcomes in the same metro.',
    'If the burden is capitalized into future buyers rather than current renters, the victim set shifts generationally and the directionality of first_time_buyers rises toward full target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_ambiguity, empirical, 'Incidence of the extraction across renter, buyer, and future-owner cohorts.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__institutional_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t0, price_formation_kernel__institutional_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(pric_tr_t20, price_formation_kernel__institutional_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(pric_tr_t40, price_formation_kernel__institutional_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(pric_tr_t60, price_formation_kernel__institutional_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(pric_tr_t80, price_formation_kernel__institutional_reading, theater_ratio, 80, 0.42).
narrative_ontology:measurement(pric_tr_t100, price_formation_kernel__institutional_reading, theater_ratio, 100, 0.45).

% Extraction over time
narrative_ontology:measurement(pric_be_t0, price_formation_kernel__institutional_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(pric_be_t20, price_formation_kernel__institutional_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(pric_be_t40, price_formation_kernel__institutional_reading, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(pric_be_t60, price_formation_kernel__institutional_reading, base_extractiveness, 60, 0.56).
narrative_ontology:measurement(pric_be_t80, price_formation_kernel__institutional_reading, base_extractiveness, 80, 0.6).
narrative_ontology:measurement(pric_be_t100, price_formation_kernel__institutional_reading, base_extractiveness, 100, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(pric_su_t0, price_formation_kernel__institutional_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(pric_su_t20, price_formation_kernel__institutional_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(pric_su_t40, price_formation_kernel__institutional_reading, suppression_requirement, 40, 0.49).
narrative_ontology:measurement(pric_su_t60, price_formation_kernel__institutional_reading, suppression_requirement, 60, 0.52).
narrative_ontology:measurement(pric_su_t80, price_formation_kernel__institutional_reading, suppression_requirement, 80, 0.54).
narrative_ontology:measurement(pric_su_t100, price_formation_kernel__institutional_reading, suppression_requirement, 100, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(price_formation_kernel__institutional_reading, resource_allocation).
narrative_ontology:affects_constraint(price_formation_kernel__institutional_reading, price_formation_kernel__naturalist_reading).
narrative_ontology:affects_constraint(price_formation_kernel__institutional_reading, price_formation_kernel__georgist_reading).
narrative_ontology:affects_constraint(price_formation_kernel__institutional_reading, price_formation_kernel__financialization_reading).

% DUAL FORMULATION NOTE:
% Constraint family for price_formation_kernel: four readings of one commitment about what determines housing prices. They share the referent and differ in causal composition; each is written as its own story with its own extractiveness, because the values differ across readings and folding them together would violate epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
