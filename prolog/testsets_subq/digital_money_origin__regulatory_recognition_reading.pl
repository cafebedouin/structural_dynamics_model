% ============================================================================
% CONSTRAINT STORY: digital_money_origin__regulatory_recognition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_digital_money_origin__regulatory_recognition_reading, []).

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
 *   constraint_id: digital_money_origin__regulatory_recognition_reading
 *   human_readable: Monetary Recognition Gate for Digital Money
 *   domain: monetary/institutional/technological
 *
 * SUMMARY:
 *   Monetary authorities define money through statistical aggregates and
 *   prudential regulation, and digital instruments become money in the
 *   official sense only when they are incorporated into those definitions.
 *   This constraint is that recognition gate: the licensing, reserve,
 *   reporting, and aggregate-inclusion apparatus through which authorities
 *   decide which digital claims count, who may issue them, and what backing
 *   they require. It coordinates a real problem (a shared unit of account and
 *   settlement safety) and distributes its costs asymmetrically: unregulated
 *   issuers and their users bear enforcement and exclusion, while licensed
 *   incumbents hold the reserves and charters the perimeter requires.
 *
 * KEY AGENTS:
 *   - - monetary_authorities: Primary agenda setter (institutional/constrained) â defines the aggregates and the perimeter; gains supervisory reach, bears statistical and credibility costs
 *   - - international_standard_setters: Secondary agenda setter (institutional/constrained) â harmonizes definitions, AML standards, and capital treatment across jurisdictions
 *   - - incumbent_financial_institutions: Primary beneficiary (powerful/mobile) â holds the reserve accounts and charters that digital issuers must rent
 *   - - licensed_payment_firms: Beneficiary and constrained payer (organized/constrained) â operates inside the perimeter, paying licensing and capital costs
 *   - - unregulated_digital_issuers: Primary target (moderate/constrained) â issues dollar-like claims without a charter, facing de-risking and enforcement
 *   - - crypto_native_communities: Target (powerless/constrained) â bears on-ramp identity checks, freezes, and legal-uncertainty discounts
 *   - - households_and_businesses: Incidental beneficiary and payer (organized/constrained) â gets consumer protection and pays fees
 *   - - unbanked_households: Excluded voice (powerless/trapped) â would use digital money for remittances but is outside the rulemaking conversation
 *   - - monetary_historians: Analytical observer (analytical/analytical) â reconstructs the origin sequence and the criterion dependence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(digital_money_origin__regulatory_recognition_reading, 0.64).
domain_priors:suppression_score(digital_money_origin__regulatory_recognition_reading, 0.72).
domain_priors:theater_ratio(digital_money_origin__regulatory_recognition_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(digital_money_origin__regulatory_recognition_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(digital_money_origin__regulatory_recognition_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(digital_money_origin__regulatory_recognition_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(digital_money_origin__regulatory_recognition_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(digital_money_origin__regulatory_recognition_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(digital_money_origin__regulatory_recognition_reading, tangled_rope).
narrative_ontology:human_readable(digital_money_origin__regulatory_recognition_reading, "Monetary Recognition Gate for Digital Money").
narrative_ontology:topic_domain(digital_money_origin__regulatory_recognition_reading, "monetary/institutional/technological").

domain_priors:requires_active_enforcement(digital_money_origin__regulatory_recognition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(digital_money_origin__regulatory_recognition_reading, 'b7c055ec-31f1-4625-bf99-2a23a98c9cda').
narrative_ontology:cs_kernel_codification('b7c055ec-31f1-4625-bf99-2a23a98c9cda', formalized).
narrative_ontology:cs_authority_grounding('b7c055ec-31f1-4625-bf99-2a23a98c9cda', extraction).
narrative_ontology:cs_interpretation_layer_present('b7c055ec-31f1-4625-bf99-2a23a98c9cda').
narrative_ontology:cs_reading_relation('b7c055ec-31f1-4625-bf99-2a23a98c9cda', digital_money_origin__became_thinkable_reading, influences).
narrative_ontology:cs_reading_relation('b7c055ec-31f1-4625-bf99-2a23a98c9cda', digital_money_origin__first_held_reading, coexists_with).
narrative_ontology:cs_axiom('b7c055ec-31f1-4625-bf99-2a23a98c9cda', foundational, monetary_status_requires_official_recognition).
narrative_ontology:cs_axiom_status(monetary_status_requires_official_recognition, holdable).
narrative_ontology:cs_axiom_grounding('b7c055ec-31f1-4625-bf99-2a23a98c9cda', monetary_status_requires_official_recognition, conventional).
narrative_ontology:cs_axiom('b7c055ec-31f1-4625-bf99-2a23a98c9cda', secondary, statistical_aggregate_inclusion_constitutes_moneyness).
narrative_ontology:cs_axiom_status(statistical_aggregate_inclusion_constitutes_moneyness, holdable).
narrative_ontology:cs_axiom_grounding('b7c055ec-31f1-4625-bf99-2a23a98c9cda', statistical_aggregate_inclusion_constitutes_moneyness, conventional).
narrative_ontology:cs_reference_frame('b7c055ec-31f1-4625-bf99-2a23a98c9cda', monetary_authority_recognition_framework).
narrative_ontology:cs_drift_state('b7c055ec-31f1-4625-bf99-2a23a98c9cda', post_stablecoin_scale, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b7c055ec-31f1-4625-bf99-2a23a98c9cda', '').
narrative_ontology:cs_kernel_id(digital_money_origin__regulatory_recognition_reading, digital_money_origin).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(digital_money_origin__regulatory_recognition_reading, incumbent_financial_institutions).
narrative_ontology:constraint_beneficiary(digital_money_origin__regulatory_recognition_reading, licensed_payment_firms).
narrative_ontology:constraint_victim(digital_money_origin__regulatory_recognition_reading, unregulated_digital_issuers).
narrative_ontology:constraint_victim(digital_money_origin__regulatory_recognition_reading, crypto_native_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(digital_money_origin__regulatory_recognition_reading, households_and_businesses).
narrative_ontology:constraint_victim(digital_money_origin__regulatory_recognition_reading, licensed_payment_firms).
narrative_ontology:constraint_victim(digital_money_origin__regulatory_recognition_reading, households_and_businesses).
narrative_ontology:constraint_vindicates(digital_money_origin__regulatory_recognition_reading, monetary_sovereignty_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Central banks and statistical agencies decide which instruments count as money in the aggregates they publish and which issuers need charters, reserves, or reporting. They gain supervisory reach and a stable unit of account, and they bear the cost of maintaining statistics, payment oversight, and credibility when private instruments circulate outside their definitions. They cannot exit the framework; administering it is their mandate.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, monetary_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Bodies such as the IMF, BIS, FATF, and the Basel Committee publish the cross-border definitions, anti-money-laundering standards, and capital treatments that national authorities adopt. They gain influence over how digital money is classified worldwide and bear coordination costs when jurisdictions diverge. They cannot exit the standards process; their authority depends on continued adoption.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, international_standard_setters, agenda_setter,
    institutional, generational, constrained, global).

% Banks, card networks, and custodians hold the reserve accounts, settlement access, and charters that digital-money issuers must rent. The perimeter protects their deposit franchise and gives them custody and reserve income; they bear compliance costs but can shift activity across products and jurisdictions. They sit inside the perimeter by construction and would lose most from its removal.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, incumbent_financial_institutions, beneficiary,
    powerful, biographical, mobile, global).

% Fintechs, e-money institutions, and licensed stablecoin issuers operate inside the perimeter. They gain legal certainty and access to banking partners, and they pay licensing, capital, and reporting costs that smaller entrants cannot absorb. Leaving the perimeter means losing the rails they depend on, so their exit is constrained even though they are on the benefiting side.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, licensed_payment_firms, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(digital_money_origin__regulatory_recognition_reading, licensed_payment_firms, payer).

% Non-bank issuers and decentralized protocols issue dollar-like claims without a charter. They face de-risking, limits on banking access, and enforcement, while their reserve income and user base are contested by licensed competitors. They can relocate or pursue licenses, but cannot reach mainstream users without the perimeter's rails.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, unregulated_digital_issuers, payer,
    moderate, biographical, constrained, global).

% Holders and developers who use unlicensed digital assets as savings, payments, or identity. They bear on-ramp identity checks, asset freezes, and the discount that comes from legal uncertainty; they gain privacy and permissionless access. Exit into the regulated system exists but requires giving up the properties they hold the assets for.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, crypto_native_communities, payer,
    powerless, biographical, constrained, global).

% Ordinary users get faster, cheaper payments and consumer protections when issuers are licensed, and they pay fees and face friction when they transact outside the perimeter. They seldom choose the perimeter's shape and bear the costs of both its gaps and its enforcement.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, households_and_businesses, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(digital_money_origin__regulatory_recognition_reading, households_and_businesses, payer).

% People without bank accounts, often migrants or residents of underbanked regions, who would use digital money for remittances and savings but sit outside the rulemaking conversation. They are served unevenly: licensing raises trust while identity requirements exclude them, and unlicensed instruments serve them at higher risk.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, unbanked_households, excluded,
    powerless, biographical, trapped, national).

% Researchers who date the origin of digital money by different criteria and reconstruct the sequence of recognition, holding, and conceivability. They neither collect nor pay; their seat sees the whole structure and the dependence of each origin claim on its criterion.
narrative_ontology:constraint_stakeholder(digital_money_origin__regulatory_recognition_reading, monetary_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(digital_money_origin__regulatory_recognition_reading, incumbent_financial_institutions).
narrative_ontology:fixing_cost_class(digital_money_origin__regulatory_recognition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one authoritative definition of money so that payments settle, aggregates measure the same object, prudential rules apply uniformly, and issuers cannot create competing units without reserve backing. Without a shared recognition standard, digital claims fragment and the unit of account loses its referent.
% TRANSFER_FUNCTION: Moves reserve income, licensing rents, and supervisory control from unregulated issuers and their users toward licensed incumbents and the authorities: backing must be held at regulated institutions, charters are required to reach users, and enforcement costs fall on issuers outside the perimeter.
% ABSENT_VOICES: Unbanked households and offshore holders would object that the perimeter raises trust for those already banked while excluding them; they are not in the standards or rulemaking conversation. Crypto-native communities are present as payers but not as decision-makers.
% DISAPPEARANCE_RATIONALE: If the recognition apparatus vanished overnight, licensed issuers would lose their legal basis, reserve backing and settlement would revert to private arrangements, the aggregates would misstate money, and the incumbent deposit franchise would erode; the payment landscape would reorganize around private or foreign recognition within months.
% FOUNDING_PROBLEM: Monetary aggregates and payment law were built for physical currency and bank deposits. As digital instruments grew, authorities needed a definitional and supervisory framework to keep the aggregates measuring money, prevent unlicensed issuance, and preserve the unit of account.
% FOUNDING_PROBLEM_CORROBORATION: Academic monetary economists and payment-law scholars outside the benefiting parties attest that the definitional problem is live, and unregulated issuers attest that it is being answered in favor of incumbents. The authorities' own attestation comes from the agenda-setter seat rather than the beneficiary set; the corroboration that matters is independent research documenting the gap between aggregate definitions and actual digital-money circulation.
narrative_ontology:disappearance_verdict(digital_money_origin__regulatory_recognition_reading, world_rearranges).
narrative_ontology:founding_problem_status(digital_money_origin__regulatory_recognition_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(digital_money_origin__regulatory_recognition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(digital_money_origin__regulatory_recognition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(digital_money_origin__regulatory_recognition_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(digital_money_origin__regulatory_recognition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(digital_money_origin__regulatory_recognition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(digital_money_origin__regulatory_recognition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is authored as tangled rope: the recognition apparatus performs a real monetary function (a unit of account, consistent aggregates, settlement safety) while distributing its costs asymmetrically. Extractiveness is 0.64 at the end of the interval because compliance, reserve, capital, and reporting costs are substantial and because reserve backing must sit with licensed institutions, but they are not pure rent: the coordination function survives the rent critique. Suppression is higher (0.72) because the binding force is access to banking rails and enforcement rather than participant preference. Theater is 0.36: supervisory statements, innovation pilots, and consultative papers coexist with perimeter hardening, so a substantial share of activity defends the boundary rather than the function. Accessibility collapse is 0.55 because offshore issuance and self-custody remain available, and resistance is 0.45 because crypto-native communities and some fintechs actively contest the perimeter. The measurement series share one grid (0, 10, 20, 30, 40, 50) so each metric is authored at every examined point; the trajectory records the extension of anti-money-laundering rules and the licensing wave. Fixing cost is prohibitive: removing the perimeter would sacrifice the aggregates and consumer protection the same apparatus supplies, which is why the payers' resistance has not produced removal.
 *
 * PERSPECTIVAL GAP:
 *   At the incumbent seat the same structure reads as a public standard that protects deposits and enables custody; at the unregulated issuer seat it reads as an enforced exclusion with a compliance price and no reciprocal service; at the authority seat it reads as a mandate with a supervisory burden. The engine computes per-seat classifications from power and exit, so these are not three descriptions of one seat's perception but three seats with different structural positions.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations (incumbent financial institutions, licensed payment firms) pull d toward 0 for those seats: the perimeter subsidizes their franchise. The victim declarations (unregulated digital issuers, crypto-native communities) pull d toward 1: they bear the costs and their exits are constrained. Households sit near symmetric: real protection, real fees. Unbanked households are the excluded seat: inside the enforced perimeter's reach but outside its benefits and its conversation.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (defining and supervising money in digital form) is still live, so this is not a resolved mandate. But the statistical rationale and the barrier function have drifted apart: the aggregates could in principle be computed without the licensing perimeter, and the perimeter could be enforced without the aggregates. The theater ratio of 0.36 measures the part of the apparatus that maintains the boundary rather than the function. If the statistical function were removed, the constraint would compute as a snare at the payer seats; the tangled-rope claim rests on that function being real.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    origin_criterion_underdetermination,
    'Which event constitutes the origin of digital money: technical conceivability, first practical holding, or formal recognition by monetary authorities?',
    'Compare the constraints generated by each criterion against a shared historical record and test which yields a stable extractiveness value when the observable changes; a criterion that shifts epsilon under re-measurement describes a different constraint, not a better date.',
    'The choice moves the origin date by decades and changes the party structure: recognition implies incumbents and unregulated issuers as beneficiaries and payers, while earlier criteria imply thinner constraints with fewer organized parties.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(origin_criterion_underdetermination, conceptual, 'This constraint is the regulatory_recognition_reading of the digital_money_origin kernel; the origin criterion is where the readings disagree.').

omega_variable(
    recognition_constitutive_or_ratificatory,
    'Does official recognition constitute digital money, or merely ratify a monetary practice that already existed at scale?',
    'Measure circulation and store-of-value use of digital instruments before and after their inclusion in official aggregates and licensing regimes; stablecoin balances held outside the main aggregates are the test case.',
    'If recognition is ratificatory, this reading''s origin date is a lagging indicator and its extractiveness measures late regulation of an existing practice rather than the constitution of money; if constitutive, the perimeter is the phenomenon itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recognition_constitutive_or_ratificatory, empirical, 'Whether recognition creates digital money or only certifies it.').

omega_variable(
    statistical_inclusion_measurement,
    'Is inclusion in official aggregates a substantive measurement of digital money or a nominal label applied inconsistently across jurisdictions?',
    'Cross-jurisdiction comparison of aggregate definitions and memo items, with reconciliation of the same instrument''s reported moneyness in each jurisdiction.',
    'If inclusion is nominal and inconsistent, the coordination function is supervisory rather than statistical and the theater ratio is higher than authored; if substantive, the aggregate boundary is a real public good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(statistical_inclusion_measurement, empirical, 'Whether the statistical aggregate boundary measures or merely labels digital money.').

omega_variable(
    reserve_requirement_safety_or_rent,
    'Are reserve and licensing requirements necessary for payment safety and consumer protection, or do they preserve incumbent deposit franchises?',
    'Compare consumer and stability outcomes in jurisdictions that permit fully reserved non-bank issuance against bank-only issuance, controlling for reserve quality and disclosure.',
    'If rent preservation dominates, the constraint computes as a snare at the payer seats and the claimed tangled rope is a false coordination story; if safety dominates, the extraction is the price of a genuine monetary standard.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reserve_requirement_safety_or_rent, empirical, 'Whether the reserve and licensing perimeter is safety or incumbent protection.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(digital_money_origin__regulatory_recognition_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(digi_tr_t0, digital_money_origin__regulatory_recognition_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(digi_tr_t10, digital_money_origin__regulatory_recognition_reading, theater_ratio, 10, 0.12).
narrative_ontology:measurement(digi_tr_t20, digital_money_origin__regulatory_recognition_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(digi_tr_t30, digital_money_origin__regulatory_recognition_reading, theater_ratio, 30, 0.26).
narrative_ontology:measurement(digi_tr_t40, digital_money_origin__regulatory_recognition_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(digi_tr_t50, digital_money_origin__regulatory_recognition_reading, theater_ratio, 50, 0.36).

% Extraction over time
narrative_ontology:measurement(digi_be_t0, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(digi_be_t10, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(digi_be_t20, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 20, 0.44).
narrative_ontology:measurement(digi_be_t30, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 30, 0.54).
narrative_ontology:measurement(digi_be_t40, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(digi_be_t50, digital_money_origin__regulatory_recognition_reading, base_extractiveness, 50, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(digi_su_t0, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(digi_su_t10, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(digi_su_t20, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(digi_su_t30, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 30, 0.6).
narrative_ontology:measurement(digi_su_t40, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(digi_su_t50, digital_money_origin__regulatory_recognition_reading, suppression_requirement, 50, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(digital_money_origin__regulatory_recognition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(digital_money_origin__regulatory_recognition_reading, digital_money_origin__became_thinkable_reading).
narrative_ontology:affects_constraint(digital_money_origin__regulatory_recognition_reading, digital_money_origin__first_held_reading).

% DUAL FORMULATION NOTE:
% The digital_money_origin kernel decomposes into three readings that date the origin by different criteria: conceivability, first holding, and regulatory recognition. This reading is the latest and the most extractive because its constraint is the legal and statistical perimeter itself; the earlier readings describe thinner arrangements with fewer parties. The stories are linked as a family rather than merged, since each criterion yields a different epsilon and a different beneficiary/victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
