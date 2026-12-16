% ============================================================================
% CONSTRAINT STORY: digital_money_emergence_boundary__infrastructure_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_digital_money_emergence_boundary__infrastructure_reading, []).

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
 *   constraint_id: digital_money_emergence_boundary__infrastructure_reading
 *   human_readable: Digital Money Emergence Boundary (Infrastructure Reading): Interbank Electronic Transfer as the Threshold
 *   domain: monetary_economics/financial_history/technology_governance
 *
 * SUMMARY:
 *   This constraint is the infrastructure reading of the contested
 *   digital-money emergence boundary: digital money is dated from the moment
 *   banks could move value electronically, marked by ATMs (1967), the
 *   automated clearing house (1972), and SWIFT's cross-border messaging
 *   network (1977). On this reading money is already digital once the
 *   interbank rails authenticate and settle transfers, even though consumers
 *   hold only bank liabilities rather than digital instruments. The reading's
 *   structural consequence is a middle boundary: it sits after the conceptual
 *   possibility of digital cash and before direct consumer holdings, and it
 *   turns the blurring of the broad monetary aggregates (the M4/M5 collapse
 *   as electronic deposits spread) into a measurement consequence of a
 *   transition treated as already complete. The seat that captures the gains
 *   is the banking infrastructure layer that controls admission to the rails.
 *   This story is one reading of the digital_money_emergence_boundary kernel;
 *   the conceptualization and consumer-holdings readings are other
 *   constraints, not other views folded into this one.
 *
 * KEY AGENTS:
 *   - banking_infrastructure_providers: primary beneficiary and agenda setter (institutional/arbitrage) - operate and govern the transfer rails, collect fees, control admission
 *   - commercial_banks: beneficiary (institutional/constrained) - issue the electronic deposits that are the digital money, must use the rails
 *   - central_banks: agenda setter and settlement operator (institutional/constrained) - define aggregates, settle interbank balances, supervise
 *   - retail_depositors: primary target (organized/constrained) - hold bank deposits, pay fees, cannot hold digital money directly on this reading
 *   - merchants_and_corporate_payees: target (moderate/constrained) - pay acceptance and interchange costs
 *   - non_bank_payment_providers: excluded target (moderate/trapped) - denied direct settlement membership despite technical capability
 *   - financial_historians: analytical observer (analytical/analytical) - interpret the boundary, not a party to it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(digital_money_emergence_boundary__infrastructure_reading, 0.55).
domain_priors:suppression_score(digital_money_emergence_boundary__infrastructure_reading, 0.45).
domain_priors:theater_ratio(digital_money_emergence_boundary__infrastructure_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__infrastructure_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__infrastructure_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__infrastructure_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(digital_money_emergence_boundary__infrastructure_reading, tangled_rope).
narrative_ontology:human_readable(digital_money_emergence_boundary__infrastructure_reading, "Digital Money Emergence Boundary (Infrastructure Reading): Interbank Electronic Transfer as the Threshold").
narrative_ontology:topic_domain(digital_money_emergence_boundary__infrastructure_reading, "monetary_economics/financial_history/technology_governance").

domain_priors:requires_active_enforcement(digital_money_emergence_boundary__infrastructure_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(digital_money_emergence_boundary__infrastructure_reading, '59c2335c-1b45-4a17-9154-9dd9fb327f9a').
narrative_ontology:cs_kernel_codification('59c2335c-1b45-4a17-9154-9dd9fb327f9a', formalized).
narrative_ontology:cs_authority_grounding('59c2335c-1b45-4a17-9154-9dd9fb327f9a', practice).
narrative_ontology:cs_interpretation_layer_present('59c2335c-1b45-4a17-9154-9dd9fb327f9a').
narrative_ontology:cs_reading_relation('59c2335c-1b45-4a17-9154-9dd9fb327f9a', digital_money_emergence_boundary__conceptualization_reading, coexists_with).
narrative_ontology:cs_reading_relation('59c2335c-1b45-4a17-9154-9dd9fb327f9a', digital_money_emergence_boundary__consumer_holdings_reading, influences).
narrative_ontology:cs_axiom('59c2335c-1b45-4a17-9154-9dd9fb327f9a', foundational, settlement_rails_constitute_digital_money).
narrative_ontology:cs_axiom_status(settlement_rails_constitute_digital_money, holdable).
narrative_ontology:cs_axiom_grounding('59c2335c-1b45-4a17-9154-9dd9fb327f9a', settlement_rails_constitute_digital_money, conventional).
narrative_ontology:cs_axiom('59c2335c-1b45-4a17-9154-9dd9fb327f9a', secondary, consumer_access_is_a_distribution_layer).
narrative_ontology:cs_axiom_status(consumer_access_is_a_distribution_layer, holdable).
narrative_ontology:cs_axiom_grounding('59c2335c-1b45-4a17-9154-9dd9fb327f9a', consumer_access_is_a_distribution_layer, conventional).
narrative_ontology:cs_reference_frame('59c2335c-1b45-4a17-9154-9dd9fb327f9a', interbank_settlement_primacy).
narrative_ontology:cs_drift_state('59c2335c-1b45-4a17-9154-9dd9fb327f9a', contemporary_fintech_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('59c2335c-1b45-4a17-9154-9dd9fb327f9a', '').
narrative_ontology:cs_kernel_id(digital_money_emergence_boundary__infrastructure_reading, digital_money_emergence_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__infrastructure_reading, banking_infrastructure_providers).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__infrastructure_reading, commercial_banks).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__infrastructure_reading, retail_depositors).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__infrastructure_reading, merchants_and_corporate_payees).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__infrastructure_reading, non_bank_payment_providers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__infrastructure_reading, retail_depositors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate and govern the transfer rails: the SWIFT cooperative membership, the ACH operators, and the ATM network owners. They write the message standards, set admission rules and prices, and settle through central-bank accounts. Fee and float income flows to them, and they can change the terms of access without bearing the cost of doing so.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, banking_infrastructure_providers, agenda_setter,
    institutional, generational, arbitrage, global).

% Issue the electronic deposits that count as digital money under this boundary. They gain the deposit franchise and the ability to create money in the act of lending, and they must hold reserve and settlement balances and follow clearing rules to keep the privilege. Leaving the rails is not a real option for a bank; the alternative is to stop being a bank in the payment sense.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, commercial_banks, beneficiary,
    institutional, generational, constrained, national).

% Define the monetary aggregates (including the broad M4/M5 series that blur as electronic deposits spread), operate settlement accounts and in some countries the ACH itself, and supervise the members. They collect seigniorage and gain control over the money supply, but they are bound to the system they measure and cannot abandon it.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, central_banks, agenda_setter,
    institutional, generational, constrained, national).

% Hold bank deposits and reach them through ATMs, branches and later cards. They get convenience and safety relative to cash, and they pay account, transaction and overdraft fees while holding no digital instrument of their own. They can switch banks but not the payments system.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, retail_depositors, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__infrastructure_reading, retail_depositors, beneficiary).

% Accept electronic payments and pay acceptance, interchange and reconciliation costs. They gain faster settlement and lose a share of each transaction; refusing electronic payment increasingly means losing customers.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, merchants_and_corporate_payees, payer,
    moderate, biographical, constrained, national).

% Build digital payment products (e-money issuers, prepaid card programmes, early digital-cash ventures) but are denied direct settlement membership and must rent access from a bank or a network at someone else's price. Their exclusion is what admission rules exist to maintain, and they bear the cost of the boundary without being inside it.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, non_bank_payment_providers, payer,
    moderate, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__infrastructure_reading, non_bank_payment_providers, excluded).

% Reconstruct when digital money emerged from archival records of the payment systems and the e-money experiments. They take no flow from the constraint and bear no direct cost; their interpretations compete over where the boundary belongs.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__infrastructure_reading, financial_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(digital_money_emergence_boundary__infrastructure_reading, banking_infrastructure_providers).
narrative_ontology:fixing_cost_class(digital_money_emergence_boundary__infrastructure_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardized, authenticated interbank messaging plus agreed netting and central-bank settlement: a payment clears without bilateral reconciliation between each pair of banks, and a bank needs one membership rather than thousands of correspondent relationships.
% TRANSFER_FUNCTION: Moves fees, float income and admission rents from depositors, merchants and non-member institutions to the infrastructure operators and member banks, and moves the 'money' label onto electronic bank deposits while withholding it from consumer-held digital instruments.
% ABSENT_VOICES: Non-bank e-money issuers, consumer advocates for direct digital holdings, and cryptography researchers who argued for consumer-held digital cash. They were outside the standards bodies and settlement membership through the interval, holding observer status at best. They would argue the boundary is drawn to keep the rails in charge, and their absence is why the boundary looks uncontroversial.
% DISAPPEARANCE_RATIONALE: If the boundary and the rails it rides on vanished overnight, interbank settlement would fall back to bilateral correspondence, cheques and cash; cross-border payments would become orders of magnitude slower and costlier; the monetary aggregates would have to be rebuilt around physical currency; and the infrastructure and member-bank seats would lose their fee and float base. The world rearranges because many parties' arrangements depend on it.
% FOUNDING_PROBLEM: Interbank value transfer was paper-bound, slow, geographically bounded and prone to reconciliation error; payments needed authenticated messaging and reliable settlement to scale with growing transaction volumes.
% FOUNDING_PROBLEM_CORROBORATION: Central-bank and BIS payment-system studies, from outside the beneficiary set, corroborate that the pre-electronic transfer problem was real and severe. Excluded issuers and consumer advocates corroborate a different status: that moving value was substantially solved by 1977 and what persists serves admission control and fee collection as much as the founding need. The infrastructure providers themselves attest the problem is still live, citing security, fraud and finality. No single source settles it; outside the beneficiary set the weight leans toward 'solved'.
narrative_ontology:disappearance_verdict(digital_money_emergence_boundary__infrastructure_reading, world_rearranges).
narrative_ontology:founding_problem_status(digital_money_emergence_boundary__infrastructure_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(digital_money_emergence_boundary__infrastructure_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(digital_money_emergence_boundary__infrastructure_reading, 'none', 1).
narrative_ontology:epsilon_provenance(digital_money_emergence_boundary__infrastructure_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(digital_money_emergence_boundary__infrastructure_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(digital_money_emergence_boundary__infrastructure_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(digital_money_emergence_boundary__infrastructure_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the rails perform a real coordination function (authenticated interbank messaging, netting, settlement finality) while admission to them is controlled and priced by incumbents, so someone is coordinated and someone pays through the same structure. Extractiveness (0.55) is moderate-high because fees and float are decoupled from marginal processing cost while the service is genuine; suppression (0.45) is moderate because exclusion is real (non-banks cannot settle directly) but partial substitutes (cash, cheques, correspondent accounts, card networks) keep alternatives from fully collapsing (accessibility_collapse 0.55). Resistance (0.40) comes from excluded issuers and from fee-bearing merchants and depositors. Theater_ratio (0.35) is moderate: security, finality and efficiency work is real, but a growing share of standards activity defends membership boundaries rather than improving payments. The temporal series run on one shared grid (1967, 1972, 1977, 1985, 1992, 2000) and all rise: extraction accumulates as the rails entrench, suppression capacity grows with anti-money-laundering, know-your-customer and licensing regimes, and theater grows as justification outlives the founding problem. Fixing cost is prohibitive because replacing the messaging and settlement rails, or re-periodizing official money statistics around a different boundary, costs far more than any single actor could recover. The metrics were authored independently of the claim; if the engine computes a different type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural: from the infrastructure-provider seat the boundary is merely descriptive ('money is what the system moves'), and the rails look like a utility whose costs must be recovered. From the depositor and merchant seats the same boundary is an enclosure: the label 'money' is granted to a bank liability the household cannot hold directly, while the fees for moving it are charged to them. The excluded issuer seat sees the boundary as an admission rule enforced against it. The central-bank seat sees it as a statistical convenience that has become embarrassingly hard to reconcile. The engine computes each seat's classification from power and exit; this story only declares the structure.
 *
 * DIRECTIONALITY LOGIC:
 *   banking_infrastructure_providers sit near the beneficiary end (low d): they set standards, charge for access and collect float, with arbitrage-grade freedom to change the terms. commercial_banks also sit beneficiary-side but less extremely: they gain the deposit franchise the 'money' label enables while being constrained to the rails. retail_depositors, merchants_and_corporate_payees and non_bank_payment_providers sit target-side (high d): they bear fees and exclusion and their exit is bounded by the system's universality. central_banks are near symmetric: they gain control of aggregates and seigniorage while being bound to the system they supervise. The derivation from beneficiary/victim declarations plus exit options is expected to produce this ordering without overrides; if it flattens the institutional seats together, an override splitting the central-bank seat is the recorded remedy (see the central_bank_seat_direction omega).
 *
 * MANDATROPHY ANALYSIS:
 *   The classification separates three stories the bare boundary label conflates. If the messaging function had atrophied while admission fees persisted, the constraint would be a piton (theater-dominant, no concentrated capturer). If the coordination story were cover for pure exclusion, it would be a snare. The authored metrics support tangled_rope: coordination is real and capture is real. The R5 interview is where the mandatrophy question is asked properly: the founding problem is authored 'contested' rather than 'dead', so the dead-plus-world_rearranges zombie rule does not fire and no capture flag is manufactured; the corroboration field names central-bank/BIS payment-system studies and the excluded issuers as sources outside the beneficiary set. If later evidence shows the founding problem dead while the arrangements persist, that flag would fire and the piton/theater path should be re-examined.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'At which layer of the payment stack is the emergence boundary fixed: conceptual possibility, interbank transfer infrastructure, or direct consumer holdings?',
    'Cross-reading comparison on shared borderline cases (electronic Fedwire transfers before ATMs; bank deposits before e-purses; e-purses before internet wallets) and on which layer''s absence makes the other layers inconceivable.',
    'If the boundary is layer-relative, all three readings are correct under different criteria and the kernel has no single answer; if infrastructure dominates, the consumer-holdings reading describes distribution rather than emergence and the M4/M5 blur is a completed transition rather than an open one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (infrastructure_reading) of the digital_money_emergence_boundary kernel; the disagreement is located at the layer at which the boundary is set.').

omega_variable(
    aggregate_collapse_significance,
    'Does the M4/M5 blur after electronic deposits spread reflect a real change in what money is, or a measurement artifact of aggregate definitions?',
    'Reconstruct the aggregates with and without electronic deposits and compare their stability and policy usefulness across the 1970s-1990s.',
    'If an artifact, the boundary''s economic significance is overstated; if real, the infrastructure reading correctly identifies a monetary regime change whose beneficiaries include the statistical authorities as much as the rails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregate_collapse_significance, empirical, 'Whether the M4/M5 collapse evidences a genuine monetary regime shift.').

omega_variable(
    rail_rent_vs_coordination_cost,
    'Do the infrastructure providers'' gains reflect the cost of genuine coordination services (messaging, netting, settlement finality) or rent from controlling admission?',
    'Compare SWIFT and ACH fee revenue with the cost of operating comparable messaging and settlement infrastructure, and examine admission pricing and denial records.',
    'If rent, the access layer is snare-like and the convenient middle boundary is a cover for it; if cost, the arrangement is closer to a rope with modest distributional effects and directionality toward the infrastructure seat should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rail_rent_vs_coordination_cost, empirical, 'Whether rails beneficiaries collect coordination cost or monopoly rent.').

omega_variable(
    central_bank_seat_direction,
    'Is the central bank a beneficiary of the electronic-money boundary (seigniorage, aggregate control) or a neutral settlement provider whose public ACH operation disciplines private operators?',
    'Examine central-bank ACH pricing, the history of aggregate redefinitions, and revenue from reserve and currency issuance across the interval.',
    'If beneficiary, the public settlement layer is itself a capture seat and the institutional power atom''s directionality should be split by an override; if neutral, the institutional seat is symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(central_bank_seat_direction, empirical, 'Whether the public settlement operator is neutral or benefiting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(digital_money_emergence_boundary__infrastructure_reading, 1967, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(digi_tr_t1967, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 1967, 0.15).
narrative_ontology:measurement(digi_tr_t1972, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 1972, 0.2).
narrative_ontology:measurement(digi_tr_t1977, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 1977, 0.24).
narrative_ontology:measurement(digi_tr_t1985, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 1985, 0.28).
narrative_ontology:measurement(digi_tr_t1992, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 1992, 0.32).
narrative_ontology:measurement(digi_tr_t2000, digital_money_emergence_boundary__infrastructure_reading, theater_ratio, 2000, 0.35).

% Extraction over time
narrative_ontology:measurement(digi_be_t1967, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 1967, 0.34).
narrative_ontology:measurement(digi_be_t1972, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 1972, 0.4).
narrative_ontology:measurement(digi_be_t1977, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 1977, 0.44).
narrative_ontology:measurement(digi_be_t1985, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 1985, 0.48).
narrative_ontology:measurement(digi_be_t1992, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 1992, 0.52).
narrative_ontology:measurement(digi_be_t2000, digital_money_emergence_boundary__infrastructure_reading, base_extractiveness, 2000, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(digi_su_t1967, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 1967, 0.22).
narrative_ontology:measurement(digi_su_t1972, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 1972, 0.28).
narrative_ontology:measurement(digi_su_t1977, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 1977, 0.33).
narrative_ontology:measurement(digi_su_t1985, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 1985, 0.38).
narrative_ontology:measurement(digi_su_t1992, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 1992, 0.42).
narrative_ontology:measurement(digi_su_t2000, digital_money_emergence_boundary__infrastructure_reading, suppression_requirement, 2000, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(digital_money_emergence_boundary__infrastructure_reading, global_infrastructure).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__infrastructure_reading, digital_money_emergence_boundary__conceptualization_reading).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__infrastructure_reading, digital_money_emergence_boundary__consumer_holdings_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the digital_money_emergence_boundary kernel is decomposed into three readings. This infrastructure reading is the middle boundary (settlement capability before consumer holdings). It links to the conceptualization reading (earlier boundary; the idea precedes the rails) and the consumer-holdings reading (later boundary; the rails precede direct holding). They are separate constraints because the epsilon referent differs by reading: the same historical arrangement extracts differently depending on where the boundary is drawn.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
