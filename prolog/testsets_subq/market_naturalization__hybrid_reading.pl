% ============================================================================
% CONSTRAINT STORY: market_naturalization__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_naturalization__hybrid_reading, []).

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
 *   constraint_id: market_naturalization__hybrid_reading
 *   human_readable: Dollar-Centered International Settlement and Reserve Arrangement
 *   domain: political_economy/economic_history/institutional_analysis
 *
 * SUMMARY:
 *   This constraint is the hybrid_reading of the market_naturalization
 *   kernel, instantiated on the dollar-centered international settlement and
 *   reserve arrangement. Its dominance is neither purely a lapsed closure nor
 *   purely a defended privilege: gold convertibility, sterling's reserve
 *   role, and fixed parities lapsed with no maintenance at all, while
 *   clearing access, swap lines, Treasury market depth, and sanctions are
 *   actively maintained. The story is authored as a tangled rope - a genuine
 *   coordination function (settlement asset, safe asset, crisis liquidity)
 *   and asymmetric extraction (issuer advantage, adjustment costs on the
 *   periphery, exclusion of sanctioned states) run through the same
 *   structure. Metrics describe the standing arrangement, not the reading's
 *   preferred alternative; the claim and the metrics are authored
 *   independently.
 *
 * KEY AGENTS:
 *   - us_treasury: agenda setter (institutional/arbitrage) - issues the reserve asset and administers sanctions
 *   - federal_reserve: agenda setter (institutional/arbitrage) - supplies liquidity and discretionary swap access
 *   - dollar_financial_intermediaries: beneficiary (organized/mobile) - operate clearing and collect intermediation rents
 *   - foreign_reserve_holders: beneficiary and payer (institutional/constrained) - hold the asset and bear dependence
 *   - peripheral_borrower_states: payer (moderate/constrained) - absorb forced adjustment
 *   - sanctioned_states: payer (moderate/trapped) - are excluded from clearing and lose reserves
 *   - emerging_market_households: payer (powerless/trapped) - bear inflation, crisis, and unemployment
 *   - trade_dependent_exporters: beneficiary and payer (organized/constrained) - settle in dollars and hold reserves as insurance
 *   - rival_currency_issuers: excluded (institutional/constrained) - build alternatives that are not admitted
 *   - imf_multilateral_lender: observer (institutional/analytical) - administers conditionality in dollar terms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_naturalization__hybrid_reading, 0.54).
domain_priors:suppression_score(market_naturalization__hybrid_reading, 0.55).
domain_priors:theater_ratio(market_naturalization__hybrid_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_naturalization__hybrid_reading, extractiveness, 0.54).
narrative_ontology:constraint_metric(market_naturalization__hybrid_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(market_naturalization__hybrid_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_naturalization__hybrid_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(market_naturalization__hybrid_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_naturalization__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(market_naturalization__hybrid_reading, "Dollar-Centered International Settlement and Reserve Arrangement").
narrative_ontology:topic_domain(market_naturalization__hybrid_reading, "political_economy/economic_history/institutional_analysis").

domain_priors:requires_active_enforcement(market_naturalization__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_naturalization__hybrid_reading, '8f1ee81b-4108-4eb5-bb46-41b166b5e000').
narrative_ontology:cs_kernel_codification('8f1ee81b-4108-4eb5-bb46-41b166b5e000', distributed).
narrative_ontology:cs_authority_grounding('8f1ee81b-4108-4eb5-bb46-41b166b5e000', practice).
narrative_ontology:cs_interpretation_layer_present('8f1ee81b-4108-4eb5-bb46-41b166b5e000').
narrative_ontology:cs_reading_relation('8f1ee81b-4108-4eb5-bb46-41b166b5e000', market_naturalization__lapsed_alternative_reading, influences).
narrative_ontology:cs_reading_relation('8f1ee81b-4108-4eb5-bb46-41b166b5e000', market_naturalization__beneficiary_maintained_reading, coexists_with).
narrative_ontology:cs_axiom('8f1ee81b-4108-4eb5-bb46-41b166b5e000', foundational, lapsed_lock_in_and_active_maintenance_coexist).
narrative_ontology:cs_axiom_status(lapsed_lock_in_and_active_maintenance_coexist, holdable).
narrative_ontology:cs_axiom_grounding('8f1ee81b-4108-4eb5-bb46-41b166b5e000', lapsed_lock_in_and_active_maintenance_coexist, empirically_contingent).
narrative_ontology:cs_axiom('8f1ee81b-4108-4eb5-bb46-41b166b5e000', secondary, net_extraction_bounded_by_reserve_service).
narrative_ontology:cs_axiom_status(net_extraction_bounded_by_reserve_service, holdable).
narrative_ontology:cs_axiom_grounding('8f1ee81b-4108-4eb5-bb46-41b166b5e000', net_extraction_bounded_by_reserve_service, empirically_contingent).
narrative_ontology:cs_reference_frame('8f1ee81b-4108-4eb5-bb46-41b166b5e000', hybrid_lapse_maintenance_regime).
narrative_ontology:cs_drift_state('8f1ee81b-4108-4eb5-bb46-41b166b5e000', contemporary_sanctions_intensive_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8f1ee81b-4108-4eb5-bb46-41b166b5e000', '').
narrative_ontology:cs_kernel_id(market_naturalization__hybrid_reading, market_naturalization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_naturalization__hybrid_reading, us_treasury).
narrative_ontology:constraint_beneficiary(market_naturalization__hybrid_reading, dollar_financial_intermediaries).
narrative_ontology:constraint_beneficiary(market_naturalization__hybrid_reading, foreign_reserve_holders).
narrative_ontology:constraint_beneficiary(market_naturalization__hybrid_reading, trade_dependent_exporters).
narrative_ontology:constraint_victim(market_naturalization__hybrid_reading, peripheral_borrower_states).
narrative_ontology:constraint_victim(market_naturalization__hybrid_reading, sanctioned_states).
narrative_ontology:constraint_victim(market_naturalization__hybrid_reading, emerging_market_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(market_naturalization__hybrid_reading, foreign_reserve_holders).
narrative_ontology:constraint_victim(market_naturalization__hybrid_reading, trade_dependent_exporters).
narrative_ontology:constraint_vindicates(market_naturalization__hybrid_reading, triffin_dilemma).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the reserve asset, runs the sanctions apparatus, and sets the terms on which foreign institutions may hold and clear dollars. It collects seigniorage and borrows more cheaply than it otherwise would, and it can change the rules unilaterally. It is not subject to the arrangement so much as it administers it; forgoing the privilege is possible but would cost a large advantage, so its position is best described as arbitrage over the arrangement's terms.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, us_treasury, agenda_setter,
    institutional, generational, arbitrage, global).

% Provides dollar liquidity at home and, through swap lines, to a select set of foreign central banks; sets the policy rate and the terms of dollar funding. It carries the tension between domestic monetary goals and global liquidity supply, and it backstops the system without directly collecting the seigniorage, which is remitted to Treasury. Swap access is discretionary and uneven across countries, so the central bank is part of the maintenance structure, not a neutral bystander.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, federal_reserve, agenda_setter,
    institutional, generational, arbitrage, global).

% Global banks, dealers, clearing houses, and asset managers that intermediate dollar payments, Treasury issuance, and offshore dollar funding. They earn transaction, custody, and funding-spread income from the network's scale, and they operate the clearing infrastructure in practice. They can shift business to other currencies, but their profitability presently depends on the dollar network's depth, so they have both the means and the motive to defend it.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, dollar_financial_intermediaries, beneficiary,
    organized, biographical, mobile, global).

% Foreign central banks and sovereign funds holding dollar reserves and Treasury securities. They receive a liquid, deep, and legally robust asset, and they bear valuation risk, sanctions risk, and policy dependence on the issuer. Their exit is constrained: diversifying in size would move the very prices they hold, and no alternative asset combines depth with convertibility. They collect services and pay dependence, which is why their position is genuinely mixed.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, foreign_reserve_holders, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(market_naturalization__hybrid_reading, foreign_reserve_holders, payer).

% Middle-income and low-income sovereigns that must earn or borrow dollars to service dollar-denominated debt and pay import bills. When the dollar rises or funding stops, they are pushed into adjustment: fiscal contraction, reserve drawdowns, and lending programs with conditionality. They have some voice through quotas and diplomacy but little structural power over the arrangement, and their exit is constrained by the need to import and refinance.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, peripheral_borrower_states, payer,
    moderate, generational, constrained, national).

% States excluded from dollar clearing and often from correspondent banking entirely, with reserves frozen and trading partners exposed to secondary sanctions. They bear trade diversion, higher transaction costs, and currency stress, and they attempt workarounds through third-country banks, gold, barter, and non-dollar payment systems. While sanctions persist their exit is effectively closed, and their exclusion is the most openly coercive component of the arrangement's maintenance.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, sanctioned_states, payer,
    moderate, generational, trapped, national).

% Ordinary households in economies on the dollar's periphery. They do not choose the currency but absorb its cycles: food and fuel prices rise with the dollar, borrowing costs spike, export-sector jobs swing, and crises reach them first. They sit at no table where the arrangement is administered, and they cannot opt out of a currency they are paid in and indebted under.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, emerging_market_households, payer,
    powerless, biographical, trapped, local).

% Exporting firms and their workers in surplus economies that invoice and settle in dollars. They gain a stable unit of account and deep financing markets, and they are exposed to dollar swings, funding costs, and the possibility that their clearing access could be restricted. Their governments often accumulate reserves as insurance, which binds them more tightly to the arrangement they might otherwise wish to escape.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, trade_dependent_exporters, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(market_naturalization__hybrid_reading, trade_dependent_exporters, payer).

% Euro-area and Chinese authorities, among others, that would prefer a multipolar monetary system and have built alternative payment channels. They face the incumbent's market depth, the convertibility limits of their own currencies, and the knowledge that any successful alternative becomes a target of the same clearing-access machinery. Their proposals are discussed in the administering institutions but not adopted, so they have standing without structural admission.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, rival_currency_issuers, excluded,
    institutional, generational, constrained, global).

% Administers surveillance, lending, and conditionality in dollar-denominated resources. It presents itself as technocratic and neutral, but its lending reinforces adjustment conducted in dollar terms, and its quota structure gives the issuer and its allies effective veto. It observes and adjudicates from an analytical distance while remaining part of the enforcement chain.
narrative_ontology:constraint_stakeholder(market_naturalization__hybrid_reading, imf_multilateral_lender, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_naturalization__hybrid_reading, us_treasury).
narrative_ontology:fixing_cost_class(market_naturalization__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one unit of account, a deep safe asset, and a clearing network so that parties who do not trust each other's currencies can settle trade, hold reserves, and borrow across borders; supplies lender-of-last-resort liquidity in crises when private funding freezes.
% TRANSFER_FUNCTION: Moves claims and real resources toward the issuer and its intermediaries: seigniorage and lower sovereign funding costs for the US Treasury, transaction and intermediation rents for dollar banks and dealers, and liquidity services to reserve holders. It moves adjustment costs onto peripheral borrowers, sanctioned states, and households in the form of higher borrowing premia, forced adjustment, asset freezes, and crisis losses. During crises the liquidity transfer partly reverses direction.
% ABSENT_VOICES: Households in peripheral debtor countries and populations under sanctions appear only as adjustment statistics or as targets; rival issuers and alternative clearing initiatives are kept marginal in the institutions that administer the arrangement. They would argue against adjustment asymmetry and for a multipolar settlement system, but the table where reserve and clearing rules are made seats the issuer, its banks, and the lending institutions, not them.
% DISAPPEARANCE_RATIONALE: Dollar clearing, reserve demand, and Treasury market depth are load-bearing for cross-border trade, bank funding, and commodity pricing. If they vanished overnight, contracts would have to be re-denominated, trade credit would freeze until another settlement asset emerged, reserve holders would take large losses, and the sanctions apparatus would lose its main lever; the world would reorganize over years around whatever replacement emerged, which is why the arrangement is not a mere convention.
% FOUNDING_PROBLEM: The interwar collapse of sterling-gold convertibility, competitive devaluations, and exchange controls left the post-war economy without a stable settlement unit or a lender of last resort. The arrangement was built to supply a liquid reserve asset, fixed parities, and crisis liquidity under a single issuer while reconstruction was financed.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians outside the beneficiary set (Eichengreen on sterling's interwar collapse, Kindleberger on the 1930s' missing lender of last resort) attest the settlement-liquidity problem, and IMF staff analyses plus central banks in peripheral economies attest the adjustment-cost side. The US Treasury and Federal Reserve attest that the reserve function remains necessary, but they are the benefiting parties and their attestation is not independent.
narrative_ontology:disappearance_verdict(market_naturalization__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_naturalization__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_naturalization__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_naturalization__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_naturalization__hybrid_reading, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_naturalization__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(market_naturalization__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(market_naturalization__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.54): the issuer's financial advantage is documented but contested in size and partly offset by liquidity provision, and it varies strongly by seat, from near-nothing for Treasury to severe for sanctioned states. Suppression (0.55) is driven by the coercive component - clearing exclusion, asset freezes, secondary sanctions - which rose sharply after 2014 and 2022, while the network component remains voluntary. Theater (0.44) is the gap between the narrative that the market chose the dollar and the visible maintenance apparatus. Accessibility collapse (0.60) and resistance (0.50) record that alternatives exist but are constrained, and that de-dollarization advocacy is real but weakly coordinated. The measurement series share one grid (1944, 1960, 1971, 1985, 2000, 2014, 2022, 2024) so every metric is authored at every point; suppression traces a U-shape - high under Bretton Woods capital controls, low in the liberalization era, high again with the sanctions build-up - which is a regime dynamic, not intermittent reinforcement.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. Treasury and the Fed experience a coordination success and a public good; dollar intermediaries experience a profitable market; reserve holders experience a useful asset with policy dependence; peripheral borrowers experience forced adjustment; sanctioned states experience coercion; households experience the costs as inflation and unemployment. The same arrangement is a coordination structure from one seat and a coercive one from another, which is exactly what the tangled-rope classification records.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (Treasury, intermediaries, reserve holders, exporters) sit toward the beneficiary end: they collect financing advantage, rents, liquidity, or settlement stability, and the strongest among them have mobile or arbitrage exit. Victims (peripheral borrowers, sanctioned states, households) sit toward the target end: they bear adjustment, exclusion, and crisis costs with constrained or trapped exit. Reserve holders and exporters are genuinely mixed - listed as beneficiaries because they collect services, but their constrained exit keeps them from the full-beneficiary end. The IMF is analytical; rival issuers are constrained competitors rather than targets.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents both mislabels. Reading the arrangement as pure rope would ignore the exclusion of sanctioned states and adjustment asymmetry; reading it as pure snare would ignore that most participants use it voluntarily and that crisis liquidity is genuinely supplied. The hybrid tangled-rope classification keeps both facts. If maintenance decays and the sanctions apparatus erodes while use persists, theater rises and the arrangement drifts toward piton. If extraction concentrates further on the excluded and the periphery while beneficiary seats defend it, it moves toward snare. The omega variables name which measurement would decide.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of the market_naturalization kernel located?',
    'Locate the disagreement on the mix axis: all readings accept that the dominance exists and is used; they differ on how much of its persistence is maintenance-independent lock-in versus defended closure, and on whether maintenance is concentrated in beneficiaries.',
    'Determines whether the family''s constraints classify as rope, tangled rope, snare, or piton; this story''s hybrid classification is only stable if the mix is genuinely intermediate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading identity: hybrid_reading of market_naturalization.').

omega_variable(
    maintenance_mix_quantification,
    'What share of dollar dominance persists through lapsed lock-in (network effects, sunk contracts, habit) versus active maintenance (sanctions, swap lines, market-structure policy)?',
    'Counterfactual study of reserve composition and settlement shares after identified maintenance shocks (2008 swap lines, 2014 and 2022 sanctions, Federal Reserve liquidity programs) plus cross-currency network analysis, compared with sterling''s interwar decline, where maintenance effort was high but erosion continued.',
    'If mostly lapsed lock-in, this reading collapses toward the lapsed_alternative_reading and the classification moves toward rope or piton; if mostly active maintenance, it moves toward the beneficiary_maintained_reading and the peripheral seats approach snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maintenance_mix_quantification, empirical, 'The lapsed-versus-maintained mix ratio, the kernel''s central contested quantity.').

omega_variable(
    exorbitant_privilege_net_size,
    'What is the net transfer to the dollar issuer after subtracting the safe-asset, liquidity, and crisis-insurance services it provides?',
    'Decompose the issuer''s financial advantage into valuation effects, convenience yield on Treasuries, seigniorage, and crisis-period liquidity costs, updating with post-2022 data and with the Fed''s swap-line provision during stress.',
    'A large positive net transfer supports higher extractiveness and a more snare-like seat at the periphery; a near-zero net transfer supports rope. The sign may flip during crises, which matters for time-horizon-dependent seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exorbitant_privilege_net_size, empirical, 'Whether reserve-currency issuance is net extraction or net insurance.').

omega_variable(
    suppression_or_security_motive,
    'Is exclusion from dollar clearing structural suppression of alternatives, or a targeted security response to specific conduct?',
    'Compare sanctions scope across targets and over time, examine whether secondary sanctions reach third parties with no security claim, and observe whether alternative payment channels are permitted when the target is otherwise compliant.',
    'If structural, suppression is higher and the arrangement sits nearer snare; if targeted, the coercion component is lower and the maintenance share is smaller.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_or_security_motive, empirical, 'Motive behind the coercive component of maintenance.').

omega_variable(
    lapsed_alternative_reading_delta,
    'What would change if the lapsed_alternative_reading were correct: that market dominance is a lapsed closure requiring no active maintenance?',
    'Measure the maintenance budget actually expended (legal, diplomatic, financial, military) to keep alternatives closed; if it is small relative to the size of the rents, the lapsed reading is correct.',
    'claimed_type would shift from tangled_rope toward rope or piton; suppression would fall toward the network-effect level; incumbent beneficiaries would be incidental rather than defended; extractiveness would be lower at peripheral seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(lapsed_alternative_reading_delta, conceptual, 'Sibling-reading delta: pure lapsed closure.').

omega_variable(
    beneficiary_maintained_reading_delta,
    'What would change if the beneficiary_maintained_reading were correct: that market dominance is actively defended by incumbent capital holders?',
    'Trace whether incumbent holders act to defend the arrangement against feasible alternatives (sanctions campaigns, capital and collateral rules, clearing-access decisions, lobbying), and whether maintenance effort responds to the emergence of alternatives rather than to security events.',
    'extractiveness and suppression would both be higher; peripheral and sanctioned seats would classify closer to snare; the coordination story would be downgraded to cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_maintained_reading_delta, conceptual, 'Sibling-reading delta: pure beneficiary maintenance.').

omega_variable(
    alternative_reserve_asset_feasibility,
    'Could a non-dollar reserve and clearing alternative operate at scale for large economies?',
    'Assess euro, renminbi, gold, and SDR capacity: safe-asset supply, capital-account openness, legal robustness, crisis depth, and issuers'' willingness to run external deficits; observe take-up where alternatives technically exist.',
    'Feasible-but-unused alternatives point to active maintenance or preference; infeasible alternatives point to lapsed lock-in; feasible-and-used alternatives would lower the arrangement''s persistence and its extractiveness over time.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(alternative_reserve_asset_feasibility, empirical, 'Whether exit is structurally available at scale or only nominally.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_naturalization__hybrid_reading, 1944, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t1944, market_naturalization__hybrid_reading, theater_ratio, 1944, 0.22).
narrative_ontology:measurement(mark_tr_t1960, market_naturalization__hybrid_reading, theater_ratio, 1960, 0.28).
narrative_ontology:measurement(mark_tr_t1971, market_naturalization__hybrid_reading, theater_ratio, 1971, 0.36).
narrative_ontology:measurement(mark_tr_t1985, market_naturalization__hybrid_reading, theater_ratio, 1985, 0.3).
narrative_ontology:measurement(mark_tr_t2000, market_naturalization__hybrid_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement(mark_tr_t2014, market_naturalization__hybrid_reading, theater_ratio, 2014, 0.38).
narrative_ontology:measurement(mark_tr_t2022, market_naturalization__hybrid_reading, theater_ratio, 2022, 0.46).
narrative_ontology:measurement(mark_tr_t2024, market_naturalization__hybrid_reading, theater_ratio, 2024, 0.44).

% Extraction over time
narrative_ontology:measurement(mark_be_t1944, market_naturalization__hybrid_reading, base_extractiveness, 1944, 0.28).
narrative_ontology:measurement(mark_be_t1960, market_naturalization__hybrid_reading, base_extractiveness, 1960, 0.34).
narrative_ontology:measurement(mark_be_t1971, market_naturalization__hybrid_reading, base_extractiveness, 1971, 0.42).
narrative_ontology:measurement(mark_be_t1985, market_naturalization__hybrid_reading, base_extractiveness, 1985, 0.45).
narrative_ontology:measurement(mark_be_t2000, market_naturalization__hybrid_reading, base_extractiveness, 2000, 0.49).
narrative_ontology:measurement(mark_be_t2014, market_naturalization__hybrid_reading, base_extractiveness, 2014, 0.52).
narrative_ontology:measurement(mark_be_t2022, market_naturalization__hybrid_reading, base_extractiveness, 2022, 0.56).
narrative_ontology:measurement(mark_be_t2024, market_naturalization__hybrid_reading, base_extractiveness, 2024, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(mark_su_t1944, market_naturalization__hybrid_reading, suppression_requirement, 1944, 0.45).
narrative_ontology:measurement(mark_su_t1960, market_naturalization__hybrid_reading, suppression_requirement, 1960, 0.48).
narrative_ontology:measurement(mark_su_t1971, market_naturalization__hybrid_reading, suppression_requirement, 1971, 0.38).
narrative_ontology:measurement(mark_su_t1985, market_naturalization__hybrid_reading, suppression_requirement, 1985, 0.34).
narrative_ontology:measurement(mark_su_t2000, market_naturalization__hybrid_reading, suppression_requirement, 2000, 0.32).
narrative_ontology:measurement(mark_su_t2014, market_naturalization__hybrid_reading, suppression_requirement, 2014, 0.42).
narrative_ontology:measurement(mark_su_t2022, market_naturalization__hybrid_reading, suppression_requirement, 2022, 0.58).
narrative_ontology:measurement(mark_su_t2024, market_naturalization__hybrid_reading, suppression_requirement, 2024, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_naturalization__hybrid_reading, resource_allocation).
narrative_ontology:affects_constraint(market_naturalization__hybrid_reading, market_naturalization__lapsed_alternative_reading).
narrative_ontology:affects_constraint(market_naturalization__hybrid_reading, market_naturalization__beneficiary_maintained_reading).

% DUAL FORMULATION NOTE:
% The market_naturalization kernel is decomposed into three readings that instantiate distinct constraints: lapsed_alternative_reading (dominance as maintenance-free lock-in), beneficiary_maintained_reading (dominance as defended privilege), and this hybrid_reading (a mix of both). They share a referent - the standing arrangement of dollar-centered dominance - but disagree about the maintenance budget, so they carry different extractiveness and suppression values and must not be averaged into one constraint. This story links to its siblings so contamination and comparison analyses can traverse the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
