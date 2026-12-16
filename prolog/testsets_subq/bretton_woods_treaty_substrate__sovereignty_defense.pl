% ============================================================================
% CONSTRAINT STORY: bretton_woods_treaty_substrate__sovereignty_defense
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bretton_woods_treaty_substrate__sovereignty_defense, []).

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
 *   constraint_id: bretton_woods_treaty_substrate__sovereignty_defense
 *   human_readable: Bretton Woods External Monetary Discipline and National Sovereignty (Sovereignty-Defense Reading)
 *   domain: international_political_economy/monetary_history
 *
 * SUMMARY:
 *   The Bretton Woods Articles of Agreement (1944) created a treaty
 *   substrate: par values expressed in gold or the dollar, an IMF to lend
 *   against temporary imbalances, and permission for members to restrict
 *   capital movements while committing to current-account convertibility.
 *   This story instantiates the sovereignty_defense reading of that kernel.
 *   On this reading the substrate's purpose was to subject members to
 *   external monetary discipline while preserving national monetary
 *   sovereignty, and the decisive question is whose sovereignty the
 *   discipline preserved. The United States, as issuer of the reserve
 *   currency and administrator of the gold window, bore no external
 *   adjustment obligation in its own currency; non-reserve states held dollar
 *   or gold reserves, adjusted when U.S. policy changed, and required IMF
 *   concurrence to devalue. The reading therefore places non-reserve states
 *   in the victim set, the United States in the beneficiary set via reserve
 *   privilege, and reads the gold anchor not as a neutral stabilizer but as
 *   the mechanism that converted one issuer's policy into everyone else's
 *   constraint. Metrics are authored from the substrate's actual operation;
 *   the claimed type is authored independently of them.
 *
 * KEY AGENTS:
 *   - us_reserve_currency_issuer: Primary beneficiary (powerful/arbitrage) - issues the reserve currency, administers the gold window, holds an IMF veto; bears no external adjustment obligation in its own currency.
 *   - international_monetary_fund: Agenda setter (institutional/analytical) - administers par values, surveillance, and lending under quota-weighted governance.
 *   - dollar_money_center_banks: Beneficiary (organized/mobile) - intermediate dollar payments and build offshore dollar deposits.
 *   - non_reserve_currency_states: Primary target (moderate/constrained) - hold reserves, adjust to issuer policy, borrow under conditionality.
 *   - post_colonial_commodity_exporters: Target (powerless/trapped) - commodity-price takers, represented through imperial delegations at the founding.
 *   - private_capital_markets: Excluded (organized/constrained) - barred by capital controls, re-enter through the Eurodollar market.
 *   - domestic_labor_constituencies: Beneficiary (organized/constrained) - consume the domestic policy space that capital controls afford.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bretton_woods_treaty_substrate__sovereignty_defense, 0.68).
domain_priors:suppression_score(bretton_woods_treaty_substrate__sovereignty_defense, 0.58).
domain_priors:theater_ratio(bretton_woods_treaty_substrate__sovereignty_defense, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__sovereignty_defense, extractiveness, 0.68).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__sovereignty_defense, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__sovereignty_defense, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bretton_woods_treaty_substrate__sovereignty_defense, tangled_rope).
narrative_ontology:human_readable(bretton_woods_treaty_substrate__sovereignty_defense, "Bretton Woods External Monetary Discipline and National Sovereignty (Sovereignty-Defense Reading)").
narrative_ontology:topic_domain(bretton_woods_treaty_substrate__sovereignty_defense, "international_political_economy/monetary_history").

domain_priors:requires_active_enforcement(bretton_woods_treaty_substrate__sovereignty_defense).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bretton_woods_treaty_substrate__sovereignty_defense, 'e5849972-c11b-4c11-b787-19936dee81c6').
narrative_ontology:cs_kernel_codification('e5849972-c11b-4c11-b787-19936dee81c6', fixed_text).
narrative_ontology:cs_authority_grounding('e5849972-c11b-4c11-b787-19936dee81c6', lineage).
narrative_ontology:cs_interpretation_layer_present('e5849972-c11b-4c11-b787-19936dee81c6').
narrative_ontology:cs_reading_relation('e5849972-c11b-4c11-b787-19936dee81c6', bretton_woods_treaty_substrate__keynesian_embedded_liberalism, coexists_with).
narrative_ontology:cs_reading_relation('e5849972-c11b-4c11-b787-19936dee81c6', bretton_woods_treaty_substrate__neoliberal_convertibility, influences).
narrative_ontology:cs_axiom('e5849972-c11b-4c11-b787-19936dee81c6', foundational, external_discipline_judged_by_national_sovereignty).
narrative_ontology:cs_axiom_status(external_discipline_judged_by_national_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('e5849972-c11b-4c11-b787-19936dee81c6', external_discipline_judged_by_national_sovereignty, deontological).
narrative_ontology:cs_axiom('e5849972-c11b-4c11-b787-19936dee81c6', foundational, reserve_issuer_exemption_voids_reciprocal_adjustment).
narrative_ontology:cs_axiom_status(reserve_issuer_exemption_voids_reciprocal_adjustment, holdable).
narrative_ontology:cs_axiom_grounding('e5849972-c11b-4c11-b787-19936dee81c6', reserve_issuer_exemption_voids_reciprocal_adjustment, empirically_contingent).
narrative_ontology:cs_reference_frame('e5849972-c11b-4c11-b787-19936dee81c6', adjustable_peg_sovereignty_compromise).
narrative_ontology:cs_drift_state('e5849972-c11b-4c11-b787-19936dee81c6', contemporary_dollar_standard, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('e5849972-c11b-4c11-b787-19936dee81c6', '').
narrative_ontology:cs_kernel_id(bretton_woods_treaty_substrate__sovereignty_defense, bretton_woods_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__sovereignty_defense, us_reserve_currency_issuer).
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__sovereignty_defense, dollar_money_center_banks).
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__sovereignty_defense, domestic_labor_constituencies).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__sovereignty_defense, non_reserve_currency_states).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__sovereignty_defense, post_colonial_commodity_exporters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the dollar, the world's reserve and intervention currency, and administers the gold window at thirty-five dollars an ounce. Holds a blocking share of IMF votes. Bears no external adjustment obligation in its own currency: it can run payments deficits that other states must finance by holding dollar claims. Receives seigniorage and policy room from that reserve demand, while its monetary policy sets the conditions others adjust to.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, us_reserve_currency_issuer, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(bretton_woods_treaty_substrate__sovereignty_defense, us_reserve_currency_issuer, beneficiary).

% Administers par values, reviews members' exchange-rate changes, monitors policies, and lends from quota subscriptions. Its voting is weighted by quotas, with the United States holding a blocking share, so its staff can interpret 'fundamental disequilibrium' but cannot push a devaluation the issuer opposes. Its lending gives it leverage over borrowers' domestic policy.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, international_monetary_fund, agenda_setter,
    institutional, generational, analytical, global).

% Intermediate dollar payments and build the offshore Eurodollar market. Dollar centrality gives them funding and network advantages; when domestic controls tighten, they route activity offshore. They earn from the currency's role without carrying the state's adjustment obligation, and their offshore market later becomes the channel through which capital controls are bypassed.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, dollar_money_center_banks, beneficiary,
    organized, biographical, mobile, global).

% Hold reserves in dollars or gold and adjust when the issuer's policy changes. Deficit members deflate, devalue with IMF concurrence, or ration imports; surplus members accumulate dollar claims and absorb imported inflation. Their votes are real but bounded by the issuer's veto, and exit means leaving the payments system or accepting a lower living standard. Their sovereignty is formally equal and operationally constrained.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, non_reserve_currency_states, payer,
    moderate, generational, constrained, global).

% Export commodities priced in dollars, borrow in dollars, and were represented at Bretton Woods through imperial delegations rather than their own. Terms of trade are set outside their control, reserve cushions are thinnest, and IMF conditionality reaches them hardest. Exit is effectively closed: they cannot leave the monetary system without losing the trade and credit they depend on.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, post_colonial_commodity_exporters, payer,
    powerless, generational, trapped, global).

% Would price currencies and move capital across borders, but the Articles permit members to restrict capital movements, so they are kept out of the official system. They operate through the Eurodollar market where controls do not reach. They press for convertibility and for removal of the controls that exclude them, and they gain whenever an official channel opens.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, private_capital_markets, excluded,
    organized, immediate, constrained, global).

% Organized workers and social-democratic parties whose full-employment and welfare goals depend on the policy space capital controls afford. They gain when external discipline is loosened and lose when a balance-of-payments deficit forces deflation or devaluation. Their stake is domestic monetary autonomy, experienced through wages, employment, and the price level.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__sovereignty_defense, domestic_labor_constituencies, beneficiary,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bretton_woods_treaty_substrate__sovereignty_defense, us_reserve_currency_issuer).
narrative_ontology:fixing_cost_class(bretton_woods_treaty_substrate__sovereignty_defense, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates a shared payments and exchange-rate system: par values reduce exchange-rate uncertainty for trade and investment; the IMF supplies short-term liquidity to smooth temporary imbalances; permitted capital controls let members hold some domestic policy space. The same institutions manage reserve supply and the rules for changing parities.
% TRANSFER_FUNCTION: Moves reserve assets, seigniorage, and adjustment costs: from non-reserve states to the reserve issuer through reserve accumulation and dollar liabilities; from deficit states to surplus states through balance-of-payments adjustment; from members to the IMF through quotas and back to borrowers under conditionality; from labor constituencies to the balance of payments when external discipline forces deflation.
% ABSENT_VOICES: Colonial territories had no seat and were represented through the British, French, Belgian, and Dutch delegations; the Soviet Union signed but never ratified; private capital markets and labor constituencies outside the negotiating coalition were excluded by design. The missing seats would object that the sovereignty on offer was the issuer's sovereignty and everyone else's discipline.
% DISAPPEARANCE_RATIONALE: If the treaty substrate vanished overnight there would be no agreed par values, no IMF lending facility, no reserve-currency arrangements, and no agreed rules for devaluation or capital controls. Trade and payments would fall back on bilateral clearing, floating, or a different anchor; the dollar's role would reorganize; the IMF's members would need another institution. The world would rearrange, though the issuer's privilege would likely reconstitute under another name.
% FOUNDING_PROBLEM: The interwar breakdown: competitive devaluations, exchange controls, trade blocs, and the gold standard's deflationary transmission. The aim was to restore multilateral trade and payments without re-imposing the gold standard's domestic costs, and to provide liquidity for temporary imbalances.
% FOUNDING_PROBLEM_CORROBORATION: Keynes's Clearing Union proposals (1941-43) and British delegation documents attest the adjustment-burden problem from outside the U.S. beneficiary set; G-77/G-24 and UNCTAD critiques of reserve-currency seigniorage, French Gaullist gold demands, and the IMF's own 1972-73 reform debates corroborate the reserve-privilege reading. Economic historians (Block, Eichengreen, Helleiner) document both the multilateral aim and its asymmetric operation.
narrative_ontology:disappearance_verdict(bretton_woods_treaty_substrate__sovereignty_defense, world_rearranges).
narrative_ontology:founding_problem_status(bretton_woods_treaty_substrate__sovereignty_defense, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bretton_woods_treaty_substrate__sovereignty_defense, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bretton_woods_treaty_substrate__sovereignty_defense, 'none', 1).
narrative_ontology:epsilon_provenance(bretton_woods_treaty_substrate__sovereignty_defense, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bretton_woods_treaty_substrate__sovereignty_defense_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bretton_woods_treaty_substrate__sovereignty_defense, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bretton_woods_treaty_substrate__sovereignty_defense_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high but not maximal (0.45 at 1944 rising to 0.68 at 2021): the payments and liquidity functions are real, but the adjustment burden and reserve privilege are asymmetric and persist after the par-value system ended. Suppression is moderate (series 0.30 to 0.66 to 0.58): enforcement was administrative in the parity era (IMF concurrence, gold convertibility) and became conditionality-heavy after 1971, with a post-2008 shift toward central-bank swap lines rather than formal IMF discipline; the dip at 1971 marks the collapse of parity enforcement, not a reduction in the issuer's advantage. Theater is moderate (0.10 to 0.48): surveillance and the language of symmetric adjustment have become increasingly detached from the asymmetric operation of the dollar standard. Accessibility collapse (0.45) and resistance (0.55) reflect that alternatives existed (bancor, SDR, regional arrangements, capital controls) and were repeatedly pressed by non-reserve states. All three metrics share the grid 1944, 1949, 1960, 1971, 1982, 1997, 2021 so every metric is authored at every examined point. The claimed type (tangled_rope) and these metrics are independent authored facts: the substrate coordinates and extracts, while the gold anchor component is read closer to a pure extraction device, documented in the gold_anchor_classification omega. The drift from the reference frame is marked unacknowledged because the IMF formally recognizes floating and members' exchange-arrangement freedom but does not recognize the sovereignty asymmetry this reading treats as the relevant gap.
 *
 * PERSPECTIVAL GAP:
 *   From the issuer seat the arrangement looks like a public good supplied at cost: the dollar provides liquidity, the gold window disciplines others, and U.S. deficits supply the world's reserves. From the non-reserve seat the same arrangement looks like externally imposed adjustment: reserve accumulation, deflation or devaluation on IMF terms, and imported inflation when the issuer expands. From the IMF's seat it looks like a governance mandate, though the U.S. veto bounds what the mandate can do. Private markets experience it as an exclusion they circumvent offshore; labor constituencies experience it as policy space gained in the 1940s and lost after the 1970s. These are different seats with different exit options, and the engine computes their classifications from power and exit rather than from the labels.
 *
 * DIRECTIONALITY LOGIC:
 *   The structural declarations drive directionality: the U.S. issuer and dollar money-center banks are beneficiaries with low directionality toward the constraint (the constraint subsidizes them); non-reserve states and post-colonial exporters are targets with high directionality (they bear the costs); labor constituencies are beneficiaries with constrained exit, so their directionality is low but their exit limits their ability to leave when the policy space erodes. The IMF is an agenda setter with intermediate directionality: it administers the rules but is bounded by quota-weighted U.S. veto power. Private capital markets are excluded rather than coordinated, so they sit outside the beneficiary/victim derivation; their offshore channel is how the excluded sphere re-enters. No directionality overrides are authored: overrides operate at the power-atom level, and an atom such as 'organized' covers both dollar money-center banks (beneficiaries) and excluded private capital markets, so one d-value for the atom would misstate at least one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding coordination mandate (exchange-rate stability, short-term liquidity, some domestic policy space) remains partly live: members still use the IMF, still hold reserves, and still coordinate through it. But the parity discipline that gave the mandate reciprocity has atrophied, while the reserve-privilege function and conditionality have grown. This is why the substrate is not classified as a pure coordination mechanism (its benefits are not symmetric), not as a pure extraction device (the payments and liquidity functions are genuinely used), and not as an inert vestige (it still distributes real gains and shapes policy). The tangled_rope versus snare distinction turns on whether the coordination story is cover or a genuine function; here coordination is genuine but extraction is not incidental. The gold anchor component, by contrast, is closer to a snare: its stabilizing justification is weakest precisely where it binds non-issuers. The receipt surface records the gain_flow as the reserve issuer and the fixing cost as prohibitive: a replacement reserve asset would require the issuer's consent or a coalition strong enough to override its veto, which the SDR negotiations do not demonstrate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    gold_anchor_classification,
    'Is the gold-par-value anchor a neutral stabilizer or an extraction device?',
    'Compare adjustment burdens and reserve losses across issuer and non-issuer states under the gold-exchange standard, then compare against a counterfactual reserve arrangement (Keynes''s bancor or an SDR-based system).',
    'If the anchor is extraction, the substrate''s coordination component is narrower and its extractiveness higher; if it is a stabilizer, the costs borne by non-reserve states are adjustment costs of a genuine public good rather than extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gold_anchor_classification, conceptual, 'Classification of the gold anchor: stabilizer versus extraction mechanism.').

omega_variable(
    exorbitant_privilege_magnitude,
    'How large is the reserve issuer''s privilege (seigniorage, lower borrowing costs, policy autonomy), and is it a net transfer from non-reserve states?',
    'Estimate the reserve-currency premium in U.S. borrowing costs, seigniorage revenues, and the reserve losses borne by non-issuers during adjustment episodes; compare with a counterfactual reserve asset.',
    'A large measured privilege supports the beneficiary/victim asymmetry and a higher extractiveness; a small one would make the arrangement closer to symmetric coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exorbitant_privilege_magnitude, empirical, 'Magnitude of reserve-currency privilege and whether it is a net transfer.').

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the Bretton Woods treaty substrate; what would sibling readings change, and where is the disagreement located?',
    'Compare this reading against bretton_woods_treaty_substrate__keynesian_embedded_liberalism and bretton_woods_treaty_substrate__neoliberal_convertibility on the same treaty text, holding the referent fixed.',
    'Sibling readings assign different extractiveness, different beneficiary and victim sets (the Keynesian reading centers domestic policy space, the neoliberal reading centers market convertibility), and classify the gold anchor differently. This reading locates the disagreement in who bears external monetary discipline.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer-structure omega for the sovereignty_defense reading of kernel bretton_woods_treaty_substrate.').

omega_variable(
    suppression_mechanism,
    'Is external discipline primarily market-based (gold convertibility, reserve losses, speculative pressure) or administrative (IMF conditionality, capital controls, par-value approval)?',
    'Trace adjustment channels in specific episodes (1949 sterling devaluation, 1967 sterling crisis, 1982 debt crisis) and separate market pressure from IMF administration.',
    'If administrative, the IMF''s role and the U.S. veto are the operative mechanism; if market-based, the reserve issuer''s privilege operates through the currency system itself and the IMF is more ratifier than enforcer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Market versus administrative mechanism of external discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bretton_woods_treaty_substrate__sovereignty_defense, 1944, 2021).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bret_tr_t1944, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1944, 0.1).
narrative_ontology:measurement(bret_tr_t1949, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1949, 0.18).
narrative_ontology:measurement(bret_tr_t1960, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1960, 0.28).
narrative_ontology:measurement(bret_tr_t1971, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1971, 0.4).
narrative_ontology:measurement(bret_tr_t1982, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1982, 0.45).
narrative_ontology:measurement(bret_tr_t1997, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 1997, 0.42).
narrative_ontology:measurement(bret_tr_t2021, bretton_woods_treaty_substrate__sovereignty_defense, theater_ratio, 2021, 0.48).

% Extraction over time
narrative_ontology:measurement(bret_be_t1944, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1944, 0.45).
narrative_ontology:measurement(bret_be_t1949, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1949, 0.52).
narrative_ontology:measurement(bret_be_t1960, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1960, 0.58).
narrative_ontology:measurement(bret_be_t1971, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1971, 0.63).
narrative_ontology:measurement(bret_be_t1982, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1982, 0.7).
narrative_ontology:measurement(bret_be_t1997, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 1997, 0.66).
narrative_ontology:measurement(bret_be_t2021, bretton_woods_treaty_substrate__sovereignty_defense, base_extractiveness, 2021, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(bret_su_t1944, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1944, 0.3).
narrative_ontology:measurement(bret_su_t1949, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1949, 0.38).
narrative_ontology:measurement(bret_su_t1960, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1960, 0.48).
narrative_ontology:measurement(bret_su_t1971, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1971, 0.42).
narrative_ontology:measurement(bret_su_t1982, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1982, 0.66).
narrative_ontology:measurement(bret_su_t1997, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 1997, 0.63).
narrative_ontology:measurement(bret_su_t2021, bretton_woods_treaty_substrate__sovereignty_defense, suppression_requirement, 2021, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bretton_woods_treaty_substrate__sovereignty_defense, global_infrastructure).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__sovereignty_defense, bretton_woods_treaty_substrate__keynesian_embedded_liberalism).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__sovereignty_defense, bretton_woods_treaty_substrate__neoliberal_convertibility).

% DUAL FORMULATION NOTE:
% The Bretton Woods treaty substrate decomposes into readings that share one text but differ in extractiveness, beneficiary/victim structure, and the classification of the gold anchor. This reading (sovereignty_defense) emphasizes national monetary sovereignty and reserve-issuer asymmetry; the Keynesian reading emphasizes domestic policy space via capital controls; the neoliberal reading emphasizes convertibility and market discipline. They are linked as a constraint family, not merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
