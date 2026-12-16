% ============================================================================
% CONSTRAINT STORY: bretton_woods_treaty_substrate__neoliberal_convertibility
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-18
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bretton_woods_treaty_substrate__neoliberal_convertibility, []).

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
 *   constraint_id: bretton_woods_treaty_substrate__neoliberal_convertibility
 *   human_readable: Bretton Woods Convertibility Discipline
 *   domain: international political economy / monetary order
 *
 * SUMMARY:
 *   This is the neoliberal_convertibility reading of the
 *   bretton_woods_treaty_substrate kernel. Read this way, the Articles of
 *   Agreement and the dollar-based order built on them are a commitment to
 *   convertible currencies and open capital markets: governments are
 *   constrained so that capital can move, price and exit, and exchange
 *   restrictions appear as violations of the order rather than as its
 *   instruments. The same text supports the sibling readings:
 *   keynesian_embedded_liberalism reads Article VI's permission for capital
 *   controls as the treaty's domestic-policy core, and sovereignty_defense
 *   reads the par-value and surveillance provisions as the site where
 *   monetary self-government is protected or surrendered. The readings do not
 *   differ about whether Bretton Woods constrains states; they differ about
 *   what the constraint is for, and therefore about who is a beneficiary and
 *   who is a victim. Only this reading puts national policy autonomy on the
 *   victim side, international finance on the beneficiary side, and treats
 *   capital controls as breaches. The extractiveness score refers to the
 *   standing arrangement under contest - the IMF-centered, dollar-centered
 *   order with its convertibility obligations, conditionality and market
 *   discipline - assessed from this reading's own seat, not to the
 *   laissez-faire alternative it would prefer.
 *
 * KEY AGENTS:
 *   - imf_surveillance_apparatus: agenda setter (institutional/analytical) - interprets the Articles, runs surveillance, attaches conditionality
 *   - reserve_currency_treasury: agenda setter and secondary beneficiary (institutional/arbitrage) - issues the reserve currency, shapes Fund policy, collects seigniorage
 *   - cross_border_creditors: primary beneficiary (organized/mobile) - receive convertible debt service and policy discipline
 *   - global_financial_intermediaries: beneficiary (organized/mobile) - earn rents from liberalized cross-border flows
 *   - deficit_country_governments: primary target (moderate/constrained) - bear adjustment and conditionality
 *   - domestic_labor_constituencies: target (powerless/constrained) - absorb unemployment and wage compression during adjustment
 *   - capital_control_authorities: target (moderate/constrained) - bear stigma and market punishment when they use controls
 *   - sanctioned_states: excluded (moderate/trapped) - cut off from correspondent clearing
 *   - imf_independent_evaluation_office: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bretton_woods_treaty_substrate__neoliberal_convertibility, 0.6).
domain_priors:suppression_score(bretton_woods_treaty_substrate__neoliberal_convertibility, 0.6).
domain_priors:theater_ratio(bretton_woods_treaty_substrate__neoliberal_convertibility, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__neoliberal_convertibility, extractiveness, 0.6).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__neoliberal_convertibility, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__neoliberal_convertibility, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bretton_woods_treaty_substrate__neoliberal_convertibility, tangled_rope).
narrative_ontology:human_readable(bretton_woods_treaty_substrate__neoliberal_convertibility, "Bretton Woods Convertibility Discipline").
narrative_ontology:topic_domain(bretton_woods_treaty_substrate__neoliberal_convertibility, "international political economy / monetary order").

domain_priors:requires_active_enforcement(bretton_woods_treaty_substrate__neoliberal_convertibility).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bretton_woods_treaty_substrate__neoliberal_convertibility, '48f4167e-d234-48ed-9b60-f47a304fff3f').
narrative_ontology:cs_kernel_codification('48f4167e-d234-48ed-9b60-f47a304fff3f', fixed_text).
narrative_ontology:cs_authority_grounding('48f4167e-d234-48ed-9b60-f47a304fff3f', expertise).
narrative_ontology:cs_interpretation_layer_present('48f4167e-d234-48ed-9b60-f47a304fff3f').
narrative_ontology:cs_reading_relation('48f4167e-d234-48ed-9b60-f47a304fff3f', bretton_woods_treaty_substrate__keynesian_embedded_liberalism, forecloses).
narrative_ontology:cs_reading_relation('48f4167e-d234-48ed-9b60-f47a304fff3f', bretton_woods_treaty_substrate__sovereignty_defense, influences).
narrative_ontology:cs_axiom('48f4167e-d234-48ed-9b60-f47a304fff3f', foundational, capital_controls_are_convertibility_violations).
narrative_ontology:cs_axiom_status(capital_controls_are_convertibility_violations, holdable).
narrative_ontology:cs_axiom_grounding('48f4167e-d234-48ed-9b60-f47a304fff3f', capital_controls_are_convertibility_violations, conventional).
narrative_ontology:cs_axiom('48f4167e-d234-48ed-9b60-f47a304fff3f', foundational, market_discipline_is_legitimate_adjustment).
narrative_ontology:cs_axiom_status(market_discipline_is_legitimate_adjustment, holdable).
narrative_ontology:cs_axiom_grounding('48f4167e-d234-48ed-9b60-f47a304fff3f', market_discipline_is_legitimate_adjustment, instrumental).
narrative_ontology:cs_reference_frame('48f4167e-d234-48ed-9b60-f47a304fff3f', convertibility_standard).
narrative_ontology:cs_drift_state('48f4167e-d234-48ed-9b60-f47a304fff3f', contemporary_post_crisis_order, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('48f4167e-d234-48ed-9b60-f47a304fff3f', '').
narrative_ontology:cs_kernel_id(bretton_woods_treaty_substrate__neoliberal_convertibility, bretton_woods_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__neoliberal_convertibility, cross_border_creditors).
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__neoliberal_convertibility, global_financial_intermediaries).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__neoliberal_convertibility, deficit_country_governments).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__neoliberal_convertibility, domestic_labor_constituencies).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__neoliberal_convertibility, capital_control_authorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__neoliberal_convertibility, reserve_currency_treasury).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the convertibility norm: it interprets the Articles, conducts Article IV consultations with every member, attaches adjustment conditions to lending, and rules on whether exchange restrictions are permissible. Its authority rests on technical expertise and on weighted voting in which creditor states dominate. Exit is not a meaningful option for the institution itself; it can only change its doctrine, as it did in 2012 when it acknowledged a limited role for capital flow measures.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, imf_surveillance_apparatus, agenda_setter,
    institutional, generational, analytical, global).

% Issues the currency in which most cross-border debt, reserves and clearing are denominated, sets the swap lines that determine who can obtain dollars in a crisis, and shapes Fund policy through voting and bilateral pressure. It collects seigniorage and borrows cheaply because others hold its liabilities as reserves. It moves easily between institutions and jurisdictions and is not exposed to adjustment the way debtors are.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, reserve_currency_treasury, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(bretton_woods_treaty_substrate__neoliberal_convertibility, reserve_currency_treasury, beneficiary).

% Hold sovereign and corporate claims across jurisdictions, price risk continuously, and can repatriate returns only if the currency is convertible. Convertibility protects them twice: it lets them leave, and it disciplines debtors into servicing them. They are mobile and organized, and they do not bear the adjustment they help impose.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, cross_border_creditors, beneficiary,
    organized, biographical, mobile, global).

% Banks, asset managers and clearing institutions that earn spreads and fees from cross-border flows and from the infrastructure of the dollar system. Liberalized capital accounts expand their business; exchange restrictions shrink it. They relocate activities across jurisdictions and are among the most direct beneficiaries of the order's enforcement edge.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, global_financial_intermediaries, beneficiary,
    organized, biographical, mobile, global).

% Run out of reserves when capital turns, and must then deflate, devalue, or borrow from the Fund under conditions specifying fiscal and monetary targets. Their policy autonomy is what the order constrains: they cannot run the domestic policy they prefer while the currency is convertible and creditors are mobile. They can exit only by defaulting, controlling capital, or abandoning the parity, and each of those carries sanctions.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, deficit_country_governments, payer,
    moderate, biographical, constrained, national).

% Bear the unemployment, wage compression and public-sector cuts through which adjustment is delivered. They cannot move jurisdictions, have no seat at the Fund's table, and influence the negotiation of conditionality only indirectly. Their exit options are effectively nil; the constraint's costs reach them as labor-market outcomes.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, domestic_labor_constituencies, payer,
    powerless, biographical, constrained, national).

% Finance ministries and central banks in emerging and small open economies that want to manage inflow surges or outflow panics with capital flow management measures. They face stigma, wider spreads, and surveillance language treating controls as departures to be justified rather than tools to be chosen. Since 2012 they have a narrow acknowledged space, but using it remains costly.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, capital_control_authorities, payer,
    moderate, biographical, constrained, national).

% Are cut off from correspondent banking, dollar clearing, and much of the payment system when the reserve-currency authority designates them. They would object that convertibility is selective and that the machinery claiming to be universal is available as a weapon. Their exit is blocked: barter, regional currencies and gold are costly and incomplete substitutes.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, sanctioned_states, excluded,
    moderate, generational, trapped, national).

% Evaluates the Fund's own advice and programs without running them. It can take the long view of whether convertibility advice served members or creditors, and its reports are one of the few places where the order's distributional record is documented from inside the institution. It neither collects nor pays.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__neoliberal_convertibility, imf_independent_evaluation_office, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bretton_woods_treaty_substrate__neoliberal_convertibility, cross_border_creditors).
narrative_ontology:fixing_cost_class(bretton_woods_treaty_substrate__neoliberal_convertibility, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common settlement unit, orderly exchange arrangements, a lender of last resort for balance-of-payments shocks, and a rule-set that lets trade, investment and debt service be contracted across jurisdictions without bilateral clearing.
% TRANSFER_FUNCTION: Moves adjustment costs and real resources from deficit and borrowing countries and their domestic labor to creditors, financial intermediaries and the reserve issuer: debtor deflation, reserve accumulation, interest service payable in convertible currency, and seigniorage.
% ABSENT_VOICES: Labor in deficit and surplus countries, the unbanked, sanctioned states excluded from clearing, and domestic constituencies whose adjustment is administered by finance-ministry technocrats. They are outside a governance structure of weighted voting and outside the rooms where convertibility commitments are made.
% DISAPPEARANCE_RATIONALE: Trade finance, central-bank reserves, sovereign bond pricing, Fund lending and dollar clearing would all have to be rebuilt. In the short run payment chains would break, contracts denominated in the reserve currency would reprice violently, and states would fall back on bilateral clearing and capital controls. Something would reassemble, but not this arrangement.
% FOUNDING_PROBLEM: The interwar breakdown: competitive devaluations, exchange controls, bilateral clearing agreements, capital flight, and collapsed trade and payments. The design problem was to restore multilateral settlement and stable exchange rates without forcing adjustment onto deflation alone.
% FOUNDING_PROBLEM_CORROBORATION: The Fund and the reserve-currency authority attest the problem is live, citing recurring crises and the need for a lender of last resort. Economic historians outside the beneficiary set corroborate the interwar diagnosis and credit the order with solving payments and trade coordination. Debtor-country finance ministries and independent policy economists attest that what remains unresolved is the distribution of adjustment, i.e. that the founding problem is solved for creditors while still live for payers.
narrative_ontology:disappearance_verdict(bretton_woods_treaty_substrate__neoliberal_convertibility, world_rearranges).
narrative_ontology:founding_problem_status(bretton_woods_treaty_substrate__neoliberal_convertibility, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bretton_woods_treaty_substrate__neoliberal_convertibility, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bretton_woods_treaty_substrate__neoliberal_convertibility, 'none', 1).
narrative_ontology:epsilon_provenance(bretton_woods_treaty_substrate__neoliberal_convertibility, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bretton_woods_treaty_substrate__neoliberal_convertibility_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bretton_woods_treaty_substrate__neoliberal_convertibility, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bretton_woods_treaty_substrate__neoliberal_convertibility_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the order does both things at once. It coordinates: a settlement unit, exchange arrangements, last-resort lending and a rule-set for cross-border contracts are real services no participant could produce alone, and their collapse would be felt by creditors and debtors alike. It also extracts asymmetrically: adjustment is imposed on deficit countries and their labor, reserves are accumulated by surplus and emerging economies, seigniorage accrues to the issuer, and the convertibility obligation is enforced against those who would control capital while creditors move freely. Because the coordination and the extraction run through the same institutions, neither a pure rope nor a pure snare claim would be honest. Extractiveness (0.60) is substantial but not total: most participants do receive coordination services. Suppression (0.60) is high because the order suppresses exits - exchange restrictions, capital controls and default are all made costly - though it operates through law and market punishment rather than physical coercion. Theater (0.40) is moderate: surveillance and communiques are partly ritual and the gap between the rhetoric of 'orderly adjustment' and the incidence of adjustment is real, but the enforcement machinery does function. Accessibility collapse (0.60) reflects that alternatives - regional arrangements, swap lines, gold, controls - exist but are expensive and incomplete, with dollar clearing as the chokepoint. Resistance (0.55) reflects the post-2008 macroprudential turn, the capital-flow-management coalition, sanctioned states and heterodox critics. The measurement series run on one shared grid (t = 0, 16, 32, 48, 64, 80, i.e. 1944 to 2024) so every tracked metric is authored at every examined point: extractiveness rises from the treaty's originally controlled design through the 1971 collapse and the liberalization decades to a post-2008 peak and a slight decline once the Fund acknowledged capital flow measures; suppression requirement rises as legal controls gave way to conditionality and market discipline; theater ratio rises as the surveillance apparatus expanded.
 *
 * PERSPECTIVAL GAP:
 *   From the creditor and intermediary seats the order is a public good with a modest fee: they see payments infrastructure, risk pricing and a lender of last resort. From the deficit government seat the same structure is a permanent adjustment treadmill in which policy is written by the people who lend to it. From the labor seat it is a mechanism for exporting adjustment onto wages and employment. From the reserve issuer's seat it is service provision with a seigniorage tip. The engine computes these seat-level types from power, exit options and the beneficiary/victim structure; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   International finance (cross_border_creditors, global_financial_intermediaries) is declared beneficiary: it collects convertible returns, gains from liberalized accounts, and is protected by the adjustment discipline imposed on debtors. Deficit-country governments, capital-control authorities and domestic labor are declared victims: they bear the adjustment, the conditionality and the stigma. The reserve-currency treasury and the Fund are agenda setters rather than declared beneficiaries - they administer the norm - but the treasury's secondary beneficiary role reflects seigniorage and cheap funding. In the engine's derivation the mobile creditor seats sit nearer the beneficiary end while the constrained debtor and labor seats sit nearer the full-target end; capital-control authorities sit between because they have regulatory capacity but face market punishment when they use it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the order's mandate has outlived its function. Read from this seat the answer is contested rather than settled: the coordination problem of multilateral payments is genuinely solved for creditors and largely solved for trade, while much of the residual activity is the administration of adjustment and the maintenance of convertibility against states that would depart from it. That is why the claimed type is tangled_rope rather than piton: a piton persists because no one benefits enough to maintain it, and here creditors, intermediaries and the issuer benefit a great deal. It is also not a snare: the coordination story is not mere cover, since the payments system really would have to be rebuilt if the order vanished. The classification therefore blocks two errors - reading the creditor seat's public-good account as the whole truth, and reading the debtor seat's extraction account as the whole truth.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_commitment_location,
    'Where is the kernel''s operative commitment located: in the Article VIII convertibility obligations, in Article VI''s permission for capital controls, or in Article IV''s par-value and surveillance regime?',
    'Read the Fund''s practice and legal interpretation against the text: the 1977 surveillance decision, the 1997 capital-account amendment attempt, and the 2012 institutional view each locate the commitment differently.',
    'If the kernel is located at Article VI, this reading inverts into the keynesian_embedded_liberalism sibling; if at Article IV, the sovereignty_defense sibling is the natural terminal; only if at Article VIII does convertibility discipline read as the order''s purpose.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_commitment_location, conceptual, 'Which treaty provision carries the kernel''s operative commitment for this reading.').

omega_variable(
    liberalization_welfare_balance,
    'Does capital-account convertibility produce net welfare gains (growth, risk sharing, discipline) or mainly crisis risk with skewed incidence?',
    'Compare the empirical record: the 1997-98 emerging-market crises, the 2008 funding shock, the Fund''s 2012 institutional view, and the literature on the growth effects of capital-account liberalization.',
    'If net-negative, the authored extractiveness is too low and the constraint computes nearer a snare; if net-positive, the coordination component dominates and it computes nearer a rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(liberalization_welfare_balance, empirical, 'Net welfare sign of convertibility.').

omega_variable(
    beneficiary_incidence,
    'Do the order''s gains accrue to cross-border creditors generally, or specifically to the reserve-issuing state and financial-center intermediaries?',
    'Decompose exorbitant-privilege estimates, net international investment positions, and financial-sector margins across jurisdictions.',
    'Resolution toward the issuer and intermediaries would shift the receipt seat and raise the extraction attributed to the institutional seats; resolution toward creditors broadly supports the authored gain_flow.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence, empirical, 'Where the order''s gains land.').

omega_variable(
    discipline_mechanism_mix,
    'Is the discipline that constrains governments principally market-imposed or administered through Fund conditionality?',
    'Compare borrowing spreads for countries outside Fund programs against conditionality commitments inside them.',
    'If market-imposed, the Fund''s agenda-setter seat is weaker in the derivation and the creditors'' beneficiary seat stronger; if administered, the reverse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(discipline_mechanism_mix, empirical, 'Market versus administered discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bretton_woods_treaty_substrate__neoliberal_convertibility, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bret_tr_t0, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 0, 0.1).
narrative_ontology:measurement(bret_tr_t16, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 16, 0.16).
narrative_ontology:measurement(bret_tr_t32, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 32, 0.24).
narrative_ontology:measurement(bret_tr_t48, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 48, 0.32).
narrative_ontology:measurement(bret_tr_t64, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 64, 0.38).
narrative_ontology:measurement(bret_tr_t80, bretton_woods_treaty_substrate__neoliberal_convertibility, theater_ratio, 80, 0.4).

% Extraction over time
narrative_ontology:measurement(bret_be_t0, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(bret_be_t16, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 16, 0.4).
narrative_ontology:measurement(bret_be_t32, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 32, 0.5).
narrative_ontology:measurement(bret_be_t48, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 48, 0.57).
narrative_ontology:measurement(bret_be_t64, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 64, 0.63).
narrative_ontology:measurement(bret_be_t80, bretton_woods_treaty_substrate__neoliberal_convertibility, base_extractiveness, 80, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(bret_su_t0, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(bret_su_t16, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 16, 0.36).
narrative_ontology:measurement(bret_su_t32, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 32, 0.44).
narrative_ontology:measurement(bret_su_t48, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 48, 0.52).
narrative_ontology:measurement(bret_su_t64, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 64, 0.58).
narrative_ontology:measurement(bret_su_t80, bretton_woods_treaty_substrate__neoliberal_convertibility, suppression_requirement, 80, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bretton_woods_treaty_substrate__neoliberal_convertibility, enforcement_mechanism).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__neoliberal_convertibility, bretton_woods_treaty_substrate__keynesian_embedded_liberalism).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__neoliberal_convertibility, bretton_woods_treaty_substrate__sovereignty_defense).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three constraints. This reading reads the Bretton Woods substrate as a convertibility charter; keynesian_embedded_liberalism reads it as a domestic-policy charter; sovereignty_defense reads it as a monetary-sovereignty charter. Their extractiveness scores diverge because they locate the same arrangement's costs in different seats (finance, labor, states), not because they measure different facts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
