% ============================================================================
% CONSTRAINT STORY: bretton_woods_treaty_substrate__keynesian_embedded_liberalism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bretton_woods_treaty_substrate__keynesian_embedded_liberalism, []).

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
 *   constraint_id: bretton_woods_treaty_substrate__keynesian_embedded_liberalism
 *   human_readable: Bretton Woods Capital Controls and the Embedded-Liberal Compromise
 *   domain: international political economy / monetary history / institutional design
 *
 * SUMMARY:
 *   The Bretton Woods Articles of Agreement (1944) fixed par values, made the
 *   dollar convertible into gold for foreign monetary authorities, created
 *   the International Monetary Fund, and left capital controls lawful
 *   (Article VI) while committing members to convertibility for
 *   current-account payments (Article VIII, after the transition). This is
 *   the embedded-liberalism reading (Ruggie, Block, Helleiner): the
 *   capital-control component is not an anomaly or a tolerated deviation but
 *   the load-bearing element that reconciled multilateral liberalization of
 *   trade and payments with domestic welfare-state autonomy. Structurally it
 *   asserts that international finance is the constrained party, that
 *   national governments are the beneficiaries, and that capital controls are
 *   legitimate policy instruments rather than violations. It is one reading
 *   of the kernel bretton_woods_treaty_substrate: the
 *   neoliberal_convertibility reading relocates the binding constraint onto
 *   government intervention, and the sovereignty_defense reading relocates it
 *   onto external monetary discipline. The interval 0..27 maps to 1944-1971,
 *   the par-value era, ending with the suspension of gold convertibility; the
 *   measurement grid 0, 5, 9, 14, 18, 23, 27 corresponds to 1944, 1949, 1953,
 *   1958, 1962, 1967, 1971.
 *
 * KEY AGENTS:
 *   - us_treasury: Agenda setter and reserve issuer (institutional/arbitrage) - administers the dollar standard, captures seigniorage, alone able to suspend convertibility
 *   - imf_management: Agenda setter (institutional/constrained) - administers par values, concurs in parity changes, lends short-term exchange
 *   - uk_treasury: Payer and secondary agenda setter (institutional/constrained) - defends an overvalued sterling parity, bears adjustment
 *   - international_finance: Primary target (powerful/constrained) - restricted by exchange licensing and capital controls
 *   - national_governments: Primary beneficiary (institutional/constrained) - receives domestic policy space
 *   - domestic_wage_earners: Beneficiary (organized/constrained) - protected domestic circuit for wage bargaining
 *   - deficit_country_populations: Target (powerless/trapped) - bear deflationary adjustment
 *   - primary_commodity_exporters: Cost-bearer without voice (powerless/trapped) - small quotas, no parity decision power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 0.55).
domain_priors:suppression_score(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 0.62).
domain_priors:theater_ratio(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, extractiveness, 0.55).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, tangled_rope).
narrative_ontology:human_readable(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, "Bretton Woods Capital Controls and the Embedded-Liberal Compromise").
narrative_ontology:topic_domain(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, "international political economy / monetary history / institutional design").

domain_priors:requires_active_enforcement(bretton_woods_treaty_substrate__keynesian_embedded_liberalism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 'c239023b-3f80-40a0-b20e-3504344dff9c').
narrative_ontology:cs_kernel_codification('c239023b-3f80-40a0-b20e-3504344dff9c', formalized).
narrative_ontology:cs_authority_grounding('c239023b-3f80-40a0-b20e-3504344dff9c', lineage).
narrative_ontology:cs_interpretation_layer_present('c239023b-3f80-40a0-b20e-3504344dff9c').
narrative_ontology:cs_reading_relation('c239023b-3f80-40a0-b20e-3504344dff9c', bretton_woods_treaty_substrate__neoliberal_convertibility, coexists_with).
narrative_ontology:cs_reading_relation('c239023b-3f80-40a0-b20e-3504344dff9c', bretton_woods_treaty_substrate__sovereignty_defense, influences).
narrative_ontology:cs_axiom('c239023b-3f80-40a0-b20e-3504344dff9c', foundational, capital_controls_are_legitimate_policy_instruments).
narrative_ontology:cs_axiom_status(capital_controls_are_legitimate_policy_instruments, holdable).
narrative_ontology:cs_axiom_grounding('c239023b-3f80-40a0-b20e-3504344dff9c', capital_controls_are_legitimate_policy_instruments, instrumental).
narrative_ontology:cs_axiom('c239023b-3f80-40a0-b20e-3504344dff9c', secondary, par_value_commitment_is_compatible_with_domestic_autonomy).
narrative_ontology:cs_axiom_status(par_value_commitment_is_compatible_with_domestic_autonomy, overridden).
narrative_ontology:cs_axiom_grounding('c239023b-3f80-40a0-b20e-3504344dff9c', par_value_commitment_is_compatible_with_domestic_autonomy, conventional).
narrative_ontology:cs_reference_frame('c239023b-3f80-40a0-b20e-3504344dff9c', domestic_policy_space_primacy).
narrative_ontology:cs_drift_state('c239023b-3f80-40a0-b20e-3504344dff9c', post_convertibility_globalization, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('c239023b-3f80-40a0-b20e-3504344dff9c', '').
narrative_ontology:cs_kernel_id(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, bretton_woods_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, national_governments).
narrative_ontology:constraint_beneficiary(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, domestic_wage_earners).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, international_finance).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, deficit_country_populations).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, primary_commodity_exporters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, uk_treasury).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiated the fund design at Bretton Woods against the UK delegation and administers the dollar as the system's reserve and intervention currency. Its liabilities are other countries' reserves, so it can finance deficits in its own money, and it alone can suspend gold convertibility. Backs the par-value rules publicly while its deficit financing supplies world liquidity, and it resisted the symmetric-adjustment proposals that would have constrained it.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, us_treasury, agenda_setter,
    institutional, generational, arbitrage, global).

% Administers par values, concurs in parity changes, and lends short-term foreign exchange to members in deficit. Lending is capped by quota subscriptions, surveillance is consultative, and weighted voting gives the largest subscriber effective veto power. Depends on member governments for resources and on the US for major decisions.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, imf_management, agenda_setter,
    institutional, generational, constrained, global).

% Holds sterling as a second reserve currency while running chronic balance-of-payments deficits and carrying large sterling liabilities. Keynes represented it at Bretton Woods and lost the bancor and symmetric-adjustment proposals; the resulting rules require it to defend an overvalued parity, borrow Fund credit, and deflate. It devalued in 1949 and 1967 and faces the choice between abandoning the sterling area and floating.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, uk_treasury, payer,
    institutional, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, uk_treasury, agenda_setter).

% Banks, merchant houses, and private holders of foreign exchange whose cross-border lending and portfolio shifts require exchange-control licenses and are taxed or blocked. Moves funds through the growing offshore dollar circuit as controls leak, and lobbies for convertibility. Its profits depend on the width of the permitted channels.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, international_finance, payer,
    powerful, biographical, constrained, global).

% Governments of member states that can run domestic fiscal and employment policy without immediately facing a payments crisis, because outflows are restricted and short-term credit is available. Their room is bounded by par-value obligations and by the adjustment burden that falls on deficit members.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, national_governments, beneficiary,
    institutional, generational, constrained, national).

% Workers and their unions in the industrial member states, who face capital flight less directly than under a gold standard and can bargain over wages inside a protected domestic financial circuit. Their protection narrows in deficit countries, where defending the parity brings credit restraint, incomes policy, and unemployment.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, domestic_wage_earners, beneficiary,
    organized, biographical, constrained, national).

% Residents of countries in persistent deficit whose governments must deflate once reserves and Fund credit run out. They carry the adjustment through unemployment, budget cuts, and lower consumption, while surplus countries face no comparable obligation to expand.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, deficit_country_populations, payer,
    powerless, biographical, trapped, national).

% Colonial and independent commodity-exporting countries whose export earnings are unstable and whose quotas are small. They have no voice in parity decisions that set the price of their exports, and the price-stabilization proposals raised by Indian and Latin American delegations were not adopted. They are heard in the conference record but not in the governance.
narrative_ontology:constraint_stakeholder(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, primary_commodity_exporters, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, primary_commodity_exporters, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, national_governments).
narrative_ontology:fixing_cost_class(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common rule for exchange rates, payments, and short-term liquidity after the interwar breakdown, so that trade and current-account payments can be multilateralized through the dollar and the Fund while governments keep room to run domestic employment policy behind capital controls.
% TRANSFER_FUNCTION: Moves foregone cross-border capital mobility and its returns from private financiers to national governments; allocates the burden of balance-of-payments adjustment from surplus-currency countries (under no obligation to adjust) to deficit countries and their populations; and channels short-term foreign exchange from quota pools and US deficits to deficit members. In the other direction, the dollar's reserve role moves borrowing capacity and seigniorage to the US Treasury.
% ABSENT_VOICES: Colonial and commodity-exporting economies had no meaningful seat and got no mechanism for stabilizing export earnings; Keynes's bancor and symmetric adjustment were defeated in the US-UK negotiation; the Soviet Union signed and withdrew; wage earners and left parties in deficit countries would have objected to the deflationary obligations but were represented only through their governments.
% DISAPPEARANCE_RATIONALE: If the capital-control regime and the par-value system vanished (as they did between 1968 and 1973), private capital markets reprice sovereign risk, exchange rates float or are defended with reserves and interest rates, domestic monetary policy becomes bounded by capital mobility, and the Fund shifts from par-value administrator to crisis lender and conditionality enforcer. Governments lose the policy space the arrangement secured and gain access to international finance.
% FOUNDING_PROBLEM: Interwar monetary disorder: gold-standard deflation, competitive devaluation, hot-money flows, and capital flight that punished countries pursuing domestic employment and recovery policy, together with the collapse of multilateral trade and payments.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting governments by economic historians and Keynesian political economists (Helleiner, Block, Ruggie) and, in part, by the Fund itself: its 2012 institutional view accepts capital-flow-management measures in specified circumstances, conceding the policy-space problem this reading names. The 1997-98 Asian crisis and 2008 crisis are cited as instances. Partisans of the convertibility reading dispute the diagnosis and attribute interwar disorder to tariff and monetary-policy errors rather than hot money.
narrative_ontology:disappearance_verdict(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, world_rearranges).
narrative_ontology:founding_problem_status(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 'none', 1).
narrative_ontology:epsilon_provenance(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bretton_woods_treaty_substrate__keynesian_embedded_liberalism_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bretton_woods_treaty_substrate__keynesian_embedded_liberalism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the arrangement's actual operation, independently of the claimed type. Extractiveness rises from 0.28 to 0.55: the designed controls were mostly latent at the outset, and what grew over the era was the adjustment discipline borne by deficit countries and their wage earners as capital markets re-opened and controls leaked (the offshore dollar circuit from 1957, European convertibility in 1958). Suppression rises from 0.35 to 0.62 because defending parities required ever more exchange licensing, interest-rate defense, and incomes policy against a capital market that was learning to test them; suppression is a raw structural property and is not scaled by scope. Theater rises from 0.10 to 0.45: the 'adjustable' peg became increasingly performative, with parities defended for prestige and reserve-currency politics while adjustment was postponed, until the gold window was in substance a fiction before it was formally closed. Accessibility collapse (0.48) and resistance (0.55) are moderate: alternatives (floating rates, capital mobility, the bancor) were always visible and partly practiced (Canada floated 1950-62), and capital holders, surplus countries, and deficit populations resisted different parts of the arrangement. All three series share one seven-point grid so no metric is sampled at a time point where another is absent.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. From the US Treasury's seat the arrangement is largely subsidy: the dollar's reserve role supplies liquidity, borrowing capacity, and seigniorage, and its exit option (suspending convertibility) is a luxury no other seat holds. From the UK Treasury's seat the same arrangement is discipline: it must defend an overvalued parity, borrow, deflate, and devalue. From international finance's seat it is coercion: exchange controls on every transfer. From deficit-country populations' seat it is a trap: adjustment falls on them once reserves run out, while surplus countries are under no obligation to expand. The engine computes these per-seat classifications from power, exit options, and the beneficiary/victim declarations; the claimed type does not adjudicate between seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations are the structural source of directionality. national_governments and domestic_wage_earners are beneficiaries: the constraint subsidizes their policy space by restricting outflows and supplying short-term credit. international_finance is a target: its cross-border transfers are licensed, restricted, and taxed. deficit_country_populations are targets: they bear deflation once reserves and credit run out. primary_commodity_exporters are cost-bearers without voice: small quotas, no parity decision power, unstable export earnings. The US Treasury sits near the beneficiary end despite being an agenda setter because its exit option is arbitrage-grade; the UK Treasury sits nearer the target end despite being an agenda setter because sterling liabilities constrain it. No directionality overrides are authored: the derivation from role plus exit options already distinguishes these seats, and an override keyed on a power atom would blur institutional seats that are structurally opposed (the US and UK Treasuries share the institutional atom but sit on opposite sides).
 *
 * MANDATROPHY ANALYSIS:
 *   The par-value mandate is dead: the par-value system was terminated by the 1976 Jamaica amendments (effective 1978) and the adjustable peg no longer exists. What persists is Article VI's permission for capital controls and the Fund's surveillance and lending apparatus, whose mandate has shifted toward crisis lending and conditionality. The classification prevents two misreadings. First, it prevents reading the regime as pure extraction: there was a real coordination function (multilateral payments, a workable exchange-rate rule, short-term liquidity), and the beneficiaries are governments and wage earners, not a narrow rentier clique. Second, it prevents reading it as pure coordination: the arrangement imposed asymmetric adjustment on deficit countries and forcibly restricted capital holders, and it required active enforcement. The tangled_rope claim records both. The R5 interview records the split this reading asserts: the par-value mandate is dead while the founding problem (policy space under capital mobility) is claimed live, with disappearance_verdict world_rearranges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_relocation,
    'Is the Bretton Woods constraint binding primarily on private capital (this reading), on government intervention (neoliberal_convertibility), or on external monetary discipline (sovereignty_defense)?',
    'Compare the three readings side by side against the treaty text (Articles VI and VIII), the negotiating record (Keynes''s bancor and symmetric-adjustment proposals), and the Fund''s practice in each period.',
    'The beneficiary and victim sets invert between readings. Here international finance pays and governments benefit; under neoliberal_convertibility governments are the constrained party and capital holders the beneficiaries. Claimed type and directionality follow the reading, so the same treaty yields different classifications.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_relocation, conceptual, 'Reading-relative placement of the binding constraint in the Bretton Woods kernel').

omega_variable(
    capital_control_legitimacy_under_articles,
    'Are capital controls a legitimate exercise of Article VI, or a derogation from the convertibility obligation?',
    'Legal analysis of the Articles and Fund interpretation, the Fund''s 2012 institutional view, OECD and EU codes, and the historical practice of 1944-1971 versus the post-1973 order.',
    'If controls are derogations, international finance is not a constrained party but a right-holder denied, and the arrangement reads as repressive rather than protective; if legitimate, this reading''s beneficiary/victim structure holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capital_control_legitimacy_under_articles, preference, 'Legitimacy of capital controls under the Articles of Agreement').

omega_variable(
    adjustment_burden_asymmetry,
    'Did the par-value system genuinely protect deficit-country policy space, or did it impose deflation on them while surplus countries adjusted not at all?',
    'Examine Fund programs, the 1949 and 1967 sterling devaluations, and reserve-currency behavior; measure whether deficit members deflated, restricted imports, or borrowed while surplus members revalued or expanded.',
    'If adjustment was asymmetric, the constraint''s cost to deficit populations is high and the coordination claim is only partial; if symmetric, the cost is low and the reading moves closer to pure coordination.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(adjustment_burden_asymmetry, empirical, 'Symmetry of adjustment under the par-value system').

omega_variable(
    trilemma_naturalness,
    'Is the capital-control regime a policy choice, or the only feasible configuration given the impossible trinity of a fixed rate, open capital, and independent monetary policy?',
    'Compare countries that floated with open capital (Canada 1950-62), floated with controls (UK after 1972), and pegged with controls; check whether any sustained all three.',
    'If the trilemma is a genuine natural limit, part of this constraint is a logical mountain with zero degrees of freedom and only the residual allocation is political; if not, the whole configuration is constructed and contestable.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(trilemma_naturalness, conceptual, 'Whether the trilemma makes part of this constraint a natural limit').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bret_tr_t0, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 0, 0.1).
narrative_ontology:measurement(bret_tr_t5, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 5, 0.14).
narrative_ontology:measurement(bret_tr_t9, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 9, 0.18).
narrative_ontology:measurement(bret_tr_t14, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 14, 0.24).
narrative_ontology:measurement(bret_tr_t18, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 18, 0.31).
narrative_ontology:measurement(bret_tr_t23, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 23, 0.38).
narrative_ontology:measurement(bret_tr_t27, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, theater_ratio, 27, 0.45).

% Extraction over time
narrative_ontology:measurement(bret_be_t0, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(bret_be_t5, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 5, 0.33).
narrative_ontology:measurement(bret_be_t9, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 9, 0.37).
narrative_ontology:measurement(bret_be_t14, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 14, 0.43).
narrative_ontology:measurement(bret_be_t18, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(bret_be_t23, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 23, 0.52).
narrative_ontology:measurement(bret_be_t27, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, base_extractiveness, 27, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bret_su_t0, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(bret_su_t5, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 5, 0.42).
narrative_ontology:measurement(bret_su_t9, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 9, 0.45).
narrative_ontology:measurement(bret_su_t14, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 14, 0.5).
narrative_ontology:measurement(bret_su_t18, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 18, 0.55).
narrative_ontology:measurement(bret_su_t23, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 23, 0.59).
narrative_ontology:measurement(bret_su_t27, bretton_woods_treaty_substrate__keynesian_embedded_liberalism, suppression_requirement, 27, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, enforcement_mechanism).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, bretton_woods_treaty_substrate__neoliberal_convertibility).
narrative_ontology:affects_constraint(bretton_woods_treaty_substrate__keynesian_embedded_liberalism, bretton_woods_treaty_substrate__sovereignty_defense).

% DUAL FORMULATION NOTE:
% The Bretton Woods kernel decomposes into three readings. This reading (keynesian_embedded_liberalism) treats capital controls as the load-bearing legitimate instrument protecting domestic policy space; neoliberal_convertibility treats the same text as a machine for disciplining governments and enabling capital markets; sovereignty_defense treats it as a constraint on external monetary discipline serving national monetary sovereignty. Each reading keeps a stable extractiveness over the same referent - the standing Bretton Woods arrangement under contest - and the values differ because what the constraint governs is read differently: from finance's seat the arrangement restricts heavily, from governments' seat it subsidizes. They are linked rather than merged so that no single story averages across readings (epsilon-invariance).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
