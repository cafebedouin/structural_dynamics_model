% ============================================================================
% CONSTRAINT STORY: nafta_jurisdictional_boundary__capital_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nafta_jurisdictional_boundary__capital_supremacy_reading, []).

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
 *   constraint_id: nafta_jurisdictional_boundary__capital_supremacy_reading
 *   human_readable: NAFTA Jurisdictional Boundary: Capital Supremacy Reading of Treaty Supremacy over Domestic Regulation
 *   domain: international_trade_law/political_economy/regulatory_federalism
 *
 * SUMMARY:
 *   The constraint is the body of trade-agreement obligations that gives
 *   treaty text supremacy over domestic regulatory standards and makes
 *   capital mobility and regulatory harmonization mandatory. Its formal
 *   purpose is reciprocal market access and the reduction of cross-border
 *   uncertainty; its structural effect is to move final authority over labor,
 *   environmental, health, and financial regulation from domestic
 *   legislatures and agencies to treaty commitments, arbitral interpretation,
 *   and state-to-state enforcement. The story traces the arrangement over a
 *   normalized treaty-era interval [0,30], with extraction rising as the
 *   investment and harmonization chapters expand beyond the original tariff
 *   bargain.
 *
 * KEY AGENTS:
 *   - - multinational_capital_holders: Primary beneficiary (powerful/arbitrage) â captures liberalization and harmonization gains
 *   - - investor_state_arbitral_tribunals: Agenda-setter and secondary beneficiary (institutional/arbitrage) â interprets and enforces the treaty's disciplines
 *   - - treaty_party_trade_ministries: Agenda-setter (institutional/constrained) â negotiates and defends the commitments
 *   - - domestic_labor_unions: Payer (organized/constrained) â bears adjustment and standards erosion
 *   - - environmental_regulatory_agencies: Payer (institutional/constrained) â loses jurisdictional authority over standards
 *   - - smallholder_agricultural_producers: Payer (powerless/trapped) â bears import competition and price pressure
 *   - - domestic_legislatures_and_courts: Payer (institutional/constrained) â authority subordinated in covered domains
 *   - - civil_society_organizations: Excluded (organized/constrained) â would object but has no seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nafta_jurisdictional_boundary__capital_supremacy_reading, 0.72).
domain_priors:suppression_score(nafta_jurisdictional_boundary__capital_supremacy_reading, 0.6).
domain_priors:theater_ratio(nafta_jurisdictional_boundary__capital_supremacy_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__capital_supremacy_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__capital_supremacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__capital_supremacy_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nafta_jurisdictional_boundary__capital_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(nafta_jurisdictional_boundary__capital_supremacy_reading, "NAFTA Jurisdictional Boundary: Capital Supremacy Reading of Treaty Supremacy over Domestic Regulation").
narrative_ontology:topic_domain(nafta_jurisdictional_boundary__capital_supremacy_reading, "international_trade_law/political_economy/regulatory_federalism").

domain_priors:requires_active_enforcement(nafta_jurisdictional_boundary__capital_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nafta_jurisdictional_boundary__capital_supremacy_reading, '63972d8b-a0f3-420c-9ef3-6a2eb0fbc255').
narrative_ontology:cs_kernel_codification('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', fixed_text).
narrative_ontology:cs_authority_grounding('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', lineage).
narrative_ontology:cs_interpretation_layer_present('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255').
narrative_ontology:cs_reading_relation('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', nafta_jurisdictional_boundary__embedded_liberalism_reading, coexists_with).
narrative_ontology:cs_reading_relation('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', nafta_jurisdictional_boundary__sovereignty_primacy_reading, forecloses).
narrative_ontology:cs_axiom('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', foundational, treaty_text_supreme_over_domestic_regulation).
narrative_ontology:cs_axiom_status(treaty_text_supreme_over_domestic_regulation, holdable).
narrative_ontology:cs_axiom_grounding('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', treaty_text_supreme_over_domestic_regulation, conventional).
narrative_ontology:cs_axiom('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', foundational, capital_mobility_as_binding_obligation).
narrative_ontology:cs_axiom_status(capital_mobility_as_binding_obligation, holdable).
narrative_ontology:cs_axiom_grounding('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', capital_mobility_as_binding_obligation, instrumental).
narrative_ontology:cs_reference_frame('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', capital_mobility_discipline_framework).
narrative_ontology:cs_drift_state('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', contemporary_policy_space_backlash, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('63972d8b-a0f3-420c-9ef3-6a2eb0fbc255', '').
narrative_ontology:cs_kernel_id(nafta_jurisdictional_boundary__capital_supremacy_reading, nafta_jurisdictional_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__capital_supremacy_reading, multinational_capital_holders).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__capital_supremacy_reading, domestic_labor_unions).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__capital_supremacy_reading, environmental_regulatory_agencies).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__capital_supremacy_reading, smallholder_agricultural_producers).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__capital_supremacy_reading, domestic_legislatures_and_courts).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__capital_supremacy_reading, investor_state_arbitral_tribunals).
narrative_ontology:constraint_vindicates(nafta_jurisdictional_boundary__capital_supremacy_reading, treaty_supremacy_doctrine).
narrative_ontology:constraint_vindicates(nafta_jurisdictional_boundary__capital_supremacy_reading, investor_protection_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and move investable capital across treaty parties. The agreement guarantees establishment, transfer, and compensation for expropriation, so they can shift production or portfolio capital toward the least regulated jurisdiction and claim damages when a domestic rule reduces the value of an investment. Their exit from any single jurisdiction is practical; the treaty makes that mobility legally protected rather than merely economic. Gains from harmonized standards and from regulatory competition accrue to them.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, multinational_capital_holders, beneficiary,
    powerful, generational, arbitrage, global).

% Hear investor claims against states and interpret the treaty's investment and harmonization obligations. They do not write the text, but their case law determines how far domestic standards must yield, and their awards can transfer public funds to investors. Arbitrators move between the roles of adjudicator, counsel, and expert, so the interpretive community and the professional market overlap. Their awards are enforced through treaty mechanisms and the threat of noncompliance.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, investor_state_arbitral_tribunals, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(nafta_jurisdictional_boundary__capital_supremacy_reading, investor_state_arbitral_tribunals, beneficiary).

% Negotiate, sign, and defend the agreement, host its secretariat and dispute machinery, and bring state-to-state complaints. They are accountable to domestic electorates for market access and for the regulatory constraints the treaty imposes. Exit means withdrawal or renegotiation, both politically and economically costly; they normally work within the agreement and seek side letters, reservations, or interpretative guidance rather than leaving.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, treaty_party_trade_ministries, agenda_setter,
    institutional, generational, constrained, national).

% Represent workers whose wages, bargaining power, and safety standards are exposed to capital relocation and to harmonization downward. They can participate in labor-side mechanisms and domestic politics, but they have no standing before the primary investment tribunal. Their exit from the constraint is not personal mobility but political defeat or emigration; they bear adjustment costs directly.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, domestic_labor_unions, payer,
    organized, biographical, constrained, national).

% Administer environmental statutes that can be challenged as expropriation, non-tariff barriers, or discriminatory measures. A regulation that raises costs for investors may trigger a claim for compensation or a state-to-state complaint, so agencies face a legal burden to justify standards in treaty terms. They cannot withdraw the treaty; they can defend rules, narrow them, or delay them. Their jurisdictional authority is displaced upward when a tribunal reviews their decisions.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, environmental_regulatory_agencies, payer,
    institutional, generational, constrained, national).

% Compete with imported agricultural goods under liberalized terms and depend on local land, water, and credit. They cannot relocate their land or move across borders cheaply, and they have little access to the arbitral or negotiating machinery. The treaty's market-access rules and sanitary standards shape their prices and their livelihoods; they bear adjustment costs as producers and as consumers.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, smallholder_agricultural_producers, payer,
    powerless, biographical, trapped, national).

% Enact and adjudicate the domestic rules that the treaty disciplines. Legislatures may find their statutes reviewed for treaty consistency, and courts may be displaced by arbitral jurisdiction or asked to enforce awards. Their authority is not eliminated but subordinated in the covered domain; exit from the treaty is a national decision they do not control alone.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, domestic_legislatures_and_courts, payer,
    institutional, generational, constrained, national).

% Represent labor, environmental, public-health, and consumer constituencies outside the formal negotiating and dispute structures. They can lobby, litigate, and protest, but they are not seated at the arbitral table and have limited access to documents. They would raise standards erosion and democratic accountability concerns if admitted; their absence is maintained by standing rules and confidentiality practices.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__capital_supremacy_reading, civil_society_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nafta_jurisdictional_boundary__capital_supremacy_reading, multinational_capital_holders).
narrative_ontology:fixing_cost_class(nafta_jurisdictional_boundary__capital_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes reciprocal market access, non-discrimination, and a common investment rule-set across treaty parties, substituting adjudication and negotiated rules for retaliatory tariff escalation and expropriation risk.
% TRANSFER_FUNCTION: Moves regulatory jurisdiction from domestic legislatures, courts, and agencies to treaty commitments and arbitral panels; moves liberalization gains and harmonization benefits to mobile capital holders; and shifts compliance costs, adjustment burdens, and standards erosion onto labor, environmental regulators, and smallholder producers.
% ABSENT_VOICES: Civil-society organizations representing labor, environmental, public-health, and consumer constituencies are outside the negotiating and dispute structures; affected publics in non-party states and future generations have no standing at all. They would argue that standards are being disciplined without reciprocal protection and that the treaty operates as an executive instrument rather than a democratic one. Their absence is maintained by standing rules, confidentiality, and the cost of participation.
% DISAPPEARANCE_RATIONALE: If the treaty obligations and their enforcement vanished overnight, tariffs and investment rules would be renegotiated bilaterally, arbitration claims would lapse, domestic agencies would regain final authority over standards, and capital would reprice for political risk. The arrangements the stakeholders depend on would reorganize; the underlying gains from trade would not vanish but would be re-secured through other institutions.
% FOUNDING_PROBLEM: Interwar and post-war fragmentation: discriminatory tariffs, competitive devaluation, and expropriation risk made cross-border trade and investment unreliable; treaty parties sought credible commitments against beggar-thy-neighbor policy.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians and trade economists outside the benefiting parties attest the interwar coordination problem and the gains from trade; labor federations, environmental organizations, UNCTAD, and human-rights bodies attest that capital-mobility and harmonization obligations exceed the market-access problem and that the original rationale now serves to justify regulatory displacement. No single source attests both the origin and the contemporary scope.
narrative_ontology:disappearance_verdict(nafta_jurisdictional_boundary__capital_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(nafta_jurisdictional_boundary__capital_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nafta_jurisdictional_boundary__capital_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nafta_jurisdictional_boundary__capital_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nafta_jurisdictional_boundary__capital_supremacy_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nafta_jurisdictional_boundary__capital_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nafta_jurisdictional_boundary__capital_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nafta_jurisdictional_boundary__capital_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.72: the obligations transfer regulatory authority and expose public budgets to compensation claims while the gains from liberalization concentrate in mobile capital. Suppression is 0.60: enforcement is legal rather than physical, but the credible threat of awards, retaliation, and capital flight narrows policy options. Theater is 0.40: formal dispute settlement handles few cases compared with the anticipatory discipline exercised through the threat of claims, so the visible machinery is partly performative. Accessibility collapse is 0.55: withdrawal and renegotiation remain legal but are costly and collective-action constrained. Resistance is 0.62: recurring renegotiation demands, ISDS withdrawal, and labor/environmental mobilization. The interval is a normalized time axis, not calendar years; all measurements share one grid so no metric is sampled at a point where another is missing. Gain flow names multinational_capital_holders because the story establishes that liberalization rents and harmonization benefits accrue there; fixing cost is prohibitive because renegotiation is multilateral, withdrawal is costly, and the beneficiaries are organized around maintenance.
 *
 * PERSPECTIVAL GAP:
 *   From the treaty-party trade ministry and arbitral seats, the arrangement is a rule-based coordination system that constrains arbitrary regulation and protects expectations. From the environmental agency, labor union, smallholder, and legislature seats, the same rules appear as externally imposed discipline with no reciprocal protection. The engine computes per-seat classifications from power, exit options, and role; the gap widens with fixed-asset dependence and narrows with exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Mobile capital holders are the declared beneficiaries: they collect the liberalization rents, have arbitrage-grade exit, and are not the targets of the harmonization obligations. Labor unions, environmental agencies, smallholders, and domestic legislatures are the declared targets: they bear adjustment costs, standards erosion, or jurisdictional displacement, and their exit is constrained by fixed assets, political accountability, or legal standing rules. Arbitral tribunals sit near the beneficiary end through their interpretive authority and professional interest, but they are agenda-setters rather than named beneficiaries in base_properties. Trade ministries are administrators with mixed position: they serve the treaty but are politically exposed to its costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was reciprocal market access and non-discrimination; the machinery now extends to investment protection, regulatory harmonization, and compensation for domestic regulation. Whether that extension is a live solution to a still-present problem or an atrophied mandate is contested: defenders point to continuing protectionist risk and credible commitment; critics point to the absence of a market-access justification for many investment and harmonization obligations. The mismatch consumer reads founding_problem_status (contested) against disappearance_verdict (world_rearranges), which does not by itself flag a zombie; the omega variables carry the open question. The theater ratio is moderate, not high: formal adjudication is real but sparse, while the anticipatory discipline is the main channel.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the nafta_jurisdictional_boundary kernel; which reading is it, and where would a sibling reading change the structure?',
    'Compare against the embedded_liberalism_reading and sovereignty_primacy_reading constraint stories authored from the same treaty text; the readings are distinguished by their victim sets, directionality, and epsilon values, not by different facts.',
    'If the kernel is better read under embedded liberalism, domestic labor and environmental standards move from victim to coordinated beneficiary and extraction drops; if under sovereignty primacy, treaty authority is subordinate and the arbitral agenda-setter loses jurisdiction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-frame omega: the constraint is the capital_supremacy_reading of the NAFTA jurisdictional-boundary kernel.').

omega_variable(
    kernel_framing_text_vs_interpretive_practice,
    'Is the commitment kernel the treaty text as written, or the treaty as operationalized by arbitral interpretation and domestic implementing legislation?',
    'Compare outcomes under textual interpretation against outcomes under the tribunal-generated corpus; examine whether the text alone would produce the observed regulatory discipline without the interpretive gloss.',
    'Under the text-as-kernel framing, authority_grounding is lineage and interpretation_layer_present is true; under the practice-as-kernel framing, authority_grounding shifts toward extraction and the reading''s extraction estimate rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_text_vs_interpretive_practice, conceptual, 'Under-determination of whether the kernel is the text or the interpretive practice.').

omega_variable(
    capital_mobility_separability,
    'Are capital-mobility and regulatory-harmonization obligations structurally necessary to the market-access coordination function, or are they separable riders?',
    'Cross-jurisdiction comparison between agreements with comparable market access but weaker investment and harmonization chapters, and analysis of whether dispute outcomes change when capital provisions are carved out.',
    'If separable, the extraction attributed to coordination is genuinely extractive overhead and the case for renegotiation strengthens; if inseparable, part of the extraction is the price of credible commitment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capital_mobility_separability, empirical, 'Whether capital mobility is part of the coordination core or an extractive rider.').

omega_variable(
    regulatory_chill_vs_formal_discipline,
    'Does the treaty''s discipline operate mainly through formal arbitral awards and trade retaliation, or through anticipatory regulatory chill?',
    'Measure regulatory output after credible threats and awards, not only after final judgments; interview regulators about their anticipation of claims; compare standards in sectors with and without credible claims.',
    'If chill dominates, the measured suppression is understated by the low number of formal cases and the theater ratio is higher; if formal discipline dominates, the tribunal record is the right measure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulatory_chill_vs_formal_discipline, empirical, 'Formal enforcement versus anticipatory chilling as the extraction channel.').

omega_variable(
    compensation_legitimacy,
    'Is investor-state compensation an internalization of genuine regulatory costs imposed on investors, or a transfer of regulatory risk from capital to the public?',
    'Case-by-case comparison of awards against actual investment-backed expectations and the public interest at stake; counterfactual analysis of whether the regulation would have been enacted without the claim.',
    'If the latter, the arbitral seat is a net beneficiary of extraction rather than a neutral adjudicator, and effective extraction rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(compensation_legitimacy, preference, 'Whether investor-state compensation is cost internalization or risk transfer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nafta_jurisdictional_boundary__capital_supremacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(naft_tr_t0, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(naft_tr_t5, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(naft_tr_t10, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(naft_tr_t15, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 15, 0.32).
narrative_ontology:measurement(naft_tr_t20, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 20, 0.35).
narrative_ontology:measurement(naft_tr_t25, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 25, 0.38).
narrative_ontology:measurement(naft_tr_t30, nafta_jurisdictional_boundary__capital_supremacy_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(naft_be_t0, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(naft_be_t5, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 5, 0.54).
narrative_ontology:measurement(naft_be_t10, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 10, 0.59).
narrative_ontology:measurement(naft_be_t15, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 15, 0.63).
narrative_ontology:measurement(naft_be_t20, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 20, 0.67).
narrative_ontology:measurement(naft_be_t25, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 25, 0.7).
narrative_ontology:measurement(naft_be_t30, nafta_jurisdictional_boundary__capital_supremacy_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(naft_su_t0, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(naft_su_t5, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 5, 0.42).
narrative_ontology:measurement(naft_su_t10, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 10, 0.47).
narrative_ontology:measurement(naft_su_t15, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 15, 0.51).
narrative_ontology:measurement(naft_su_t20, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(naft_su_t25, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(naft_su_t30, nafta_jurisdictional_boundary__capital_supremacy_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nafta_jurisdictional_boundary__capital_supremacy_reading, resource_allocation).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__capital_supremacy_reading, nafta_jurisdictional_boundary__embedded_liberalism_reading).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__capital_supremacy_reading, nafta_jurisdictional_boundary__sovereignty_primacy_reading).

% DUAL FORMULATION NOTE:
% The NAFTA jurisdictional-boundary kernel is decomposed into three readings: capital supremacy, embedded liberalism, and sovereignty primacy. They share a kernel but instantiate different constraints: the capital-supremacy reading has the highest epsilon and places domestic labor/environmental standards in the victim set; the embedded-liberalism reading treats policy space as compatible with treaty obligations and has lower epsilon; the sovereignty-primacy reading subordinates treaty authority to domestic law and has the lowest treaty-derived extraction. Linking them allows contamination analysis across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
