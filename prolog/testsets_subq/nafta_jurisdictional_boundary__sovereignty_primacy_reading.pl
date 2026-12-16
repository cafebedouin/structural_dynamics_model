% ============================================================================
% CONSTRAINT STORY: nafta_jurisdictional_boundary__sovereignty_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nafta_jurisdictional_boundary__sovereignty_primacy_reading, []).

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
 *   constraint_id: nafta_jurisdictional_boundary__sovereignty_primacy_reading
 *   human_readable: NAFTA/USMCA Jurisdictional Boundary as Subordinate Treaty Coordination (Sovereignty-Primacy Reading)
 *   domain: international_trade_law/political_economy/regulatory_federalism
 *
 * SUMMARY:
 *   The NAFTA/USMCA jurisdictional boundary is the standing
 *   text-and-institutions commitment governing whether trade obligations
 *   displace domestic regulatory standards. This file instantiates the
 *   sovereignty-primacy reading: the treaty coordinates (tariff bindings,
 *   rules of origin, customs, mutual recognition where negotiated) but its
 *   obligations enter the compliance-cost set rather than overriding the
 *   domestic legal order, and agencies retain full jurisdiction over labor,
 *   environmental, and health standards within their territory. Authored
 *   honestly against the record, that reading is not pure coordination:
 *   investor-state arbitration gave a private class direct standing against
 *   states with no corresponding investor obligations, dozens of regulatory
 *   measures were challenged, and the labor and environmental provisions
 *   produced findings of breach without remedies. The claimed type is
 *   tangled_rope and the metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - national_regulatory_agencies: administer domestic standards, defend measures, retain day-to-day jurisdiction
 *   - trade_ministry_negotiators: draft and defend the boundary; control reservations and interpretive statements
 *   - foreign_investor_claimants: hold direct standing against states; collect awards and settlement leverage
 *   - investment_arbitration_bar: staffs tribunals; collects fees independent of outcome
 *   - exporting_industries: receive market access and rules-of-origin protection; do not bear ISDS costs
 *   - subnational_governments: respondents without consent or voice; pay defense and damages
 *   - taxpayers_in_respondent_jurisdictions: fund defense, awards, settlements; cannot intervene
 *   - labor_organizations: no private standing; bear the enforcement gap
 *   - frontline_environmental_communities: amicus only; bear the consequences of chilled measures
 *   - domestic_constitutional_courts: adjudicate the boundary under domestic constitutional rules
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 0.32).
domain_priors:suppression_score(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 0.28).
domain_priors:theater_ratio(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__sovereignty_primacy_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__sovereignty_primacy_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__sovereignty_primacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nafta_jurisdictional_boundary__sovereignty_primacy_reading, tangled_rope).
narrative_ontology:human_readable(nafta_jurisdictional_boundary__sovereignty_primacy_reading, "NAFTA/USMCA Jurisdictional Boundary as Subordinate Treaty Coordination (Sovereignty-Primacy Reading)").
narrative_ontology:topic_domain(nafta_jurisdictional_boundary__sovereignty_primacy_reading, "international_trade_law/political_economy/regulatory_federalism").

domain_priors:requires_active_enforcement(nafta_jurisdictional_boundary__sovereignty_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 'b6f74e31-04b4-45a9-844c-45706675d2d1').
narrative_ontology:cs_kernel_codification('b6f74e31-04b4-45a9-844c-45706675d2d1', fixed_text).
narrative_ontology:cs_authority_grounding('b6f74e31-04b4-45a9-844c-45706675d2d1', distributed).
narrative_ontology:cs_reading_relation('b6f74e31-04b4-45a9-844c-45706675d2d1', nafta_jurisdictional_boundary__capital_supremacy_reading, coexists_with).
narrative_ontology:cs_reading_relation('b6f74e31-04b4-45a9-844c-45706675d2d1', nafta_jurisdictional_boundary__embedded_liberalism_reading, influences).
narrative_ontology:cs_axiom('b6f74e31-04b4-45a9-844c-45706675d2d1', foundational, domestic_legal_order_is_operative_standard).
narrative_ontology:cs_axiom_status(domestic_legal_order_is_operative_standard, holdable).
narrative_ontology:cs_axiom_grounding('b6f74e31-04b4-45a9-844c-45706675d2d1', domestic_legal_order_is_operative_standard, conventional).
narrative_ontology:cs_axiom('b6f74e31-04b4-45a9-844c-45706675d2d1', foundational, regulatory_jurisdiction_retained_absent_explicit_delegation).
narrative_ontology:cs_axiom_status(regulatory_jurisdiction_retained_absent_explicit_delegation, holdable).
narrative_ontology:cs_axiom_grounding('b6f74e31-04b4-45a9-844c-45706675d2d1', regulatory_jurisdiction_retained_absent_explicit_delegation, deontological).
narrative_ontology:cs_axiom('b6f74e31-04b4-45a9-844c-45706675d2d1', secondary, investor_standing_is_procedural_not_jurisdictional).
narrative_ontology:cs_axiom_status(investor_standing_is_procedural_not_jurisdictional, holdable).
narrative_ontology:cs_axiom_grounding('b6f74e31-04b4-45a9-844c-45706675d2d1', investor_standing_is_procedural_not_jurisdictional, conventional).
narrative_ontology:cs_axiom('b6f74e31-04b4-45a9-844c-45706675d2d1', secondary, calvo_doctrine_barring_foreign_diplomatic_protection).
narrative_ontology:cs_axiom_status(calvo_doctrine_barring_foreign_diplomatic_protection, overridden).
narrative_ontology:cs_axiom_grounding('b6f74e31-04b4-45a9-844c-45706675d2d1', calvo_doctrine_barring_foreign_diplomatic_protection, conventional).
narrative_ontology:cs_reference_frame('b6f74e31-04b4-45a9-844c-45706675d2d1', domestic_regulatory_primacy).
narrative_ontology:cs_drift_state('b6f74e31-04b4-45a9-844c-45706675d2d1', contemporary_post_isds_boom, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b6f74e31-04b4-45a9-844c-45706675d2d1', '').
narrative_ontology:cs_kernel_id(nafta_jurisdictional_boundary__sovereignty_primacy_reading, nafta_jurisdictional_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__sovereignty_primacy_reading, exporting_industries).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__sovereignty_primacy_reading, foreign_investor_claimants).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__sovereignty_primacy_reading, investment_arbitration_bar).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__sovereignty_primacy_reading, subnational_governments).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__sovereignty_primacy_reading, taxpayers_in_respondent_jurisdictions).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__sovereignty_primacy_reading, labor_organizations).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__sovereignty_primacy_reading, frontline_environmental_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer labor, environmental, and health standards inside their own territory: they set permit conditions, inspect, and enforce. Any measure they adopt can be defended in an international tribunal, so their rulemakings are reviewed by treaty standards as well as by statute. Their day-to-day jurisdiction is intact; what the boundary costs them is litigation exposure and the legal review of what they write.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, national_regulatory_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Negotiate, interpret, and defend the agreement for the executive. They hold the pen on reservations, exceptions, side letters, and interpretive statements that determine how much policy space survives, and they are the counterparty when a partner requests consultations or a panel. They answer to legislatures and to the disputes that their drafting produces.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, trade_ministry_negotiators, agenda_setter,
    institutional, generational, constrained, national).

% Investors headquartered in one party state holding assets in another. The text gives them direct standing before an international tribunal against the host government, bypassing the host's courts for the invocation. They can structure holdings across jurisdictions to select the forum and can plead expropriation, fair and equitable treatment, and related standards. They collect awards and, more often, leverage settlements.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, foreign_investor_claimants, beneficiary,
    powerful, biographical, arbitrage, global).

% Lawyers, arbitrators, expert witnesses, and third-party funders who staff the tribunals. They are paid by both sides, build a professional corpus of citations, and rotate between representing claimants and sitting as decision-makers. What they collect depends on caseload volume, not on which party's regulatory position prevails.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, investment_arbitration_bar, beneficiary,
    organized, biographical, mobile, global).

% Firms with regional supply chains, agribusiness, manufacturers, and services exporters. They receive preferential tariffs, rules-of-origin protection, customs facilitation, and predictability for cross-border production. They lobby over the agreement's terms and can invoke its processes when a partner's regulation blocks market access. They do not carry the defense costs or the awards.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, exporting_industries, beneficiary,
    powerful, biographical, mobile, continental).

% States, provinces, and municipalities. Their measures (zoning, environmental permits, procurement, health rules) have been the object of investor claims, and they defend those claims in proceedings they never consented to and often without a seat at the negotiating table. They carry defense costs in the millions per case and pay damages if an award issues. They cannot withdraw from the treaty; the federal government's commitments bind them.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, subnational_governments, payer,
    organized, generational, trapped, regional).

% Residents of the jurisdictions that defend claims. They fund the defense, the awards, and settlement payments without any opportunity to intervene in the proceedings. They also absorb the welfare loss when a protective regulation is never issued because of a claim.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, taxpayers_in_respondent_jurisdictions, payer,
    moderate, generational, trapped, national).

% Unions and worker organizations, especially in Mexico, where labor provisions were promoted as the political price of ratification. As workers they have no standing to bring claims: the labor chapter's dispute process is state-initiated, and the one litigated case (Guatemala) ended with a finding of breach and no remedy. They bear the enforcement gap and the downward pressure on standards that comes with competition for mobile investment.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, labor_organizations, payer,
    organized, biographical, constrained, national).

% Communities near mines, water systems, and industrial sites whose local measures have drawn claims. They are not parties to the proceedings that determine their protection, can only request amicus status with the tribunal's leave, and live with the consequences when a measure is withdrawn or diluted under threat of an award.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, frontline_environmental_communities, payer,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_secondary_role(nafta_jurisdictional_boundary__sovereignty_primacy_reading, frontline_environmental_communities, excluded).

% Courts that adjudicate the boundary under domestic constitutional rules: the amparo system in Mexico, federalism and the presumption of conformity in Canada, the Charming Betsy canon and the last-in-time rule in the United States. They review agencies and may be asked to enforce or refuse enforcement of arbitral awards. They neither collect nor pay; their rulings locate the boundary in practice.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__sovereignty_primacy_reading, domestic_constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nafta_jurisdictional_boundary__sovereignty_primacy_reading, foreign_investor_claimants).
narrative_ontology:fixing_cost_class(nafta_jurisdictional_boundary__sovereignty_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides reciprocal, enforceable market-access commitments (tariff bindings, rules of origin, customs procedures, mutual recognition where negotiated) so producers can plan cross-border operations, and gives states a shared forum for resolving disagreements about regulatory measures, reducing the transaction costs of trade under regulatory diversity.
% TRANSFER_FUNCTION: Moves tariff rents and market access from protected domestic producers and consumers toward exporters and integrating firms; moves policy discretion from national and subnational regulators toward treaty tribunals in the narrow set of cases where a foreign investor pleads breach; and moves defense and award costs from investors onto respondent governments and their taxpayers.
% ABSENT_VOICES: Workers (no private standing under the labor provisions), affected municipalities and community residents (amicus at a tribunal's discretion only), and non-member exporters (excluded from preferential rules and from any say over the boundary) would object if seated as parties. Their absence is what makes the arrangement's apparent consensus among three sovereigns and the investor class look more complete than it is.
% DISAPPEARANCE_RATIONALE: If the text and its institutions vanished overnight, tariffs would revert to MFN rates, rules-of-origin compliance systems would lose their legal basis, customs procedures would fragment, and the arbitration apparatus would dissolve with pending awards unenforceable. Supply chains would reorient over months and years. The regulatory agencies most people actually encounter would barely notice, because their statutes and jurisdictions are domestic; the rearrangement is substantial for firms and investors and marginal for frontline communities.
% FOUNDING_PROBLEM: Post-war protectionism and the absence of credible reciprocal commitments: how to bind tariffs and coordinate regulatory interfaces across sovereigns while preserving each state's regulatory competence, and how to protect foreign capital from expropriation where domestic courts were regarded as unreliable.
% FOUNDING_PROBLEM_CORROBORATION: Trade ministries and treaty preambles attest that the market-access and regulatory-space problem remains live. The investment-protection half is contested from outside the benefiting parties: UNCTAD's ISDS statistics, the regulatory-chill literature, the ICSID withdrawals of Bolivia (2007), Ecuador (2009), and Venezuela (2012), and the BIT terminations by India, South Africa, and Indonesia attest that investor-state arbitration's continued need is disputed; the arbitration bar and investor claimants attest the opposite. No independent body corroborates that ISDS is still required to protect capital from unreliable courts.
narrative_ontology:disappearance_verdict(nafta_jurisdictional_boundary__sovereignty_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(nafta_jurisdictional_boundary__sovereignty_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nafta_jurisdictional_boundary__sovereignty_primacy_reading_tests).
:- end_tests(nafta_jurisdictional_boundary__sovereignty_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.32 because what this boundary actually takes is bounded: direct compliance review of domestic measures, ISDS defense costs in the millions per case, awards, and the chilling of some rulemaking. It is not the tariff transfers, which belong to the market-access constraint rather than to the jurisdictional one. Suppression is 0.28: the chill is documented but the record also shows states defying the boundary, and tribunals have dismissed major claims (Methanex, Loewen, Philip Morris v. Uruguay). Theater is 0.34: the labor and environmental chapters have produced breach findings without remedies (Guatemala), the regulatory-cooperation bodies issue little binding output, and the preambular language about sustainable development outruns the operative text, while the tariff and customs functions are genuinely functional. Accessibility collapse is 0.35: withdrawal is legally available on six months' notice and has been threatened and exercised in various forms, renegotiation has happened (USMCA), and multiple exceptions survive; but for subnational respondents the collapse is near-total since they cannot exit. Resistance is 0.55, reflecting the anti-ISDS record: public mobilization, the ICSID withdrawals of three Latin American states, BIT terminations, the USMCA curtailment of Canada-US investor-state arbitration, and the UNCITRAL working-group reform process. The temporal series runs on one shared grid of seven points across the 1994-2026 interval so no metric is sampled on a different grid from another; the rise to a mid-2010s peak and slight post-USMCA decline tracks the ISDS caseload curve rather than a smooth monotone trend.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. Regulators and trade ministries experience the arrangement as a rule-governed framework they administer, with genuine discretion day to day. Subnational governments, taxpayers, workers, and frontline communities experience the same structure as externally imposed liability with no voice in the forum that decides it: they are named respondents or silent cost-bearers while the investor seat holds arbitrage-grade procedural choice. The investor and arbitration-bar seats experience it as an available remedy that is cheap to invoke relative to its settlement leverage. The widest gap is between the trapped subnational payer seat and the globally mobile investor beneficiary seat, who are subject to the same text with opposite directionality. The engine computes each seat's type from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Exporting industries, foreign investor claimants, and the arbitration bar sit near the beneficiary end: they collect market access, damages, or fees, and their exit options (mobile, arbitrage) are real. Subnational governments, taxpayers, labor organizations, and frontline communities sit near the target end: they pay defense costs, awards, and enforcement gaps, and their exit options are trapped or constrained. National regulatory agencies and trade ministries are intermediate: they administer the boundary and are bound by it, so their relationship is mixed rather than cleanly beneficiary. Domestic constitutional courts are analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification avoids both errors. Reading the arrangement as pure rope would miss the structural asymmetry that only foreign investors have direct standing, that the one labor case ended without remedy, and that municipalities have paid millions litigating measures they never consented to. Reading it as pure snare would miss that tariff bindings, customs coordination, and rules-of-origin systems are real reciprocal goods with diffuse beneficiaries, and that states mostly prevail and mostly regulate as they wish. On the genealogy: the founding problem of shielding capital from unreliable domestic courts is partly dead in these three states, where constitutional review and administrative law carry much of the function (amparo, federalism and presumptions of conformity, Charming Betsy). The arrangement persists anyway because its beneficiaries are organized and its victims diffuse, which is the mismatch the R5 interview is designed to surface: status contested, disappearance verdict world_rearranges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the jurisdictional boundary is descriptively correct: treaty as supreme law over domestic regulation (capital supremacy), treaty as balanced framework (embedded liberalism), or treaty as subordinate coordination (sovereignty primacy)?',
    'Systematic comparison of investor-state awards against challenged domestic measures, WTO Appellate Body jurisprudence (US-Shrimp, EC-Hormones, US-Gambling), and domestic court rulings on treaty effect, applied to the same measures.',
    'If the capital-supremacy reading is correct, suppression is higher than the 0.28 authored here (chilled regulation), extractiveness is higher, and the payer seats should carry higher d. If embedded liberalism is correct, suppression is lower and the claim sits closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Under-determination across the three readings of one kernel; this file instantiates the sovereignty-primacy reading only.').

omega_variable(
    regulatory_chill_magnitude,
    'How much regulation was actually deterred or diluted, as opposed to merely challenged?',
    'Comparison of regulatory output before and after claims in the same agency and policy area; confidential interviews with regulators; analysis of settled cases where measures were withdrawn or modified after a claim was filed (Ethyl/MMT, S.D. Myers/PCB export ban, Metalclad, Bilcon, Lone Pine, AbitibiBowater).',
    'If chill is large, suppression approaches high-extraction levels and the sovereignty-primacy reading''s low-extraction claim weakens materially. If small, the arrangement''s extractiveness is mostly the direct compliance cost measured here.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_chill_magnitude, empirical, 'Whether ISDS transferred real regulatory authority or only litigation cost.').

omega_variable(
    standing_asymmetry_design,
    'Is the asymmetry between investor standing (direct, private, damage-remedied) and worker or community standing (state-mediated, remedy-less) an inherent feature of investment protection or a contingent drafting choice?',
    'Comparative treaty analysis of texts that added investor obligations (2015 Morocco-Nigeria BIT, 2016 Ecuadorian model, 2019 Dutch model) and the outcomes of cases brought under them or under counterclaim provisions.',
    'If contingent, the victim set is a product of drafting rather than of the coordination function, and the labor and environmental dimension moves toward snare. If inherent, the asymmetry is part of what coordination costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(standing_asymmetry_design, conceptual, 'Whether one-sided standing is necessary to the treaty''s function.').

omega_variable(
    sovereign_authority_vs_compliance,
    'When domestic law and a treaty obligation conflict, which actually prevails in practice, and what is the sanction for breach?',
    'Observation of the 2025-2026 tariff actions, the Mexico energy-policy disputes, the US local-content complaints, and the Canada dairy tariff-rate-quota panels. Track whether the sanction (retaliation) or the domestic policy changed.',
    'If domestic policy consistently prevails and sanctions are absorbed, the sovereignty-primacy reading is strongly confirmed and treaty jurisdictional authority should be scored lower still. If states systematically adjust domestic policy, the capital-supremacy reading gains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_authority_vs_compliance, empirical, 'The empirical test of primacy: who adjusts when the two conflict.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nafta_jurisdictional_boundary__sovereignty_primacy_reading, 0, 32).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(naft_tr_t0, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(naft_tr_t6, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(naft_tr_t12, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(naft_tr_t18, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(naft_tr_t24, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(naft_tr_t28, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 28, 0.35).
narrative_ontology:measurement(naft_tr_t32, nafta_jurisdictional_boundary__sovereignty_primacy_reading, theater_ratio, 32, 0.34).

% Extraction over time
narrative_ontology:measurement(naft_be_t0, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(naft_be_t6, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 6, 0.22).
narrative_ontology:measurement(naft_be_t12, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 12, 0.29).
narrative_ontology:measurement(naft_be_t18, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 18, 0.34).
narrative_ontology:measurement(naft_be_t24, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 24, 0.36).
narrative_ontology:measurement(naft_be_t28, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 28, 0.33).
narrative_ontology:measurement(naft_be_t32, nafta_jurisdictional_boundary__sovereignty_primacy_reading, base_extractiveness, 32, 0.32).

% Suppression requirement over time
narrative_ontology:measurement(naft_su_t0, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(naft_su_t6, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 6, 0.16).
narrative_ontology:measurement(naft_su_t12, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 12, 0.22).
narrative_ontology:measurement(naft_su_t18, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 18, 0.27).
narrative_ontology:measurement(naft_su_t24, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 24, 0.3).
narrative_ontology:measurement(naft_su_t28, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 28, 0.29).
narrative_ontology:measurement(naft_su_t32, nafta_jurisdictional_boundary__sovereignty_primacy_reading, suppression_requirement, 32, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nafta_jurisdictional_boundary__sovereignty_primacy_reading, resource_allocation).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__sovereignty_primacy_reading, nafta_jurisdictional_boundary__capital_supremacy_reading).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__sovereignty_primacy_reading, nafta_jurisdictional_boundary__embedded_liberalism_reading).

% DUAL FORMULATION NOTE:
% The nafta_jurisdictional_boundary kernel decomposes into three stories because the label 'NAFTA's effect on regulation' conflates structurally distinct claims with different Îµ. Sovereignty primacy (this file) assesses the standing arrangement as mostly coordination with bounded compliance costs, because domestic law remains operative. Capital supremacy assesses the same text as overriding, because tribunals have awarded damages against regulatory measures and harmonization is pursued through chapters and committees. Embedded liberalism assesses the WTO-style balance of market access and policy space. They share the text and the institutions but not Îµ; no single story with a measurement parameter could hold all three.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
