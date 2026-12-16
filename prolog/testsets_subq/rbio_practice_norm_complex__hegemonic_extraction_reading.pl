% ============================================================================
% CONSTRAINT STORY: rbio_practice_norm_complex__hegemonic_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rbio_practice_norm_complex__hegemonic_extraction_reading, []).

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
 *   constraint_id: rbio_practice_norm_complex__hegemonic_extraction_reading
 *   human_readable: Rules-Based International Order Practice-Norm Complex (Hegemonic Extraction Reading)
 *   domain: international_relations/international_law/political_economy
 *
 * SUMMARY:
 *   The constraint is the practice-norm complex of the rules-based
 *   international order: the UN Charter's use-of-force rules and Chapter VII
 *   machinery, the Security Council veto, Bretton Woods conditionality,
 *   targeted sanctions, the humanitarian-intervention and
 *   responsibility-to-protect vocabulary, and the trade and clearing
 *   infrastructure that accompany them. This story authors the hegemonic
 *   extraction reading of that complex: the order is formally revisable
 *   (Articles 108 and 109) yet practically un-amendable, because amendment
 *   requires each permanent member's ratification and because the
 *   institutions have accumulated path-dependent investment in the current
 *   distribution of authority; enforcement is selective in ways that track
 *   the enforcers' interests; and conditionality is a contract signed under
 *   duress. The referent for extractiveness is the standing arrangement, not
 *   any alternative order this reading would prefer: the reading judges the
 *   existing complex to be substantially extractive, and the metrics are
 *   authored from that judgment while the claimed type states what is
 *   structurally true of it.
 *
 * KEY AGENTS:
 *   - p5_veto_holders: agenda setter and secondary beneficiary (institutional/arbitrage) - hold the veto over enforcement and amendment, shielded from the instruments they authorize
 *   - us_eu_capital: primary beneficiary (powerful/mobile) - collects repayment priority, market access, and investor protection
 *   - multilateral_lenders: agenda setter (institutional/mobile) - administers conditionality and certifies creditworthiness
 *   - global_south_states: primary target (organized/constrained) - bear conditionality, sanctions exposure, and a blocked amendment path
 *   - adjustment_program_populations: primary target (powerless/trapped) - bear the domestic cost of programs they did not negotiate
 *   - charter_revision_bloc: excluded (organized/constrained) - has General Assembly numbers but no amendment path
 *   - international_law_analysts: analytical observer (analytical/analytical) - produce the competing interpretations of the same record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rbio_practice_norm_complex__hegemonic_extraction_reading, 0.78).
domain_priors:suppression_score(rbio_practice_norm_complex__hegemonic_extraction_reading, 0.72).
domain_priors:theater_ratio(rbio_practice_norm_complex__hegemonic_extraction_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__hegemonic_extraction_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__hegemonic_extraction_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__hegemonic_extraction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rbio_practice_norm_complex__hegemonic_extraction_reading, tangled_rope).
narrative_ontology:human_readable(rbio_practice_norm_complex__hegemonic_extraction_reading, "Rules-Based International Order Practice-Norm Complex (Hegemonic Extraction Reading)").
narrative_ontology:topic_domain(rbio_practice_norm_complex__hegemonic_extraction_reading, "international_relations/international_law/political_economy").

domain_priors:requires_active_enforcement(rbio_practice_norm_complex__hegemonic_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rbio_practice_norm_complex__hegemonic_extraction_reading, 'd7dfd889-024d-4691-b91a-740c0424ed91').
narrative_ontology:cs_kernel_codification('d7dfd889-024d-4691-b91a-740c0424ed91', fixed_text).
narrative_ontology:cs_authority_grounding('d7dfd889-024d-4691-b91a-740c0424ed91', extraction).
narrative_ontology:cs_interpretation_layer_present('d7dfd889-024d-4691-b91a-740c0424ed91').
narrative_ontology:cs_reading_relation('d7dfd889-024d-4691-b91a-740c0424ed91', rbio_practice_norm_complex__liberal_institutional_reading, coexists_with).
narrative_ontology:cs_reading_relation('d7dfd889-024d-4691-b91a-740c0424ed91', rbio_practice_norm_complex__sovereignty_maximalist_reading, influences).
narrative_ontology:cs_axiom('d7dfd889-024d-4691-b91a-740c0424ed91', foundational, hegemonic_design_voids_formal_consent).
narrative_ontology:cs_axiom_status(hegemonic_design_voids_formal_consent, holdable).
narrative_ontology:cs_axiom_grounding('d7dfd889-024d-4691-b91a-740c0424ed91', hegemonic_design_voids_formal_consent, conventional).
narrative_ontology:cs_axiom('d7dfd889-024d-4691-b91a-740c0424ed91', foundational, selective_enforcement_reveals_extractive_intent).
narrative_ontology:cs_axiom_status(selective_enforcement_reveals_extractive_intent, holdable).
narrative_ontology:cs_axiom_grounding('d7dfd889-024d-4691-b91a-740c0424ed91', selective_enforcement_reveals_extractive_intent, empirically_contingent).
narrative_ontology:cs_axiom('d7dfd889-024d-4691-b91a-740c0424ed91', secondary, conditionality_is_coerced_contract).
narrative_ontology:cs_axiom_status(conditionality_is_coerced_contract, holdable).
narrative_ontology:cs_axiom_grounding('d7dfd889-024d-4691-b91a-740c0424ed91', conditionality_is_coerced_contract, deontological).
narrative_ontology:cs_reference_frame('d7dfd889-024d-4691-b91a-740c0424ed91', nominal_sovereign_equality_charter).
narrative_ontology:cs_drift_state('d7dfd889-024d-4691-b91a-740c0424ed91', contemporary, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('d7dfd889-024d-4691-b91a-740c0424ed91', '').
narrative_ontology:cs_kernel_id(rbio_practice_norm_complex__hegemonic_extraction_reading, rbio_practice_norm_complex).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__hegemonic_extraction_reading, us_eu_capital).
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__hegemonic_extraction_reading, p5_veto_holders).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__hegemonic_extraction_reading, global_south_states).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__hegemonic_extraction_reading, adjustment_program_populations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Permanent members of the Security Council. They hold the veto over enforcement resolutions and over any amendment to the Charter, since Article 108 requires ratification by each of them. They can authorize sanctions, peace operations, and tribunals against rivals while shielding themselves and their clients from the same instruments, and they can act outside the Council when it suits them, as with Kosovo in 1999 and Iraq in 2003. Their exit from the arrangement is easy in the sense that they can use it or bypass it as convenience dictates, while nobody else can bypass their veto.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, p5_veto_holders, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rbio_practice_norm_complex__hegemonic_extraction_reading, p5_veto_holders, beneficiary).

% Banks, bondholders, asset managers, and export firms headquartered in the United States and Europe. They are repaid first under adjustment programs, they acquire privatized assets, they benefit from tariff reductions and investment protections, and they clear transactions in currencies whose infrastructure their home governments control. Their capital crosses borders far more freely than the labor or the citizens of the states hosting it, so their exposure to any single jurisdiction is limited.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, us_eu_capital, beneficiary,
    powerful, biographical, mobile, global).

% Management and staff of the IMF and World Bank. Quota-weighted voting gives the United States a veto share over the Fund's major decisions and gives Europe a dominant bloc in the Bank's presidency. They negotiate the letters of intent that set fiscal targets, subsidy ceilings, and privatization schedules; they certify whether a state can roll over its debt; they can lend quickly in a crisis or wait. Their institutions' budgets, mandates, and staffing depend on the arrangement continuing.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, multilateral_lenders, agenda_setter,
    institutional, generational, mobile, global).

% States outside the P5, especially in Africa, Latin America, and South Asia. They depend on Council mandates for peace operations, on IFI lending in balance-of-payments crises, on access to dollar and euro clearing, and often on external security assistance. They can be sanctioned, intervened in, or left alone at others' discretion. They have General Assembly votes and coalitions such as the G77, NAM, BRICS, and the African Union, but no amendment path that does not run through the veto, and no exit that replaces reserve-currency access; regional lenders and bilateral swap lines exist but are partial substitutes.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, global_south_states, payer,
    organized, generational, constrained, global).

% People who live under stabilization and adjustment: subsidy removal, wage compression, user fees, layoffs from privatization, and devaluation. They do not negotiate the terms; their governments sign them. They usually cannot relocate or leave the currency area, and they experience the program as prices, unemployment, and lost services. Their resistance appears as strikes, riots, and election outcomes, which occasionally renegotiate a program at the margins.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, adjustment_program_populations, payer,
    powerless, biographical, trapped, national).

% Coalitions seeking Council reform (the African Union's Ezulwini Consensus, L.69, Uniting for Consensus), quota realignment in the Fund, and veto restraint (the ACT initiative). They can win General Assembly majorities on some texts and can pass resolutions the Council then ignores. They cannot ratify an amendment without each permanent member, and they cannot reach the eighty-five percent of Fund votes that major decisions require. They are heard in the chamber and absent from the decision.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, charter_revision_bloc, excluded,
    organized, generational, constrained, global).

% Scholars, ICJ judges and clerks, UN legal officers, and NGO lawyers. They interpret the Charter's provisions, compile state practice, and produce the doctrine that both administrators and payers cite in argument. They disagree: some read enforcement selectivity as capacity failure, others as evidence of intent; some treat the veto as a safety valve, others as an obstacle to law. Their work alters legitimacy conditions but does not alter enforcement.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__hegemonic_extraction_reading, international_law_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rbio_practice_norm_complex__hegemonic_extraction_reading, us_eu_capital).
narrative_ontology:fixing_cost_class(rbio_practice_norm_complex__hegemonic_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates things no single state can do alone: shared expectations about when force may be used, diplomatic immunity and safe passage, aviation and maritime routing, treaty interpretation and dispute settlement, nuclear material verification, currency clearing, and famine relief. It gives states with unequal power a standing table at which to negotiate without fighting, and it supplies default rules that let parties who do not trust each other nonetheless transact.
% TRANSFER_FUNCTION: Moves legitimacy, credit, market access, security guarantees, and regulatory authority. From Global South states and their populations it takes policy autonomy, debt service, tariff reductions, and compliance; to P5 governments it returns the power to authorize or withhold the use of force; to US and European capital it returns repayment priority, asset access, and investor protection. It also moves adjustment's costs down to populations while its gains flow up to creditors and acquiring firms.
% ABSENT_VOICES: Populations under adjustment programs hold no seat in the Fund's boards or in the Council and would object to terms their governments sign; the charter-revision bloc has General Assembly numbers but no amendment path and would object to the veto and to quota weights; states sanctioned without Council authorization would object to the double standard; future generations inherit a text amendable only by those it binds.
% DISAPPEARANCE_RATIONALE: If the practice-norm complex vanished overnight, dollar and euro clearing would fragment into competing settlement systems, peace operations would lose their mandates and financing, the safeguards regime would lose its legal basis, diplomatic immunities would be renegotiated bilaterally, and sovereign debt would have no collective forum. Global South states would gain policy space and lose credit and security guarantees; P5 governments would lose the legitimacy cover for their sanctions and deployments while keeping their military advantages; US and European capital would lose investment protection and the stability it prices. The rearrangement would be uneven, which is what this reading predicts.
% FOUNDING_PROBLEM: The 1944-45 design was meant to prevent a third great-power war by keeping the great powers in concordance, and to stabilize money and trade after the Depression and the war economy. Decolonization added the sovereign-equality and permanent-sovereignty-over-resources claims (Resolutions 1514 and 1803, the New International Economic Order). The economic problem has been solved long ago; the security problem has not.
% FOUNDING_PROBLEM_CORROBORATION: P5 governments and IFI management attest that both problems remain live and that the institutions are the answer. Outside the beneficiary set, G77, NAM, and BRICS declarations and UNCTAD reports attest that the economic founding problem is dead and the arrangement now serves creditors; the declassified Bretton Woods negotiating record attests that weighted voting in the Fund and the great-power veto at Dumbarton Oaks were conscious design choices rather than later accretions; IMF historians such as Boughton attest the same from the archival record; and the ICJ's Nicaragua judgment documents enforcement selectivity from a judicial seat.
narrative_ontology:disappearance_verdict(rbio_practice_norm_complex__hegemonic_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(rbio_practice_norm_complex__hegemonic_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rbio_practice_norm_complex__hegemonic_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rbio_practice_norm_complex__hegemonic_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rbio_practice_norm_complex__hegemonic_extraction_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rbio_practice_norm_complex__hegemonic_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rbio_practice_norm_complex__hegemonic_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rbio_practice_norm_complex__hegemonic_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the arrangement moves real value and authority: creditor priority, tariff reductions, quota-weighted governance, and the power to authorize or withhold force. Suppression is high (0.72) because alternatives are costly rather than absent: sanctions, clearing access, and credit conditionality are the mechanisms, and exit exists but is expensive. Theater is moderate-high (0.58) because the normative vocabulary is real but does not predict where enforcement lands: the same Council authorizes action in some cases and not in structurally similar ones. Accessibility collapse is 0.62: regional lenders, swap lines, and bilateral alternatives exist and are used, so alternatives are partial rather than closed. Resistance is 0.55: revision coalitions, litigation, defection, and hedging are continuous, but they have not altered the amendment path. The measurement series runs on one shared grid (0, 20, 40, 60, 80, years since 1944) so each metric is authored at every examined point; the trajectory rises because conditionality, sanctions, and the reach of the financial infrastructure all expanded after 1980 while the amendment rule stayed fixed.
 *
 * PERSPECTIVAL GAP:
 *   From the P5 and lender seats the complex is coordination they built and maintain, and selectivity is a capacity problem: mandates are slow, militaries are scarce, and consent is hard to assemble. From the Global South state seat the same structure is a governance system in which votes do not change outcomes. From the population seat it appears as prices and services rather than as a legal order. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end. us_eu_capital collects repayment priority, asset access, and protections with mobile exit; p5_veto_holders hold the authorization power and are shielded from it, with arbitrage exit. Victims sit near the target end. global_south_states bear conditionality, sanctions exposure, and a blocked amendment path with constrained exit; adjustment_program_populations bear the domestic costs with no exit at all. The charter_revision_bloc pays without collecting and has constrained exit. The multilateral lenders are administrative: they set terms and are constrained by their shareholders, which places them nearer the middle. No directionality overrides are declared; the beneficiary and victim declarations plus exit options already differentiate the seats, and the analytical observer is outside the flow by construction.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are available and both are rejected on structure. Reading the complex as pure coordination would require that participants are net beneficiaries and that alternatives are not suppressed; they are not, given quota-weighted governance and conditionality. Reading it as pure extraction would require that the coordination story is only cover; but some functions survive any distributional critique (diplomatic immunity, aviation and maritime routing, safeguards verification, famine relief), and even the states it targets keep using them. The hybrid reading keeps both facts: a genuine coordination core and an asymmetric distribution of the gains, held together by active enforcement. Theater is authored at 0.58 rather than higher because the coordination functions are performed, not merely announced, and rather than lower because the enforcement record does not track the normative record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position_hegemonic_extraction,
    'Where does this reading locate its disagreement with the other readings of the same kernel: in the documented record of the amendment rule and voting thresholds, or in what that record means for legitimacy?',
    'Compare the readings'' beneficiary structures against the same documented record (Article 108 text, Fund voting thresholds, enforcement outcomes). If they diverge only in normative interpretation the disagreement is conceptual; if they attribute different facts it is empirical and resolvable by the record.',
    'If the disagreement is interpretive, all readings describe the same constraint structure and differ only in legitimacy assessment; if it is empirical, the readings describe different constraints and only one can be right about who collects.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position_hegemonic_extraction, conceptual, 'This story is the hegemonic extraction reading of kernel rbio_practice_norm_complex; the disagreement with its siblings is located in the interpretation of enforcement selectivity and in the attribution of gains, not in the text of the amendment rule.').

omega_variable(
    selectivity_intent_vs_capacity,
    'Does the record of selective enforcement show intent to extract, or only the capacity limits of a collective-security system?',
    'Code enforcement outcomes (authorization, sanctions, peace operations, referrals) against the enforcers'' material interests and against humanitarian severity across comparable cases; if severity predicts action once interests are controlled, capacity is the better explanation, and if interests predict action better, intent is.',
    'If capacity explains the record the arrangement is coordination with an asymmetric tail; if intent explains it the extraction is designed rather than incidental and the tangled-rope reading moves toward the extraction end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selectivity_intent_vs_capacity, empirical, 'Whether enforcement selectivity is evidence of intent or of capacity.').

omega_variable(
    coordination_core_vs_hegemonic_shell,
    'How much of the complex''s function is genuine coordination that would survive a redistribution of authority, and how much depends on the current hierarchy?',
    'Compare functions that operate without asymmetric stakes (immunities, routing, safeguards, postal and aviation standards) with those that operate through them (use of force, finance, sanctions), and test whether regional arrangements deliver the former without the latter.',
    'A large coordination core supports the tangled-rope claim; a small one supports a pure-extraction characterization and would push extractiveness toward the top of its range.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_core_vs_hegemonic_shell, conceptual, 'How much of the function is coordination independent of the hierarchy.').

omega_variable(
    amendment_blockage_source,
    'Is un-amendability produced mainly by the formal veto on Charter amendment, or mainly by institutional path dependency and the sunk investment of current officeholders and shareholders?',
    'Examine cases where the P5 were aligned but reform still failed (Council expansion) and cases where one member blocked measures with broad support, and measure the Fund''s quota reform rounds after 2010.',
    'If path dependency dominates, removing the veto alone would not change the distribution and suppression would be underestimated; if the veto dominates, changing the amendment rule is the effective lever.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amendment_blockage_source, empirical, 'Whether the veto or institutional inertia is the binding constraint on revision.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rbio_practice_norm_complex__hegemonic_extraction_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rbio_tr_t0, rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(rbio_tr_t20, rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(rbio_tr_t40, rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 40, 0.42).
narrative_ontology:measurement(rbio_tr_t60, rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 60, 0.5).
narrative_ontology:measurement(rbio_tr_t80, rbio_practice_norm_complex__hegemonic_extraction_reading, theater_ratio, 80, 0.58).

% Extraction over time
narrative_ontology:measurement(rbio_be_t0, rbio_practice_norm_complex__hegemonic_extraction_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(rbio_be_t20, rbio_practice_norm_complex__hegemonic_extraction_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(rbio_be_t40, rbio_practice_norm_complex__hegemonic_extraction_reading, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(rbio_be_t60, rbio_practice_norm_complex__hegemonic_extraction_reading, base_extractiveness, 60, 0.72).
narrative_ontology:measurement(rbio_be_t80, rbio_practice_norm_complex__hegemonic_extraction_reading, base_extractiveness, 80, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(rbio_su_t0, rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(rbio_su_t20, rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(rbio_su_t40, rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(rbio_su_t60, rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 60, 0.66).
narrative_ontology:measurement(rbio_su_t80, rbio_practice_norm_complex__hegemonic_extraction_reading, suppression_requirement, 80, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rbio_practice_norm_complex__hegemonic_extraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__hegemonic_extraction_reading, rbio_practice_norm_complex__liberal_institutional_reading).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__hegemonic_extraction_reading, rbio_practice_norm_complex__sovereignty_maximalist_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the rbio_practice_norm_complex kernel; the other readings are linked through affects_constraints. Each reading authors its own extractiveness over the same standing arrangement, with its own beneficiary structure and its own legitimacy assessment. Do not merge them into a single story with a measurement parameter: their extractiveness values differ substantially and their victim sets differ in kind.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
