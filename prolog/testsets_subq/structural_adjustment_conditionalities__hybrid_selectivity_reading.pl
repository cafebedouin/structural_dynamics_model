% ============================================================================
% CONSTRAINT STORY: structural_adjustment_conditionalities__hybrid_selectivity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_structural_adjustment_conditionalities__hybrid_selectivity_reading, []).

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
 *   constraint_id: structural_adjustment_conditionalities__hybrid_selectivity_reading
 *   human_readable: Conditionality as Selectively Enforced Discipline
 *   domain: economic/political
 *
 * SUMMARY:
 *   Sovereign conditionality is formally a technical discipline: a uniform
 *   set of criteria applied to any government that needs balance of payments
 *   support. The observable record is stratified. Governments without
 *   geopolitical leverage face the full matrix, are held to prior actions,
 *   and have program completion gated on benchmarks they did not write.
 *   Governments that sit on bases, energy routes, or containment lines
 *   receive larger envelopes, lighter structural conditions, and frequent
 *   waivers, and their programs are extended rather than interrupted. The
 *   stratification is not concealed; it appears in board papers, in
 *   conditionality counts, and in the public statements of shareholders. What
 *   the arrangement coordinates is real: dispersed creditors need a common
 *   view of a debtor's capacity to pay, and the institution supplies it. What
 *   it distributes is also real: the adjustment burden lands on debtor
 *   households and is allocated across states by position rather than by debt
 *   or by policy.
 *
 * KEY AGENTS:
 *   - major_shareholder_governments: agenda setter (institutional/global) - where strategic interest enters program design
 *   - imf_management: agenda setter and administrator (institutional/global) - writes conditions, recommends waivers
 *   - core_creditors: primary beneficiary (organized/global) - collects debt service protected by the program
 *   - hegemon_aligned_states: beneficiary (moderate/national) - receives waivers, larger envelopes, lighter conditions
 *   - non_strategic_debtor_states: primary target (moderate/national) - bears the full conditionality matrix
 *   - debtor_country_finance_ministries: dual-positioned negotiator (organized/national) - gains cover and financing, loses standing
 *   - debtor_country_wage_earners: ultimate target (powerless/national) - bears the adjustment in consumption and services
 *   - alternative_creditors: excluded competitor (organized/global) - subordinated without a seat
 *   - debtor_country_civil_society: excluded voice (powerless/national) - contestation treated as implementation risk
 *   - development_finance_economists: analytical observer (analytical/global) - measures the selectivity from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(structural_adjustment_conditionalities__hybrid_selectivity_reading, 0.73).
domain_priors:suppression_score(structural_adjustment_conditionalities__hybrid_selectivity_reading, 0.72).
domain_priors:theater_ratio(structural_adjustment_conditionalities__hybrid_selectivity_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__hybrid_selectivity_reading, extractiveness, 0.73).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__hybrid_selectivity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__hybrid_selectivity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(structural_adjustment_conditionalities__hybrid_selectivity_reading, tangled_rope).
narrative_ontology:human_readable(structural_adjustment_conditionalities__hybrid_selectivity_reading, "Conditionality as Selectively Enforced Discipline").
narrative_ontology:topic_domain(structural_adjustment_conditionalities__hybrid_selectivity_reading, "economic/political").

domain_priors:requires_active_enforcement(structural_adjustment_conditionalities__hybrid_selectivity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(structural_adjustment_conditionalities__hybrid_selectivity_reading, 'b9c7235e-f341-4752-87d2-0d2a27c7629d').
narrative_ontology:cs_kernel_codification('b9c7235e-f341-4752-87d2-0d2a27c7629d', formalized).
narrative_ontology:cs_authority_grounding('b9c7235e-f341-4752-87d2-0d2a27c7629d', extraction).
narrative_ontology:cs_interpretation_layer_present('b9c7235e-f341-4752-87d2-0d2a27c7629d').
narrative_ontology:cs_reading_relation('b9c7235e-f341-4752-87d2-0d2a27c7629d', structural_adjustment_conditionalities__creditor_coordination_reading, influences).
narrative_ontology:cs_reading_relation('b9c7235e-f341-4752-87d2-0d2a27c7629d', structural_adjustment_conditionalities__debtor_extraction_reading, coexists_with).
narrative_ontology:cs_axiom('b9c7235e-f341-4752-87d2-0d2a27c7629d', foundational, enforcement_intensity_tracks_geopolitical_alignment).
narrative_ontology:cs_axiom_status(enforcement_intensity_tracks_geopolitical_alignment, holdable).
narrative_ontology:cs_axiom_grounding('b9c7235e-f341-4752-87d2-0d2a27c7629d', enforcement_intensity_tracks_geopolitical_alignment, empirically_contingent).
narrative_ontology:cs_axiom('b9c7235e-f341-4752-87d2-0d2a27c7629d', secondary, waiver_discretion_is_the_operative_rule).
narrative_ontology:cs_axiom_status(waiver_discretion_is_the_operative_rule, holdable).
narrative_ontology:cs_axiom_grounding('b9c7235e-f341-4752-87d2-0d2a27c7629d', waiver_discretion_is_the_operative_rule, conventional).
narrative_ontology:cs_reference_frame('b9c7235e-f341-4752-87d2-0d2a27c7629d', declared_uniform_conditionality).
narrative_ontology:cs_drift_state('b9c7235e-f341-4752-87d2-0d2a27c7629d', contemporary_geoeconomic_fragmentation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b9c7235e-f341-4752-87d2-0d2a27c7629d', '').
narrative_ontology:cs_kernel_id(structural_adjustment_conditionalities__hybrid_selectivity_reading, structural_adjustment_conditionalities).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__hybrid_selectivity_reading, core_creditors).
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__hybrid_selectivity_reading, hegemon_aligned_states).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__hybrid_selectivity_reading, non_strategic_debtor_states).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_wage_earners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_finance_ministries).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_finance_ministries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the largest voting shares and the informal weight that decides which programs matter to them. They press for generous treatment when a debtor sits on a base, an energy route, or a containment line, and for full enforcement when it does not. Their exposure is partly financial (their banks and firms hold claims) and partly strategic (access, alignment, supply security), and they can move between the two arguments as the case requires.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, major_shareholder_governments, agenda_setter,
    institutional, generational, mobile, global).

% Designs the programs, writes the conditionality matrices, and recommends waivers to a board of shareholder governments. Staff defend the technical case for adjustment while management carries the political one. It can waive a condition, extend a program, or let a program lapse; the discretion is real, is exercised case by case, and is documented in board papers rather than hidden.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, imf_management, agenda_setter,
    institutional, generational, constrained, global).

% Bondholders, commercial banks, and official bilateral lenders holding claims on sovereign debtors. They collect debt service and hold asset values that programs protect. They do not run the institution, but the adjustment it certifies creates the fiscal room from which they are paid, and they can price, sell, or hold their claims as conditions change.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, core_creditors, beneficiary,
    organized, generational, mobile, global).

% Debtor states whose position makes their stability valuable to the largest shareholders. They enter programs with lighter structural conditions, larger financing envelopes, and more frequent waivers. They still adjust, but the pace and the content are negotiated, and the program's completion is treated as a shared goal rather than a test to be passed.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, hegemon_aligned_states, beneficiary,
    moderate, biographical, mobile, national).

% Debtor states without that leverage. They face the full matrix: subsidy removal, public wage freezes, tariff increases, privatization, and prior actions before a single disbursement. No alternative source of foreign exchange is large enough to refinance them, so program completion gates their ability to pay, import, and function. Their negotiating position is thin and their timetable is set elsewhere.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, non_strategic_debtor_states, payer,
    moderate, biographical, trapped, national).

% Negotiate the letter of intent with staff and own the program domestically. They gain financing, technical cover, and a commitment device against domestic opposition; they lose standing, and sometimes office, when the adjustment bites. Their career horizon is tied to the program cycle, and their bargaining room is set by how replaceable their country is to the large shareholders.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_finance_ministries, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_finance_ministries, beneficiary).

% Households whose subsidies, public employment, and wages are the object of the adjustment. Prices rise, services contract, and the debt is serviced out of their consumption. They have no seat at the negotiating table; their resistance (strikes, protests, electoral backlash) is one of the risks the program timetable must survive, and leaving the country is not an option for most.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_wage_earners, payer,
    powerless, biographical, trapped, national).

% Bilateral and regional lenders outside the creditor club, with their own conditions and their own preferred-creditor claims. They would object to being subordinated to a settlement they did not design. They are kept out of program negotiations, and their existence gives debtor states a limited bargaining alternative that is itself priced by the first creditor's seniority.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, alternative_creditors, excluded,
    organized, generational, arbitrage, global).

% Unions, human rights organizations, and community groups that would contest the adjustment but are not part of the negotiation. Their objections appear in parallel country reports and on the street, and the program treats them as implementation risk rather than as input. They can organize, litigate, or be repressed, and their capacity to do so varies with the government in power.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, debtor_country_civil_society, excluded,
    powerless, biographical, constrained, national).

% Academic and independent researchers who study program design, conditionality counts, waiver rates, and outcomes. They hold no operational power but produce the record that makes selectivity visible. Their measurements are contested by the institution's own staff, and their access to program documents is partial.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__hybrid_selectivity_reading, development_finance_economists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(structural_adjustment_conditionalities__hybrid_selectivity_reading, core_creditors).
narrative_ontology:fixing_cost_class(structural_adjustment_conditionalities__hybrid_selectivity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a focal adjustment path and shared information when a sovereign cannot service its external obligations: dispersed creditors need a common view of the debtor's capacity to pay, the debtor needs foreign exchange before any settlement, and a program provides both plus a monitoring technology that makes policy commitments verifiable to all parties at once, averting a disorderly race to the exits.
% TRANSFER_FUNCTION: Moves fiscal space and future income out of debtor economies: subsidy cuts, public wage compression, tariff increases, and privatization proceeds are converted into debt service for external creditors. For strategically positioned debtors the same machinery moves concessional financing and waiver relief inward. The net burden lands on households, and the distribution across states follows geopolitical position rather than the size of the debt.
% ABSENT_VOICES: Debtor-country residents who bear the adjustment, alternative creditors who are subordinated without being parties to the negotiation, and debtor governments themselves, who negotiate inside a structure they did not design. Civil society organizations raise objections in parallel reports and in the street; they are treated as implementation risk rather than as negotiating parties.
% DISAPPEARANCE_RATIONALE: Creditors, debtors, and the institution all organize around this machinery: bond contracts, official creditor coordination, budget planning in debtor states, and the career structure of finance ministries and program staff. If it vanished overnight, sovereign debt renegotiation would be more disorderly and probably more expensive for everyone, though some debtors would gain and some creditors would lose more than others. Its disappearance would be a rearrangement, not an absence.
% FOUNDING_PROBLEM: When a sovereign runs out of foreign exchange, its creditors hold dispersed and unequal claims and there is no bankruptcy court for states. The founding problem was to prevent a disorderly scramble: certify that a government is adjusting, gather creditors behind a common settlement, and keep trade and payments functioning meanwhile. Conditionality was the instrument by which the lender's money was made safe and the borrower's policy was made credible.
% FOUNDING_PROBLEM_CORROBORATION: The institution and its shareholder governments attest that the problem is still live, citing moral hazard, debt unsustainability, and repeated crises. Outside the benefiting parties, other attestations cut differently: the institution's own Independent Evaluation Office and the Meltzer Commission both found the technical basis of conditionality weak; academic economists document waiver and conditionality-count patterns; UNCTAD and UN human rights bodies document the social cost; debtor governments and their finance ministries argue publicly that terms are negotiated asymmetrically. No single source settles the status, and the dispute runs between those inside the creditor structure and those outside it.
narrative_ontology:disappearance_verdict(structural_adjustment_conditionalities__hybrid_selectivity_reading, world_rearranges).
narrative_ontology:founding_problem_status(structural_adjustment_conditionalities__hybrid_selectivity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(structural_adjustment_conditionalities__hybrid_selectivity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(structural_adjustment_conditionalities__hybrid_selectivity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(structural_adjustment_conditionalities__hybrid_selectivity_reading, 0.73, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(structural_adjustment_conditionalities__hybrid_selectivity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(structural_adjustment_conditionalities__hybrid_selectivity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(structural_adjustment_conditionalities__hybrid_selectivity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.73) because the transfer is net and material: fiscal consolidation converts domestic spending into external debt service, and the social cost is documented rather than hypothetical. Suppression is high (0.72) because the constraint does not rest on persuasion: access to foreign exchange is gated, no comparable lender of last resort exists, and preferred-creditor status subordinates everyone else. Theater is substantial (0.58) because the justification - uniform, technically determined discipline - is increasingly decoupled from the observed waiver practice, and the formal conditionality count has fallen while the operative discipline of debt-service priority has persisted. Accessibility collapse is moderate (0.55): reserves, regional arrangements, swap lines, and alternative creditors do provide exits, but none at the scale required, which is why states do not simply leave. Resistance is moderate (0.60): governments negotiate, delay, and sometimes default, and civil society protests, but no debtor has the capacity to end the arrangement unilaterally. The measurement series is on one shared time grid across the interval: extraction and suppression peak in the structural adjustment era, dip in the commodity and easy-money years when many borrowers repaid early, and rise again after the pandemic and the rate shock, while the theater ratio rises monotonically as the waiver record accumulates. Boltzmann coordination type is enforcement_mechanism because the arrangement's primary coordination output is a verifiable commitment technology with dedicated enforcement infrastructure.
 *
 * PERSPECTIVAL GAP:
 *   From the shareholder and creditor seats this is prudent risk management and burden sharing: someone must certify adjustment, and the alternative is disorderly default. From the strategic debtor seat it is a partnership - financing with negotiated, survivable terms. From the non-strategic debtor seat it is external administration of a national budget, with the timetable set elsewhere. From the wage earner seat it is a price increase and a shrunken clinic, paid so that a claim held abroad retains its value. The same instrument reads as coordination, partnership, administration, or extraction depending on where the seat sits, and the engine computes those readings from the declared structural data rather than from the institution's own description.
 *
 * DIRECTIONALITY LOGIC:
 *   Core creditors are declared beneficiaries with mobile exit, so they sit near the beneficiary end: the constraint subsidizes the value of their claims. Hegemon-aligned states are beneficiaries with mobile exit, near the beneficiary end as well, though less fully because they still adjust. Non-strategic debtor states are declared victims with trapped exit, pushed toward the full-target end by the absence of a comparable alternative lender. Wage earners are victims, powerless, and trapped, which places them closest to full target: they pay the adjustment and cannot arbitrage or relocate. Finance ministries are dual-positioned, in neither array, with constrained exit, so they fall near the middle. Alternative creditors are excluded rather than coordinated, and their exclusion is part of what the enforcement machinery maintains.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate - restore external balance and certify sustainable policy - is not dead. Many debtors genuinely face unsustainable fiscal paths, and a coordination service is genuinely performed. What the selectivity evidence shows is that the discipline is not the mandate's instrument but a positional one, so the honest classification is tangled_rope rather than rope: real coordination and asymmetric extraction share one structure. The case for snare would be strong if the coordination output could be shown to be dispensable - for example if bond pricing and collective action clauses alone could coordinate creditors, leaving conditionality as pure cover. The case for rope would be strong if waiver decisions tracked fundamentals rather than strategic value. Neither demonstration exists, which is why the claim stays tangled_rope while the metrics record substantial extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the structural_adjustment_conditionalities kernel. What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the emitted constraint family: the creditor_coordination_reading relocates the disagreement to the epistemic quality of program design (whether conditionality improves policy), the debtor_extraction_reading relocates it to the universality of extraction (all debtors are treated alike as victims), and this reading locates it at the distribution of enforcement across debtors by geopolitical position.',
    'If a sibling reading were adopted, the victim set would change from geopolitically selected debtors to all debtors (extraction reading) or to none (coordination reading), and the claimed type would move from tangled_rope toward snare or toward rope respectively.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'One reading of the conditionalities kernel: hybrid selectivity, disagreement located at enforcement distribution.').

omega_variable(
    selectivity_vs_fundamentals,
    'Does enforcement intensity track geopolitical alignment, or does it track repayment capacity and macroeconomic fundamentals?',
    'Matched comparison of conditionality counts, waiver rates, and program interruptions for debtors with similar fiscal and external indicators but different strategic value, plus the record of board-level waiver decisions.',
    'If fundamentals explain most of the variance, this reading collapses toward the creditor-coordination reading and extractiveness should be revised downward. If alignment explains it, the extraction is positionally targeted and the tangled_rope classification holds with higher suppression.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selectivity_vs_fundamentals, empirical, 'Whether the observed selectivity is geopolitical or economic in origin.').

omega_variable(
    compliance_mechanism,
    'Is debtor compliance structural (no alternative source of foreign exchange) or internalized (a technocratic consensus inside finance ministries that there is no alternative)?',
    'Observe policy persistence after credit access is restored, and the behavior of finance ministries in countries with an alternative creditor available.',
    'If internalized, base suppression understates the constraint''s hold and the exit options of debtor technocrats should be read as identity_locked rather than constrained.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(compliance_mechanism, empirical, 'Structural versus internalized suppression mechanism in debtor states.').

omega_variable(
    austerity_incidence,
    'Do the costs of adjustment fall on debtor-state residents generally, or on specific coalitions such as subsidy recipients, public employees, and urban formal workers?',
    'Household survey and incidence analysis across program countries, comparing pre- and post-program consumption and service access.',
    'A concentrated incidence would sharpen the victim set and push exposed coalitions further toward the full-target end; a general incidence would spread the cost across the whole debtor population and lower the per-seat directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(austerity_incidence, empirical, 'The distribution of adjustment costs within debtor societies.').

omega_variable(
    waiver_as_valve_or_corrosion,
    'Do strategic waivers stabilize the system by keeping important debtors inside the institutional framework, or corrode it by revealing the discipline as discretionary?',
    'Track whether waivers are followed by sustained repayment and re-entry, or by repeated extensions and eventual restructuring, across strategic and non-strategic programs.',
    'If waivers stabilize, part of the measured extraction is the price of the coordination function and theater should be read lower. If they corrode, the theater ratio rises and the coordination story weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(waiver_as_valve_or_corrosion, preference, 'Whether selective waivers preserve or undermine the coordination function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(structural_adjustment_conditionalities__hybrid_selectivity_reading, 1982, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stru_tr_t1982, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 1982, 0.18).
narrative_ontology:measurement(stru_tr_t1990, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 1990, 0.28).
narrative_ontology:measurement(stru_tr_t1998, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 1998, 0.36).
narrative_ontology:measurement(stru_tr_t2008, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 2008, 0.44).
narrative_ontology:measurement(stru_tr_t2016, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 2016, 0.52).
narrative_ontology:measurement(stru_tr_t2024, structural_adjustment_conditionalities__hybrid_selectivity_reading, theater_ratio, 2024, 0.58).

% Extraction over time
narrative_ontology:measurement(stru_be_t1982, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 1982, 0.58).
narrative_ontology:measurement(stru_be_t1990, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 1990, 0.7).
narrative_ontology:measurement(stru_be_t1998, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 1998, 0.72).
narrative_ontology:measurement(stru_be_t2008, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 2008, 0.64).
narrative_ontology:measurement(stru_be_t2016, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 2016, 0.69).
narrative_ontology:measurement(stru_be_t2024, structural_adjustment_conditionalities__hybrid_selectivity_reading, base_extractiveness, 2024, 0.73).

% Suppression requirement over time
narrative_ontology:measurement(stru_su_t1982, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 1982, 0.55).
narrative_ontology:measurement(stru_su_t1990, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 1990, 0.68).
narrative_ontology:measurement(stru_su_t1998, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 1998, 0.72).
narrative_ontology:measurement(stru_su_t2008, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 2008, 0.6).
narrative_ontology:measurement(stru_su_t2016, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 2016, 0.66).
narrative_ontology:measurement(stru_su_t2024, structural_adjustment_conditionalities__hybrid_selectivity_reading, suppression_requirement, 2024, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(structural_adjustment_conditionalities__hybrid_selectivity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__hybrid_selectivity_reading, structural_adjustment_conditionalities__creditor_coordination_reading).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__hybrid_selectivity_reading, structural_adjustment_conditionalities__debtor_extraction_reading).

% DUAL FORMULATION NOTE:
% Decomposition of the structural_adjustment_conditionalities kernel into three readings, each a separate constraint with its own epsilon over the same standing arrangement. The creditor_coordination_reading assesses the arrangement as a low-extraction coordination service; the debtor_extraction_reading assesses it as high-extraction, universally imposed; this hybrid_selectivity_reading assesses it as high-extraction but positionally allocated, with genuine coordination and asymmetric enforcement in the same structure. The readings are linked because each is cited as evidence against the others: the waiver record is the shared empirical object.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
