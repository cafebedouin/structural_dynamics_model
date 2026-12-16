% ============================================================================
% CONSTRAINT STORY: transition_causality__overdetermined_collapse_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_transition_causality__overdetermined_collapse_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: transition_causality__overdetermined_collapse_reading
 *   human_readable: Bretton Woods Gold-Dollar Parity Regime (Overdetermined Collapse Reading)
 *   domain: monetary_economics/political_economy/international_finance
 *
 * SUMMARY:
 *   The Bretton Woods par-value system (1944-1971) fixed exchange rates to a
 *   gold-convertible dollar and paired them with capital controls and IMF
 *   adjustment finance. This story is the overdetermined_collapse_reading of
 *   the transition_causality kernel: it holds that the 1971-73 transition was
 *   structurally inevitable because multiple reinforcing contradictions
 *   converged. The contradictions include Triffin's liquidity-confidence
 *   dilemma (reserve supply requires deficits that undermine convertibility),
 *   the gold drain (US dollar liabilities far exceeded the gold stock by
 *   1971), inflation differentials transmitted from the United States to
 *   surplus countries, the erosion of capital controls through the Eurodollar
 *   market, the adjustment asymmetry (deficit countries deflate, surplus
 *   countries resist revaluation), and the absence of a functioning
 *   reserve-diversification mechanism until the SDR's 1969 creation. This
 *   reading treats the Triffin dilemma as a mountain-like structural
 *   constraint on any reserve-currency arrangement and the fixed-parity
 *   regime as a tangled rope whose coordination function and asymmetric cost
 *   structure were driven into contradiction. Sibling readings assign the
 *   causality differently: contingent_choice_reading holds that different
 *   policy choices could have preserved the regime; hybrid_trigger_reading
 *   holds that structural accumulation required contingent triggers. All
 *   three share the same referent but produce different extraction and
 *   different victim structure; this reading authors a broad victim set
 *   because all actors inside the fixed-rate regime were constrained by it,
 *   including the reserve issuer.
 *
 * KEY AGENTS:
 *   - us_reserve_issuer_authorities: Primary beneficiary and administrator (institutional/constrained) â collects seigniorage and finances deficits, but is bound by the gold parity it runs
 *   - dollar_reserve_creditor_central_banks: Primary target (organized/constrained) â holds depreciating dollar claims and bears imported inflation and confidence risk
 *   - adjustment_bearing_wage_earners: Target (powerless/trapped) â absorbs adjustment through unemployment, wage restraint, or inflation with no parity voice
 *   - peripheral_dollar_area_economies: Target and excluded seat (powerless/constrained) â follows dollar policy without a seat at parity negotiations
 *   - eurodollar_market_banks: Secondary beneficiary (organized/arbitrage) â profits from capital controls and parity rigidities
 *   - imf_and_sdr_mechanism: Institutional administrator (institutional/constrained) â records and manages the contradictions, but cannot compel adjustment
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(transition_causality__overdetermined_collapse_reading, 0.7).
domain_priors:suppression_score(transition_causality__overdetermined_collapse_reading, 0.55).
domain_priors:theater_ratio(transition_causality__overdetermined_collapse_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(transition_causality__overdetermined_collapse_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(transition_causality__overdetermined_collapse_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(transition_causality__overdetermined_collapse_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(transition_causality__overdetermined_collapse_reading, accessibility_collapse, 0.82).
narrative_ontology:constraint_metric(transition_causality__overdetermined_collapse_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(transition_causality__overdetermined_collapse_reading, tangled_rope).
narrative_ontology:human_readable(transition_causality__overdetermined_collapse_reading, "Bretton Woods Gold-Dollar Parity Regime (Overdetermined Collapse Reading)").
narrative_ontology:topic_domain(transition_causality__overdetermined_collapse_reading, "monetary_economics/political_economy/international_finance").

domain_priors:requires_active_enforcement(transition_causality__overdetermined_collapse_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(transition_causality__overdetermined_collapse_reading, '1ceb71ae-fac8-4172-b328-29f4c4536833').
narrative_ontology:cs_kernel_codification('1ceb71ae-fac8-4172-b328-29f4c4536833', fixed_text).
narrative_ontology:cs_authority_grounding('1ceb71ae-fac8-4172-b328-29f4c4536833', distributed).
narrative_ontology:cs_reading_relation('1ceb71ae-fac8-4172-b328-29f4c4536833', transition_causality__contingent_choice_reading, forecloses).
narrative_ontology:cs_reading_relation('1ceb71ae-fac8-4172-b328-29f4c4536833', transition_causality__hybrid_trigger_reading, influences).
narrative_ontology:cs_axiom('1ceb71ae-fac8-4172-b328-29f4c4536833', foundational, multiple_reinforcing_contradictions_overdetermine_transition).
narrative_ontology:cs_axiom_status(multiple_reinforcing_contradictions_overdetermine_transition, holdable).
narrative_ontology:cs_axiom_grounding('1ceb71ae-fac8-4172-b328-29f4c4536833', multiple_reinforcing_contradictions_overdetermine_transition, empirically_contingent).
narrative_ontology:cs_axiom('1ceb71ae-fac8-4172-b328-29f4c4536833', secondary, counterfactual_policy_paths_lacked_viability).
narrative_ontology:cs_axiom_status(counterfactual_policy_paths_lacked_viability, holdable).
narrative_ontology:cs_axiom_grounding('1ceb71ae-fac8-4172-b328-29f4c4536833', counterfactual_policy_paths_lacked_viability, empirically_contingent).
narrative_ontology:cs_created_at('1ceb71ae-fac8-4172-b328-29f4c4536833', '').
narrative_ontology:cs_kernel_id(transition_causality__overdetermined_collapse_reading, transition_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(transition_causality__overdetermined_collapse_reading, us_reserve_issuer_authorities).
narrative_ontology:constraint_beneficiary(transition_causality__overdetermined_collapse_reading, eurodollar_market_banks).
narrative_ontology:constraint_victim(transition_causality__overdetermined_collapse_reading, dollar_reserve_creditor_central_banks).
narrative_ontology:constraint_victim(transition_causality__overdetermined_collapse_reading, adjustment_bearing_wage_earners).
narrative_ontology:constraint_victim(transition_causality__overdetermined_collapse_reading, peripheral_dollar_area_economies).
narrative_ontology:constraint_vindicates(transition_causality__overdetermined_collapse_reading, triffin_dilemma).
narrative_ontology:constraint_vindicates(transition_causality__overdetermined_collapse_reading, monetary_trilemma).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the reserve currency and administers the $35 gold window. Collects seigniorage and finances deficits in its own currency, but is bound by the parity it runs: it cannot devalue without breaking the gold pledge, cannot deflate without recession, and by 1971 its dollar liabilities to foreign holders are several times its gold stock. Closing the window is the only real exit, and that is the transition itself.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, us_reserve_issuer_authorities, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(transition_causality__overdetermined_collapse_reading, us_reserve_issuer_authorities, beneficiary).

% Hold dollar reserves for Germany, Japan, France, and other surplus countries. They import US inflation under the peg, face revaluation pressure from their exporters, and can convert dollars into gold only at the cost of hastening the system's collapse. France converts aggressively; Germany revalues under speculative pressure; all are caught in the same confidence trap.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, dollar_reserve_creditor_central_banks, payer,
    organized, generational, constrained, global).

% Workers in deficit countries and in the United States who absorb adjustment through unemployment, wage restraint, or inflation. Parity decisions are made by finance ministries and central banks; they have no seat at the table. They can change jobs or organize politically, but they cannot leave the monetary order.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, adjustment_bearing_wage_earners, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(transition_causality__overdetermined_collapse_reading, adjustment_bearing_wage_earners, excluded).

% Commodity exporters and developing economies tied to the dollar. They price exports in dollars, follow US monetary policy, and absorb reserve-currency shifts as imported inflation or sudden stops. They are absent from parity negotiations and have little capacity to demand gold or revalue.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, peripheral_dollar_area_economies, payer,
    powerless, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(transition_causality__overdetermined_collapse_reading, peripheral_dollar_area_economies, excluded).

% Operate dollar deposits and lending outside US regulation. The offshore market lets them and their clients move funds around capital controls and position for parity changes; they gain from the regime's rigidities and grow as the controls leak. Their exit is mobile: they can shift between currencies and between onshore and offshore books.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, eurodollar_market_banks, beneficiary,
    organized, biographical, arbitrage, global).

% Administers par values and adjustment finance for member states, and creates the SDR in 1969 as an answer to the liquidity problem. Its authority depends on member cooperation: it cannot compel the United States to adjust or surplus countries to revalue. It is the institutional stage on which the contradictions are recorded and managed.
narrative_ontology:constraint_stakeholder(transition_causality__overdetermined_collapse_reading, imf_and_sdr_mechanism, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(transition_causality__overdetermined_collapse_reading, us_reserve_issuer_authorities).
narrative_ontology:fixing_cost_class(transition_causality__overdetermined_collapse_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a common par-value standard, a reserve asset, and a lender-of-last-resort mechanism so that postwar trade and payments can clear without competitive devaluations or a global scramble for gold.
% TRANSFER_FUNCTION: Moves seigniorage and adjustment costs: reserve-holding countries finance US deficits in dollars, deficit-country workers absorb adjustment through unemployment, wage restraint, or inflation, and the United States draws real resources against dollar liabilities whose convertibility depends on creditor restraint.
% ABSENT_VOICES: Wage earners and peripheral economies would object that adjustment falls on them while parity decisions are made by finance ministries and central banks; they are absent from the negotiating table. Labor organizations, developing-country governments, and future holders of dollar reserves have no seat in the parity decisions.
% DISAPPEARANCE_RATIONALE: If the par-value regime and its reserve machinery vanished, prices, trade finance, central bank balance sheets, and the distribution of seigniorage would reorganize; a different monetary order would have to be constructed. The 1971-73 transition is the nearest natural experiment: exchange rates floated, the dollar's official price role changed, and new institutions and markets grew up around the successor system.
% FOUNDING_PROBLEM: How to rebuild an international payments system after the gold standard's collapse and the Second World War, providing liquidity and a nominal anchor without the deflationary discipline and competitive devaluations of the 1930s.
% FOUNDING_PROBLEM_CORROBORATION: Triffin (1960) diagnosed the liquidity-confidence problem from outside the US Treasury; Bundesbank and Banque de France officials attest the confidence problem; IMF staff answered the liquidity problem with the SDR in 1969; economic historians such as Eichengreen, Bordo, and James assess the transition from outside the benefiting parties.
narrative_ontology:disappearance_verdict(transition_causality__overdetermined_collapse_reading, world_rearranges).
narrative_ontology:founding_problem_status(transition_causality__overdetermined_collapse_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(transition_causality__overdetermined_collapse_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(transition_causality__overdetermined_collapse_reading, 'none', 1).
narrative_ontology:epsilon_provenance(transition_causality__overdetermined_collapse_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(transition_causality__overdetermined_collapse_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(transition_causality__overdetermined_collapse_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(transition_causality__overdetermined_collapse_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.70 at 1971) because the regime transferred seigniorage and adjustment costs to reserve holders and wage earners while financing US deficits; it is not higher because the payments and trade coordination was real. Suppression (0.55) is the legal and institutional force holding the parity: capital controls, gold-ownership restrictions, central bank intervention, and creditor restraint; it peaked around 1965-68 with gold-pool operations and fell as Eurodollar evasion and gold demands made enforcement costly. Theater ratio (0.55) rises steadily because the gold window's convertibility became increasingly performative: dollar liabilities far exceeded gold, and the parity was maintained by creditor forbearance rather than by convertibility. Accessibility collapse (0.82) is high under this reading: deflation, gold revaluation, surplus revaluation, tighter capital controls, and SDR expansion were all considered or tried, and each was politically or economically non-viable. Resistance (0.58) reflects the real opposition: French gold demands, speculative flows, German revaluation pressure, and labor unrest. The claimed type is tangled_rope because the arrangement genuinely coordinated payments while imposing asymmetric costs and requiring active enforcement; the metrics are authored independently of that claim, and the engine's per-seat computation may diverge. All measurements share the grid 1944/1950/1958/1960/1965/1968/1971 so no metric is sampled on a different time base.
 *
 * PERSPECTIVAL GAP:
 *   The same parity looks different from each seat. From the US issuer's seat it is a liquidity service and an inescapable bind: the dollar must be supplied, and every dollar supplied weakens the gold pledge. From the creditor central banks' seat it is an inflation machine and a confidence trap: holding dollars imports US policy, converting to gold hastens collapse. From wage earners' seat it is an adjustment mechanism they do not control. From the Eurodollar banks' seat it is an arbitrage surface. The engine computes per-seat classifications from power and exit; this story does not author them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: the US issuer collects seigniorage and the Eurodollar banks collect arbitrage gains; both should derive low directionality, with the US not at the pure-beneficiary pole because it is bound by the parity it administers. Victim declarations: creditor central banks, wage earners, and peripheral economies bear costs; they should derive high directionality. Wage earners have trapped exit and powerless power, placing them nearest the full-target end; creditor banks are organized and constrained, with gold conversion as a costly exit lever, so their directionality should be high but not maximal; peripheral economies are constrained and excluded. The derivation chain, not this commentary, computes the values.
 *
 * MANDATROPHY ANALYSIS:
 *   The regime's mandate was postwar reconstruction and payments stabilization; by the late 1960s that problem was largely solved while the parity machinery persisted as a transmission belt for US inflation and a financing device for US deficits. The tangled_rope claim keeps both facts in view: calling it a pure rope would credit the coordination function and ignore the seigniorage and adjustment asymmetry; calling it a snare would ignore that trade and payments coordination was genuine and that most participants preferred the peg to the interwar alternative. The R5 interview records the founding problem as live because the reserve-provision/confidence problem survives the arrangement, while disappearance_verdict is world_rearranges because the monetary order would reorganize if the constraint vanished.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_overdetermination,
    'This is one reading of the transition_causality kernel: is the 1971-73 transition best explained by overdetermined structural contradictions, by contingent trigger events, or by policy choice? What would a sibling reading change structurally?',
    'Comparative evaluation of the three readings against the archival record: counterfactual policy analysis, timing evidence, and the substitutability of trigger events.',
    'If the contingent_choice_reading is better supported, accessibility collapse would fall and the victim structure would shift from all fixed-rate participants toward the beneficiaries of the specific policy decisions; if the hybrid_trigger_reading is better supported, the structural accumulation stands but trigger-specific evidence would carry more explanatory weight.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_locus_overdetermination, conceptual, 'Committer-axis omega: what a sibling reading of transition_causality would change.').

omega_variable(
    triffin_dilemma_mountain_or_institutional_artifact,
    'Is the Triffin liquidity-confidence dilemma a structural constraint on any reserve-currency arrangement (mountain), or an artifact of the gold-convertibility commitment and the particular institutional choices of Bretton Woods?',
    'Comparative monetary history (sterling in the 1920s-30s, the post-1971 dollar system, the Eurodollar system) and formal reserve-demand models; test whether reserve-currency arrangements without a fixed gold price exhibit the same confidence constraint.',
    'If mountain, the overdetermined reading gains structural support and the counterfactual viability estimate falls further; if artifact, the dilemma belongs to the specific gold-parity design and the contingent reading regains room.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(triffin_dilemma_mountain_or_institutional_artifact, conceptual, 'Whether the Triffin dilemma is a structural law or a design artifact.').

omega_variable(
    counterfactual_policy_viability,
    'Was any feasible policy path available that could have preserved the par-value regime: US deflation, a gold-price increase, surplus-country revaluation, tighter or smarter capital controls, or SDR-based reserve creation?',
    'Archival counterfactual analysis and simulation of each path''s political and economic costs; comparison with the Smithsonian attempt (1971-73) as the nearest actual test.',
    'If at least one path was feasible, the overdetermined reading weakens toward hybrid or contingent choice and accessibility collapse should be lower; if all paths were exhausted or non-viable, the reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_policy_viability, empirical, 'Whether counterfactual alternatives had viability.').

omega_variable(
    inevitability_narrative_beneficiaries,
    'Does the inevitability reading serve the interests of actors whose choices it naturalizes (the US reserve issuer, floating-rate financial markets), and would that change its standing as an explanation?',
    'Historiographic and rhetorical analysis of who advances inevitability accounts; comparison with participants'' own testimony (Connally, Burns, Volcker, Giscard) about choice and constraint.',
    'If the reading is motivated, its causal claim is not thereby false, but its authority as an explanation should be discounted relative to readings that name the choices; the victim structure would also shift toward the decision-makers'' beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inevitability_narrative_beneficiaries, preference, 'Whether the inevitability reading is shaped by beneficiary interests.').

omega_variable(
    victim_structure_includes_reserve_issuer,
    'Does the victim structure include the reserve issuer itself, which was constrained by the parity it administered, or only the creditors, workers, and periphery that paid for it?',
    'Directionality analysis of the issuer''s costs and benefits: gold losses, foregone devaluation, policy autonomy limits, versus seigniorage and financing privilege.',
    'If the issuer was also a target, its directionality rises toward symmetric and the beneficiary classification is partial; if not, the beneficiary reading stands and the victim set is the fixed-rate participants outside the issuer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_structure_includes_reserve_issuer, conceptual, 'Whether the reserve issuer belongs in the victim structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(transition_causality__overdetermined_collapse_reading, 1944, 1971).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tran_tr_t1944, transition_causality__overdetermined_collapse_reading, theater_ratio, 1944, 0.1).
narrative_ontology:measurement(tran_tr_t1950, transition_causality__overdetermined_collapse_reading, theater_ratio, 1950, 0.14).
narrative_ontology:measurement(tran_tr_t1958, transition_causality__overdetermined_collapse_reading, theater_ratio, 1958, 0.2).
narrative_ontology:measurement(tran_tr_t1960, transition_causality__overdetermined_collapse_reading, theater_ratio, 1960, 0.26).
narrative_ontology:measurement(tran_tr_t1965, transition_causality__overdetermined_collapse_reading, theater_ratio, 1965, 0.36).
narrative_ontology:measurement(tran_tr_t1968, transition_causality__overdetermined_collapse_reading, theater_ratio, 1968, 0.46).
narrative_ontology:measurement(tran_tr_t1971, transition_causality__overdetermined_collapse_reading, theater_ratio, 1971, 0.55).

% Extraction over time
narrative_ontology:measurement(tran_be_t1944, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1944, 0.34).
narrative_ontology:measurement(tran_be_t1950, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1950, 0.4).
narrative_ontology:measurement(tran_be_t1958, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1958, 0.46).
narrative_ontology:measurement(tran_be_t1960, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1960, 0.5).
narrative_ontology:measurement(tran_be_t1965, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1965, 0.58).
narrative_ontology:measurement(tran_be_t1968, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1968, 0.66).
narrative_ontology:measurement(tran_be_t1971, transition_causality__overdetermined_collapse_reading, base_extractiveness, 1971, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(tran_su_t1944, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1944, 0.4).
narrative_ontology:measurement(tran_su_t1950, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1950, 0.48).
narrative_ontology:measurement(tran_su_t1958, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1958, 0.54).
narrative_ontology:measurement(tran_su_t1960, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1960, 0.58).
narrative_ontology:measurement(tran_su_t1965, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1965, 0.62).
narrative_ontology:measurement(tran_su_t1968, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1968, 0.61).
narrative_ontology:measurement(tran_su_t1971, transition_causality__overdetermined_collapse_reading, suppression_requirement, 1971, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(transition_causality__overdetermined_collapse_reading, resource_allocation).
narrative_ontology:affects_constraint(transition_causality__overdetermined_collapse_reading, transition_causality__contingent_choice_reading).
narrative_ontology:affects_constraint(transition_causality__overdetermined_collapse_reading, transition_causality__hybrid_trigger_reading).

% DUAL FORMULATION NOTE:
% Constraint family transition_causality: this is the overdetermined_collapse_reading; siblings are contingent_choice_reading and hybrid_trigger_reading. All three share the referent (the Bretton Woods fixed-parity arrangement and its 1971-73 dissolution) but assign different causal weight to structure, trigger, and choice, which yields different extraction and different victim/beneficiary structure. Within this reading the Triffin liquidity-confidence dilemma is treated as a mountain-like structural constraint on reserve-currency arrangements; the fixed-parity regime is the tangled rope whose coordination and asymmetric cost structure were driven into contradiction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
