% ============================================================================
% CONSTRAINT STORY: transition_causality__hybrid_trigger_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_transition_causality__hybrid_trigger_reading, []).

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
 *   constraint_id: transition_causality__hybrid_trigger_reading
 *   human_readable: Dollar-Gold Reserve Standard and Its Managed Transition (Hybrid Trigger Reading)
 *   domain: monetary_economics/international_finance
 *
 * SUMMARY:
 *   The constraint is the dollar-gold reserve standard that governed postwar
 *   international money: foreign monetary authorities could redeem dollar
 *   holdings at $35 an ounce, other currencies fixed parities against the
 *   dollar, and the IMF administered the parity rules. Through the 1960s
 *   dollar liabilities held abroad outran the gold stock many times over.
 *   That is the Triffin structure: the liquidity the world needed was also a
 *   set of claims that could not all be honored, so confidence in the peg
 *   eroded in proportion to the system's success. This reading treats the
 *   structure as slow-burning rather than self-actualizing. The transition to
 *   floating required contingent trigger events on a particular schedule: the
 *   Vietnam War fiscal shock and the inflation it produced, French gold
 *   redemption under de Gaulle, sterling's 1967 devaluation, and private gold
 *   speculation that broke the London Gold Pool in 1968. What followed was
 *   path-dependent: Nixon's August 1971 suspension of convertibility, the
 *   Smithsonian attempt to re-peg, and the 1973 float. The arrangement was
 *   also genuinely coordinating: it anchored exchange rates, provided trade
 *   liquidity, and gave the reserve center lender-of-last-resort capacity,
 *   while transferring seigniorage and inflation costs to foreign dollar
 *   holders and wage earners and imposing adjustment discipline on deficit
 *   countries that lacked the reserve privilege.
 *
 * KEY AGENTS:
 *   - us_treasury: reserve issuer and gold-window administrator (institutional/arbitrage) - collects seigniorage and sets convertibility policy
 *   - federal_reserve: monetary authority and swap-line operator (institutional/constrained) - finances deficits and defends parities
 *   - imf: parity administrator and SDR creator (institutional/constrained)
 *   - us_defense_establishment: war financier (institutional/constrained) - receives deficit financing without tax adjustment
 *   - us_commercial_banks: eurodollar intermediaries (organized/mobile)
 *   - west_german_exporters: competitive beneficiaries of the DM parity (organized/mobile)
 *   - banque_de_france: principal gold redeemer and dollar holder (institutional/constrained)
 *   - bundesbank: dollar-reserve holder resisting revaluation (institutional/constrained)
 *   - bank_of_england: sterling reserve manager (institutional/constrained)
 *   - us_wage_earners: domestic inflation bearers (moderate/constrained)
 *   - peripheral_deficit_countries: adjustment-disciplined borrowers (powerless/trapped)
 *   - developing_country_caucus: SDR-link advocates outside the G10 (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(transition_causality__hybrid_trigger_reading, 0.64).
domain_priors:suppression_score(transition_causality__hybrid_trigger_reading, 0.58).
domain_priors:theater_ratio(transition_causality__hybrid_trigger_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(transition_causality__hybrid_trigger_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(transition_causality__hybrid_trigger_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(transition_causality__hybrid_trigger_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(transition_causality__hybrid_trigger_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(transition_causality__hybrid_trigger_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(transition_causality__hybrid_trigger_reading, tangled_rope).
narrative_ontology:human_readable(transition_causality__hybrid_trigger_reading, "Dollar-Gold Reserve Standard and Its Managed Transition (Hybrid Trigger Reading)").
narrative_ontology:topic_domain(transition_causality__hybrid_trigger_reading, "monetary_economics/international_finance").

domain_priors:requires_active_enforcement(transition_causality__hybrid_trigger_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(transition_causality__hybrid_trigger_reading, '597d1d26-558d-4ba5-b568-7302c23327d9').
narrative_ontology:cs_kernel_codification('597d1d26-558d-4ba5-b568-7302c23327d9', formalized).
narrative_ontology:cs_authority_grounding('597d1d26-558d-4ba5-b568-7302c23327d9', extraction).
narrative_ontology:cs_interpretation_layer_present('597d1d26-558d-4ba5-b568-7302c23327d9').
narrative_ontology:cs_reading_relation('597d1d26-558d-4ba5-b568-7302c23327d9', transition_causality__contingent_choice_reading, coexists_with).
narrative_ontology:cs_reading_relation('597d1d26-558d-4ba5-b568-7302c23327d9', transition_causality__overdetermined_collapse_reading, influences).
narrative_ontology:cs_axiom('597d1d26-558d-4ba5-b568-7302c23327d9', foundational, structural_contradiction_requires_trigger_actualization).
narrative_ontology:cs_axiom_status(structural_contradiction_requires_trigger_actualization, holdable).
narrative_ontology:cs_axiom_grounding('597d1d26-558d-4ba5-b568-7302c23327d9', structural_contradiction_requires_trigger_actualization, empirically_contingent).
narrative_ontology:cs_axiom('597d1d26-558d-4ba5-b568-7302c23327d9', secondary, trigger_timing_shifts_collapse_path_without_indefinite_stability).
narrative_ontology:cs_axiom_status(trigger_timing_shifts_collapse_path_without_indefinite_stability, holdable).
narrative_ontology:cs_axiom_grounding('597d1d26-558d-4ba5-b568-7302c23327d9', trigger_timing_shifts_collapse_path_without_indefinite_stability, empirically_contingent).
narrative_ontology:cs_reference_frame('597d1d26-558d-4ba5-b568-7302c23327d9', gold_convertibility_par_value_regime).
narrative_ontology:cs_drift_state('597d1d26-558d-4ba5-b568-7302c23327d9', post_smithsonian_float, gap(codification_collapse, severe, true)).
narrative_ontology:cs_created_at('597d1d26-558d-4ba5-b568-7302c23327d9', '').
narrative_ontology:cs_kernel_id(transition_causality__hybrid_trigger_reading, transition_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(transition_causality__hybrid_trigger_reading, us_treasury).
narrative_ontology:constraint_beneficiary(transition_causality__hybrid_trigger_reading, us_commercial_banks).
narrative_ontology:constraint_beneficiary(transition_causality__hybrid_trigger_reading, us_defense_establishment).
narrative_ontology:constraint_beneficiary(transition_causality__hybrid_trigger_reading, west_german_exporters).
narrative_ontology:constraint_victim(transition_causality__hybrid_trigger_reading, banque_de_france).
narrative_ontology:constraint_victim(transition_causality__hybrid_trigger_reading, bundesbank).
narrative_ontology:constraint_victim(transition_causality__hybrid_trigger_reading, bank_of_england).
narrative_ontology:constraint_victim(transition_causality__hybrid_trigger_reading, us_wage_earners).
narrative_ontology:constraint_victim(transition_causality__hybrid_trigger_reading, peripheral_deficit_countries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the dollar liabilities that foreign central banks hold as reserves, administers the gold window at $35 an ounce, and decides when convertibility is honored, negotiated, or suspended. The reserve role lowers its borrowing costs and lets it finance deficits without the adjustment other countries undergo. Its option set is the widest in the system: it can reprice gold, restrict outflows, or close the window unilaterally.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, us_treasury, agenda_setter,
    institutional, generational, arbitrage, global).

% Sets dollar credit conditions and operates the swap lines that lend dollars to other central banks defending their parities. It is bound by the gold parity and by the fiscal demands of the Vietnam buildup, and it manages the tension between domestic credit needs and the reserve-currency commitment.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, federal_reserve, agenda_setter,
    institutional, generational, constrained, national).

% Administers par values and approves parity changes, provides short-term credit to deficit members, and creates SDRs as a negotiated substitute for both gold and dollars. It holds the formal rule-making role but has little leverage over the reserve issuer, so its technical output is a compromise that satisfies neither the Treasury nor the European creditors.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, imf, agenda_setter,
    institutional, generational, constrained, global).

% Conducts the Vietnam War and depends on deficit financing rather than tax increases. Dollar reserve demand lets the war be financed at lower cost and with less political resistance than an explicit tax bill would have generated; it does not administer the monetary rules and is not the party that negotiates convertibility.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, us_defense_establishment, beneficiary,
    institutional, immediate, constrained, national).

% Intermediates the growing offshore dollar deposits of the eurodollar market, lends dollars abroad, and profits from the reserve currency's franchise and from circumventing domestic capital controls. They can move between domestic and offshore markets, so their exposure to the parity is limited relative to the central banks that hold the reserves they create.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, us_commercial_banks, beneficiary,
    organized, biographical, mobile, global).

% Sell into world markets with a DM parity held below their competitive level, so they collect the export benefit of the fixed rate. They resist revaluation, which would compress their margins, and their interests diverge from the Bundesbank's, since the central bank accumulates the dollar reserves their sales generate.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, west_german_exporters, beneficiary,
    organized, biographical, mobile, global).

% Holds large dollar reserves and redeems them for gold, arguing that the United States is exporting inflation and paying for its deficits with claims on French savings. Redemption is the strongest exit available, but full exit would break the system that supports French trade, so its position is a constrained contest rather than a clean departure.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, banque_de_france, payer,
    institutional, generational, constrained, national).

% Accumulates dollar reserves from the German trade surplus and resists revaluation because the government and exporters oppose it. It bears the devaluation risk on its dollar holdings while the same parity benefits German exporters, and it faces speculative inflows it cannot sterilize indefinitely.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, bundesbank, payer,
    institutional, generational, constrained, national).

% Manages sterling's role as a second reserve currency for the sterling area, defends the parity with borrowed dollars and IMF credit, and is forced to devalue in 1967. It bears the adjustment costs that the reserve issuer does not, and its reserve-holding clients in the sterling area share the losses.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, bank_of_england, payer,
    institutional, generational, constrained, global).

% Bear the inflation produced by deficit financing and the Vietnam buildup. They have no seat at the monetary table, their real wages erode while the reserve privilege lowers the government's financing costs, and their constrained position means the costs stay with them after the system's rules change.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, us_wage_earners, payer,
    moderate, biographical, constrained, national).

% Run deficits that must be adjusted because their currencies are not held as reserves. They negotiate IMF stabilization programs, cut spending, and devalue while their dollar debts grow, and they have no reserve privilege to finance a longer adjustment. Their position is the most exposed in the story: the rules are written by creditors and by the reserve issuer.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, peripheral_deficit_countries, payer,
    powerless, biographical, trapped, global).

% Argues in UNCTAD and the UN for a link between SDR creation and development finance, and for adjustment that applies to surplus countries and the reserve issuer as well as to deficit countries. It is organized but not seated in the G10 where the transition is actually negotiated, so its objection is registered outside the room.
narrative_ontology:constraint_stakeholder(transition_causality__hybrid_trigger_reading, developing_country_caucus, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(transition_causality__hybrid_trigger_reading, us_treasury).
narrative_ontology:fixing_cost_class(transition_causality__hybrid_trigger_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a common nominal anchor across countries: parities against the dollar, dollar reserves for settlement, IMF credit for imbalances, and lender-of-last-resort capacity at the reserve center, solving the postwar problem of inconvertible currencies, fragmented payments, and inadequate trade liquidity.
% TRANSFER_FUNCTION: Moves real resources and seigniorage from foreign dollar holders and inflation-exposed wage earners to the reserve issuer and dollar-area financial institutions: the United States finances deficits, including the Vietnam War, by issuing liabilities that foreign central banks hold as reserves, while deficit countries without the reserve privilege absorb adjustment through IMF conditionality.
% ABSENT_VOICES: Developing-country representatives (seated only as excluded in this story) argue that SDR creation should be linked to development finance and that adjustment falls hardest on countries without reserve-currency privilege; they are heard at UNCTAD but not at the G10 table. Peripheral borrowers and US wage earners bear the same costs without a negotiating seat.
% DISAPPEARANCE_RATIONALE: Parities, reserve composition, the eurodollar market, and central-bank operating rules all reorganized around floating after 1971-73, and the dollar kept its reserve role without gold backing. The rearrangement is real even under this reading's claim that a different trigger timing would have produced a different date and a different path.
% FOUNDING_PROBLEM: Interwar monetary disorder and the postwar dollar shortage: the need for a stable exchange-rate anchor, an adequate reserve asset, and lender-of-last-resort capacity to rebuild trade after the Depression and the war.
% FOUNDING_PROBLEM_CORROBORATION: IMF surveillance documents and Triffin's testimony attest that the dollar-shortage framing had inverted into a glut by the mid-1960s; Banque de France and Bundesbank statements attest that the founding problem had become excess dollar creation; the US Treasury attests that the anchor problem remains live. No single source outside the benefiting parties settles which problem is the founding one, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(transition_causality__hybrid_trigger_reading, world_rearranges).
narrative_ontology:founding_problem_status(transition_causality__hybrid_trigger_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(transition_causality__hybrid_trigger_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(transition_causality__hybrid_trigger_reading, 'none', 1).
narrative_ontology:epsilon_provenance(transition_causality__hybrid_trigger_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(transition_causality__hybrid_trigger_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(transition_causality__hybrid_trigger_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(transition_causality__hybrid_trigger_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.64) is authored high because the reserve issuer's seigniorage and inflation tax are decoupled from the cost of providing the settlement service; it rises steadily across the interval as dollar liabilities outgrow gold. Suppression (0.58) is moderate: maintenance relied on capital controls, gold-window management, swap lines, central-bank cooperation, and IMF conditionality, and the series peaks around the 1968 gold crisis before falling as parities were abandoned. Theater ratio (0.58) is high by the end because gold-pool and swap-line activity increasingly defended a parity whose unsustainability was common knowledge. Accessibility collapse (0.52) and resistance (0.68) record that alternatives (gold, SDRs, floating, the eurodollar market) were available but costly, and that the arrangement met real resistance from reserve holders, speculators, and domestic wage earners. The hybrid reading is visible in the shape of the data: structural accumulation (monotone extractiveness) plus trigger-shaped discontinuities (the suppression peak and the post-1971 fall). The interval maps T=0 to about 1960 and T=30 to about 1975. All three tracked metrics share one grid, so every value is authored at every examined point. The claimed type is the author's structural judgment, not a reading off these metrics: the standard coordinated real payments while extracting asymmetric rents and requiring active enforcement.
 *
 * PERSPECTIVAL GAP:
 *   From the US Treasury seat the arrangement is a coordination success that it maintains for the world and that only foreign gold redemption makes look extractive; from the Banque de France seat the same arrangement exports inflation and denies Europe the reserve asset it is owed; from the peripheral borrower seat it is an adjustment regime with a lender of last resort for the center and conditionality for everyone else. The Bundesbank seat is split from German exporters by the same parity: the central bank accumulates depreciating dollars while exporters collect the competitive benefit. The engine computes these seat differences from the declared structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value demonstrably flows in: the US Treasury (reserve seigniorage and low-cost deficit financing), US commercial banks (the eurodollar franchise), the defense establishment (war finance without tax adjustment), and West German exporters (undervalued DM). Victims are declared where value demonstrably flows out: European central banks and sterling-area holders whose reserve claims were inflated away, US wage earners whose real income fell to the inflation tax, and peripheral deficit countries that absorbed adjustment. Developing-country representatives sit in the excluded seat: they would object but are not in the G10 room. Power and exit differentiate the seats: the Treasury has the widest option set (it can suspend convertibility unilaterally), while peripheral borrowers are trapped and wage earners are constrained. No directionality overrides are declared because the derivation from beneficiary/victim declarations plus exit options already distinguishes the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was interwar monetary disorder plus the postwar dollar shortage. By the mid-1960s the shortage had inverted into a glut, so the arrangement's mandate outlived its function while the arrangement persisted: the reserve issuer collected seigniorage and no European alternative (gold, SDRs) could be coordinated. That persistence is a genuine cost-asymmetry rather than pure theater: the Treasury could end convertibility at low cost to itself, while the negotiated reform that would have preserved the system - symmetric adjustment, an SDR link, a gold-price change - was prohibitive for the coalition that would have had to bear it. Reading this as pure extraction would miss the real coordination (trade and payments expanded under the standard); reading it as pure coordination would miss the asymmetric rents and the enforcement that held them. The hybrid reading keeps both terms in view and treats the transition as structure-plus-trigger rather than as either choice or inevitability.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    trigger_necessity,
    'Were the Vietnam fiscal shock and the French gold redemptions necessary triggers, or would any plausible shock have actualized the collapse at roughly the same time?',
    'Archival counterfactual analysis of gold-pool flows, dollar-overhang data, and fiscal chronologies, compared across the 1968 gold crisis and the 1971 convertibility decision.',
    'If any trigger would have done, this reading moves toward overdetermined collapse; if the specific triggers were necessary, it moves toward contingent choice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(trigger_necessity, empirical, 'Whether the named triggers were necessary or merely the first available.').

omega_variable(
    counterfactual_timing_viability,
    'Could a different trigger timing - no Vietnam escalation, an earlier gold-price adjustment, French cooperation - have extended the par-value system beyond 1973?',
    'Comparative analysis of the Smithsonian period and later fixed-rate experiments, plus archival evidence on the 1968 and 1971 decision margins.',
    'High counterfactual viability supports this reading''s medium-viability claim; low viability supports overdetermined collapse.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_timing_viability, empirical, 'How much a different trigger schedule could have delayed the transition.').

omega_variable(
    gold_run_endogeneity,
    'Were French gold redemptions an exogenous trigger or an endogenous response to the Triffin dynamics they helped actualize?',
    'Analysis of Banque de France reserve decisions against the dollar-overhang trajectory: whether redemption followed or preceded confidence shocks.',
    'If endogenous, the trigger/structure distinction weakens and the reading moves toward overdetermination; if political and exogenous, the hybrid reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gold_run_endogeneity, empirical, 'Whether the trigger was independent of the structure it triggered.').

omega_variable(
    seigniorage_incidence,
    'Did the reserve privilege accrue to the US Treasury, to US banks and corporations, or to the US economy as a whole?',
    'Decomposition of the reserve-currency benefit into financing-cost savings, bank franchise rents, and terms-of-trade effects.',
    'Determines whether the beneficiary set is right and whether gain_flow should name the Treasury or a broader seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seigniorage_incidence, empirical, 'Where the reserve-currency rents actually landed.').

omega_variable(
    kernel_reading_contest,
    'This constraint is one reading (hybrid_trigger) of the transition_causality kernel; where does the causal weight sit between structural contradiction and contingent trigger?',
    'Held open by design: each reading is generated as its own constraint with its own stable metrics, so the evidence is comparison across the readings rather than argument within one reading.',
    'If structural weight dominates, the overdetermined reading gains; if trigger timing dominates, the contingent choice reading gains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel contest this reading participates in.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(transition_causality__hybrid_trigger_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tran_tr_t0, transition_causality__hybrid_trigger_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(tran_tr_t6, transition_causality__hybrid_trigger_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(tran_tr_t12, transition_causality__hybrid_trigger_reading, theater_ratio, 12, 0.44).
narrative_ontology:measurement(tran_tr_t18, transition_causality__hybrid_trigger_reading, theater_ratio, 18, 0.5).
narrative_ontology:measurement(tran_tr_t24, transition_causality__hybrid_trigger_reading, theater_ratio, 24, 0.55).
narrative_ontology:measurement(tran_tr_t30, transition_causality__hybrid_trigger_reading, theater_ratio, 30, 0.58).

% Extraction over time
narrative_ontology:measurement(tran_be_t0, transition_causality__hybrid_trigger_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(tran_be_t6, transition_causality__hybrid_trigger_reading, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(tran_be_t12, transition_causality__hybrid_trigger_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(tran_be_t18, transition_causality__hybrid_trigger_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(tran_be_t24, transition_causality__hybrid_trigger_reading, base_extractiveness, 24, 0.63).
narrative_ontology:measurement(tran_be_t30, transition_causality__hybrid_trigger_reading, base_extractiveness, 30, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(tran_su_t0, transition_causality__hybrid_trigger_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(tran_su_t6, transition_causality__hybrid_trigger_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(tran_su_t12, transition_causality__hybrid_trigger_reading, suppression_requirement, 12, 0.64).
narrative_ontology:measurement(tran_su_t18, transition_causality__hybrid_trigger_reading, suppression_requirement, 18, 0.66).
narrative_ontology:measurement(tran_su_t24, transition_causality__hybrid_trigger_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(tran_su_t30, transition_causality__hybrid_trigger_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(transition_causality__hybrid_trigger_reading, information_standard).
narrative_ontology:affects_constraint(transition_causality__hybrid_trigger_reading, transition_causality__contingent_choice_reading).
narrative_ontology:affects_constraint(transition_causality__hybrid_trigger_reading, transition_causality__overdetermined_collapse_reading).

% DUAL FORMULATION NOTE:
% Family member of the transition_causality kernel: the readings share the Bretton Woods transition as referent and are linked so that comparison and contamination propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
