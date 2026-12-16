% ============================================================================
% CONSTRAINT STORY: versailles_reparations_clauses__punitive_liability_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [HISTORICAL_DORMANT]
% ============================================================================

:- module(constraint_versailles_reparations_clauses__punitive_liability_reading, []).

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
 *   constraint_id: versailles_reparations_clauses__punitive_liability_reading
 *   human_readable: Article 231 War-Liability and Quasi-Unlimited Reparations Claim
 *   domain: international_relations/legal_history/political_economy
 *
 * SUMMARY:
 *   The reparations clauses of the Treaty of Versailles, read through their
 *   punitive-liability interpretation: Article 231 attributes the war and its
 *   damage to Germany, and the creditor governments treated that attribution
 *   as the legal ground for a claim on the total cost of the war. The claim
 *   is administered by the Reparation Commission and backed by occupation,
 *   customs control and sanctions. German fiscal sovereignty is pledged to an
 *   external obligation: the German state collects from its citizens and
 *   remits abroad, while the creditor states and the war-debt creditors
 *   receive the flow. The reading is assessed on the standing arrangement it
 *   interprets, not on the settlement it would prefer: the metrics describe
 *   an enforced payment regime whose extractive intensity peaks in 1923 and
 *   decays through the Dawes, Young and Lausanne restructuring.
 *
 * KEY AGENTS:
 *   - reparation_commission: agenda setter (institutional/constrained) - assesses default, fixes schedules, controls receipts
 *   - allied_creditor_states: primary beneficiary (institutional/mobile) - collect payments for reconstruction and debt service
 *   - inter_allied_debt_creditors: beneficiary (powerful/mobile) - receive the war-debt service that reparations fund
 *   - german_government: primary target and domestic collection agent (organized/constrained) - administers taxes and note issue against an external claim
 *   - german_workers_and_taxpayers: primary target (powerless/trapped) - bear the taxes, wage compression and inflation
 *   - german_reichstag_opposition: excluded voice (organized/constrained) - would repudiate the war-guilt attribution but has no seat
 *   - reparations_economic_historians: analytical observer (analytical/analytical) - reconstructs the transfer and its incidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(versailles_reparations_clauses__punitive_liability_reading, 0.82).
domain_priors:suppression_score(versailles_reparations_clauses__punitive_liability_reading, 0.85).
domain_priors:theater_ratio(versailles_reparations_clauses__punitive_liability_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__punitive_liability_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__punitive_liability_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(versailles_reparations_clauses__punitive_liability_reading, resistance, 0.74).

% --- Constraint claim ---
narrative_ontology:constraint_claim(versailles_reparations_clauses__punitive_liability_reading, tangled_rope).
narrative_ontology:human_readable(versailles_reparations_clauses__punitive_liability_reading, "Article 231 War-Liability and Quasi-Unlimited Reparations Claim").
narrative_ontology:topic_domain(versailles_reparations_clauses__punitive_liability_reading, "international_relations/legal_history/political_economy").

domain_priors:requires_active_enforcement(versailles_reparations_clauses__punitive_liability_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(versailles_reparations_clauses__punitive_liability_reading, '25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21').
narrative_ontology:cs_kernel_codification('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', fixed_text).
narrative_ontology:cs_authority_grounding('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', extraction).
narrative_ontology:cs_interpretation_layer_present('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21').
narrative_ontology:cs_reading_relation('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', versailles_reparations_clauses__limited_responsibility_reading, forecloses).
narrative_ontology:cs_reading_relation('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', versailles_reparations_clauses__repudiation_reading, influences).
narrative_ontology:cs_axiom('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', foundational, war_causation_grounds_total_cost_liability).
narrative_ontology:cs_axiom_status(war_causation_grounds_total_cost_liability, holdable).
narrative_ontology:cs_axiom_grounding('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', war_causation_grounds_total_cost_liability, deontological).
narrative_ontology:cs_axiom('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', foundational, article_231_grounds_quasi_unlimited_claim).
narrative_ontology:cs_axiom_status(article_231_grounds_quasi_unlimited_claim, overridden).
narrative_ontology:cs_axiom_grounding('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', article_231_grounds_quasi_unlimited_claim, conventional).
narrative_ontology:cs_reference_frame('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', total_war_cost_liability_framework).
narrative_ontology:cs_drift_state('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', post_lausanne_settlement, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('25fe2b8f-00fc-4063-a9d2-c57ecf5c5f21', '').
narrative_ontology:cs_kernel_id(versailles_reparations_clauses__punitive_liability_reading, versailles_reparations_clauses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__punitive_liability_reading, allied_creditor_states).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__punitive_liability_reading, inter_allied_debt_creditors).
narrative_ontology:constraint_victim(versailles_reparations_clauses__punitive_liability_reading, german_workers_and_taxpayers).
narrative_ontology:constraint_victim(versailles_reparations_clauses__punitive_liability_reading, german_government).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The inter-allied body created by the treaty. It assesses German default, fixes payment schedules and in-kind deliveries, controls receipts during the enforcement phases, and adjudicates disputes among the creditors. It cannot leave the arrangement it administers: its authority exists only while the claim exists, and its members answer to creditor governments whose claims diverge.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, reparation_commission, agenda_setter,
    institutional, generational, constrained, continental).

% France, Britain, Belgium, Italy and the other claimants. They receive payments in gold, coal and goods and apply the receipts to reconstruction of the devastated regions and to service of their war debts. They can restructure the claim when enforcement costs rise, and each has different priorities, so they benefit from the punitive framing that keeps the claim open while its terms shift.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, allied_creditor_states, beneficiary,
    institutional, generational, mobile, global).

% The United States Treasury and private holders of inter-allied war debt. They hold no reparations claim, but the reparations flow services the debts the Allies owe them, so they collect whether or not Germany's capacity supports both burdens. Their position is insulated: they can insist on debt service while remaining outside the reparations negotiation.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, inter_allied_debt_creditors, beneficiary,
    powerful, generational, mobile, global).

% The Weimar state. It signs under protest, then administers the domestic collection that funds the payments: consumption and income taxes, railway and industrial bonds, and Reichsbank note issue. It negotiates restructuring and can obstruct, but unilateral repudiation brings occupation and sanctions, so its fiscal sovereignty is pledged to an external claim with no unilateral exit.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, german_government, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(versailles_reparations_clauses__punitive_liability_reading, german_government, agenda_setter).

% German wage-earners and consumers. They pay through indirect taxes, compressed wages and the inflation that transfers their savings to the state and to debtors. They cannot leave the currency or the tax base, and their protest is mediated by parties and unions that have no standing with the Reparation Commission. The 1923 hyperinflation wipes out their savings while the foreign claim persists in gold terms.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, german_workers_and_taxpayers, payer,
    powerless, biographical, trapped, national).

% The parties and deputies who reject the war-guilt clause and the payment schedules. They can speak in the Reichstag and in the press but hold no seat on the Reparation Commission or at the Allied conferences; their objection is recorded as a protest rather than as a negotiating position. They would repudiate the moral attribution if they could, and their exclusion keeps the punitive interpretation administratively stable.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, german_reichstag_opposition, excluded,
    organized, biographical, constrained, national).

% Scholars who reconstruct the payment flows, the transfer problem and the incidence of the claim. They take no part in the payment and bear none of its costs; they can see both the creditor and the payer sides, including the circular structure by which foreign loans funded the payments.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__punitive_liability_reading, reparations_economic_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(versailles_reparations_clauses__punitive_liability_reading, allied_creditor_states).
narrative_ontology:fixing_cost_class(versailles_reparations_clauses__punitive_liability_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a single inter-allied claims process for war damage and reconstruction and links reparations receipts to inter-allied war-debt service, replacing a multiplicity of bilateral claims with one adjudicated schedule and a common payment mechanism.
% TRANSFER_FUNCTION: Moves gold, coal, rolling stock, industrial bonds, customs receipts and Reichsbank-issued foreign currency from German taxpayers through the German state to the Allied creditor governments, and onward from those governments to their war-debt creditors.
% ABSENT_VOICES: The German parliamentary opposition and the German public, excluded from the 1919 negotiation and from the Reparation Commission's proceedings; they argue that the war-guilt clause is a unilateral moral judgment dressed as law and that the schedule exceeds capacity. Colonial populations whose territories and manpower were drawn into the war had no seat at all. The German government's protest note was filed, not heard.
% DISAPPEARANCE_RATIONALE: If the Article 231 liability and its payment machinery vanished in 1921, the French and Belgian reconstruction budgets, the inter-allied debt settlements, the currency politics of the 1920s and the political trajectory of the Weimar Republic all change: without the Ruhr occupation and the hyperinflation the early constituency of the nationalist right is different, and European financial diplomacy reorganizes around bilateral debt instead of a reparations clearing system.
% FOUNDING_PROBLEM: Finance reconstruction of the war-devastated regions and allocate the enormous inter-allied war debt, while fixing a legal attribution of responsibility for a war that had destroyed four empires.
% FOUNDING_PROBLEM_CORROBORATION: The Allied governments attest that the problem is live: the damage and the debts are real. Outside the beneficiary set, Keynes and the transfer-problem literature attest that the payment claim was not a solvable financing problem but a circular one; German historians and the Reichstag opposition attest it as an imposed liability; and the 1953 London Debt Agreement, negotiated by creditors who had already renounced reparations, attests that capacity-limited settlement rather than punitive liability was the durable solution.
narrative_ontology:disappearance_verdict(versailles_reparations_clauses__punitive_liability_reading, world_rearranges).
narrative_ontology:founding_problem_status(versailles_reparations_clauses__punitive_liability_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(versailles_reparations_clauses__punitive_liability_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(versailles_reparations_clauses__punitive_liability_reading, 'none', 1).
narrative_ontology:epsilon_provenance(versailles_reparations_clauses__punitive_liability_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(versailles_reparations_clauses__punitive_liability_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(versailles_reparations_clauses__punitive_liability_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(versailles_reparations_clauses__punitive_liability_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope: the arrangement solves a real coordination problem (one inter-allied claims process, a common payment mechanism, and the link between reparations receipts and war-debt service) while extracting asymmetrically from German payers, and it required active enforcement to hold. The metrics are authored independently of the claim and sit closer to the snare end of the spectrum than the reading's own account would admit: extractiveness is high (0.82) because the claim is fixed in gold marks and is not indexed to capacity; suppression is higher (0.85) because payment is backed by occupation and the threat of further sanctions; theater is moderate (0.30) because after 1924 the payment stream was substantially funded by foreign loans, so an increasing share of the operation was the performance of payment rather than a net transfer. Accessibility collapse is moderate (0.52) - exit was possible but costly - and resistance is high (0.74). Base properties are assessed over the operative interval at its enforced peak, not at its endpoint; the measurement series traces the full lifecycle on a single shared grid (t = 0, 4, 5, 10, 13, 30 for every tracked metric, one unit per year from 1919), so the 1923 peak, the 1924 restructuring and the 1932 collapse are all dated on the same axis. The gain flow is attributed to the Allied creditor states as the direct recipients, and the cost of fixing is prohibitive: German unilateral repudiation met occupation, while creditor cancellation meant writing off the receipts that funded reconstruction and war-debt service.
 *
 * PERSPECTIVAL GAP:
 *   From the creditor seat the arrangement is a lawful settlement of damages and of debts contracted in a common war, and German obstruction is the source of instability. From the German payer seat the same machinery is an external claim on fiscal sovereignty, enforced by occupation and made payable only by inflation, with the war-guilt clause as the moral cover for a schedule no economy could transfer. The engine computes this divergence from the power and exit data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The Allied creditor states and the inter-allied debt creditors are declared beneficiaries: the payment flow terminates with them, and their mobile exit reflects their ability to restructure or suspend the claim. German workers and taxpayers are declared victims with trapped exit: they cannot leave the tax base or the currency. The German government is also declared a victim, with constrained exit: it can obstruct, inflate or negotiate, but unilateral repudiation invites occupation, so it sits nearer the target end than a sovereign with full discretion would. The Reparation Commission administers without collecting and is declared in neither list; the Reichstag opposition is excluded rather than targeted, and the historians occupy the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two errors. The first is reading the punitive claim as pure coordination: the arrangement does coordinate (a single claims process, the debt linkage, the reconstruction of the devastated regions), but after 1924 the payment stream is not a net resource transfer, since it is funded by loans that German borrowers must service. The rising theater ratio tracks that substitution of performance for function. The second is reading it as pure extraction with no function at all: the reconstruction claims and the inter-allied debts were real obligations, and the settlement machinery produced a durable administrative structure. Tangled rope records both. The mandate outlived its function: by 1931 the claim's continuation served the loan cycle and the political stake in the war-guilt attribution more than any live reconstruction problem, and the 1932 settlement conceded the point. The R5 genealogy interview is designed to surface exactly that mismatch.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the punitive_liability_reading diverge structurally from the limited_responsibility_reading and the repudiation_reading of the same kernel?',
    'Compare the readings on the two contested elements: (a) whether Article 231''s attribution is a moral judgment grounding total-cost liability or a legal formality; (b) whether German capacity bounds the obligation. The London Schedule''s A/B/C bond structure, the Dawes and Young negotiations and the Lausanne settlement are the shared evidentiary record.',
    'Under the limited_responsibility_reading, extractiveness falls sharply and the constraint moves toward rope; under the repudiation_reading the obligation is void and the arrangement is pure coercion without a coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where this reading diverges from its sibling readings of the Versailles reparations kernel.').

omega_variable(
    capacity_versus_liability_priority,
    'Could Germany have paid the scheduled claim in real terms without destroying its currency and economy, and does capacity therefore bound the obligation as a matter of fact?',
    'Balance-of-payments reconstruction of the 1924-1930 loan cycle, comparison of the Dawes annuities against German net capital inflow, and the transfer-problem literature; the 1923 hyperinflation is the natural experiment.',
    'If the transfer was infeasible without continuous foreign lending, the quasi-unlimited claim is an extraction whose persistence depended on coercion and on a circular loan structure rather than on any real resource transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_versus_liability_priority, empirical, 'Whether the payment schedule exceeded Germany''s real capacity to transfer.').

omega_variable(
    net_beneficiary_incidence,
    'Did the net gain from reparations accrue to the Allied creditor states, or pass through them to the inter-allied war-debt creditors and private lenders?',
    'Consolidated accounting of reparations receipts against Allied war-debt payments, reconstruction expenditure and Dawes loan subscriptions, tracing the circular flow across 1924-1931.',
    'If the Allied states were conduits rather than net beneficiaries, the beneficiary set should shift upward in the chain and the coordination framing weakens: the arrangement is better described as a debt-collection mechanism than as a reconstruction settlement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(net_beneficiary_incidence, empirical, 'Where the net gains from the reparations flow actually landed.').

omega_variable(
    war_guilt_attribution,
    'Does the attribution of unique moral responsibility to Germany for the war survive historical scrutiny, or was it a political judgment embedded in the treaty text?',
    'Historiographical assessment from the Fischer controversy onward, including the 2014 German foreign ministry commission report, compared with the treaty''s drafting record and the German white-book protests.',
    'If sole-guilt is not sustainable, the moral ground of the punitive reading weakens and the liability claim becomes a distributive bargain among belligerents rather than a corrective obligation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(war_guilt_attribution, conceptual, 'The historiographical standing of the war-guilt attribution that grounds the punitive reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(versailles_reparations_clauses__punitive_liability_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vers_tr_t0, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(vers_tr_t4, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(vers_tr_t5, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 5, 0.35).
narrative_ontology:measurement(vers_tr_t10, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 10, 0.45).
narrative_ontology:measurement(vers_tr_t13, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 13, 0.6).
narrative_ontology:measurement(vers_tr_t30, versailles_reparations_clauses__punitive_liability_reading, theater_ratio, 30, 0.75).

% Extraction over time
narrative_ontology:measurement(vers_be_t0, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(vers_be_t4, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 4, 0.9).
narrative_ontology:measurement(vers_be_t5, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 5, 0.72).
narrative_ontology:measurement(vers_be_t10, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(vers_be_t13, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 13, 0.3).
narrative_ontology:measurement(vers_be_t30, versailles_reparations_clauses__punitive_liability_reading, base_extractiveness, 30, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(vers_su_t0, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(vers_su_t4, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 4, 0.95).
narrative_ontology:measurement(vers_su_t5, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 5, 0.6).
narrative_ontology:measurement(vers_su_t10, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 10, 0.45).
narrative_ontology:measurement(vers_su_t13, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 13, 0.3).
narrative_ontology:measurement(vers_su_t30, versailles_reparations_clauses__punitive_liability_reading, suppression_requirement, 30, 0.1).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(versailles_reparations_clauses__punitive_liability_reading, resource_allocation).
narrative_ontology:affects_constraint(versailles_reparations_clauses__punitive_liability_reading, versailles_reparations_clauses__limited_responsibility_reading).
narrative_ontology:affects_constraint(versailles_reparations_clauses__punitive_liability_reading, versailles_reparations_clauses__repudiation_reading).

% DUAL FORMULATION NOTE:
% The Versailles reparations clauses decompose into three readings of one kernel: punitive_liability (this story), limited_responsibility, and repudiation. They share a referent - the standing arrangement under contest - and differ in extractiveness because each reading attributes a different scope to the obligation: quasi-unlimited liability, capacity-bounded liability, or no liability. The readings are linked rather than merged, since a single story cannot carry three different epsilon values for the same clause.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
