% ============================================================================
% CONSTRAINT STORY: versailles_reparations_clauses__repudiation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-31
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_versailles_reparations_clauses__repudiation_reading, []).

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
 *   constraint_id: versailles_reparations_clauses__repudiation_reading
 *   human_readable: Versailles Reparations Obligation (Repudiation Reading)
 *   domain: international_relations/legal_history/political_economy
 *
 * SUMMARY:
 *   This constraint is a reading of the Versailles reparations kernel, and it
 *   is the reading that denies the settlement's validity rather than its
 *   size. Article 231 assigned responsibility, the 1921 London Schedule fixed
 *   132 billion gold marks, and the Reparation Commission administered a
 *   regime enforced by the occupation of the Rhineland, the Ruhr operation of
 *   1923-25, and the threat of further sanctions against a disarmed state.
 *   The repudiation reading holds that a settlement dictated under duress
 *   creates no binding obligation, and that Germany owes at most token
 *   gestures; it therefore reads the legal apparatus (Article 231, the
 *   Commission, the schedules, the experts' committees) as the form of
 *   coercion rather than the administration of a legitimate debt. The reading
 *   does not deny that the transfer happened; it denies that the transfer is
 *   a debt. As a kernel reading it is one of three:
 *   punitive_liability_reading treats the same clauses as grounding a
 *   quasi-unlimited claim, limited_responsibility_reading treats them as
 *   legal formality bounding payment by capacity, and this reading treats
 *   them as void ab initio. Each instantiates a different constraint with a
 *   different Îµ and beneficiary structure; this story is only the
 *   repudiation reading.
 *
 * KEY AGENTS:
 *   - reparation_commission: agenda setter (institutional/analytical exit) - fixes and allocates the obligation; no German seat, no appeal
 *   - french_government: agenda setter and beneficiary (institutional/constrained) - largest claimant and enforcement engine, itself a debtor
 *   - british_government: beneficiary (institutional/mobile) - collects but passes receipts to the United States; prefers reduction paired with debt revision
 *   - dawes_loan_bondholders: beneficiary (organized/mobile) - private lenders whose capital circulates through the payment
 *   - german_government: payer and secondary agenda setter (organized/constrained) - administers compliance while seeking revision
 *   - german_taxpayers: primary target (powerless/trapped) - bear the tax and excise burden
 *   - german_savings_holders: primary target (powerless/trapped) - bear the currency loss when payment is made by inflation
 *   - german_heavy_industry: beneficiary and secondary payer (organized/arbitrage) - collects the depreciation subsidy, delivers coal under requisition
 *   - us_treasury: excluded creditor (institutional/mobile) - insists on inter-Allied debt repayment without a seat at the Commission
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(versailles_reparations_clauses__repudiation_reading, 0.8).
domain_priors:suppression_score(versailles_reparations_clauses__repudiation_reading, 0.8).
domain_priors:theater_ratio(versailles_reparations_clauses__repudiation_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__repudiation_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(versailles_reparations_clauses__repudiation_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(versailles_reparations_clauses__repudiation_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__repudiation_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(versailles_reparations_clauses__repudiation_reading, resistance, 0.8).

% --- Constraint claim ---
narrative_ontology:constraint_claim(versailles_reparations_clauses__repudiation_reading, snare).
narrative_ontology:human_readable(versailles_reparations_clauses__repudiation_reading, "Versailles Reparations Obligation (Repudiation Reading)").
narrative_ontology:topic_domain(versailles_reparations_clauses__repudiation_reading, "international_relations/legal_history/political_economy").

domain_priors:requires_active_enforcement(versailles_reparations_clauses__repudiation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(versailles_reparations_clauses__repudiation_reading, '13fc9d40-479f-4161-ab07-003196337fa3').
narrative_ontology:cs_kernel_codification('13fc9d40-479f-4161-ab07-003196337fa3', fixed_text).
narrative_ontology:cs_authority_grounding('13fc9d40-479f-4161-ab07-003196337fa3', extraction).
narrative_ontology:cs_interpretation_layer_present('13fc9d40-479f-4161-ab07-003196337fa3').
narrative_ontology:cs_reading_relation('13fc9d40-479f-4161-ab07-003196337fa3', versailles_reparations_clauses__punitive_liability_reading, forecloses).
narrative_ontology:cs_reading_relation('13fc9d40-479f-4161-ab07-003196337fa3', versailles_reparations_clauses__limited_responsibility_reading, influences).
narrative_ontology:cs_axiom('13fc9d40-479f-4161-ab07-003196337fa3', foundational, duress_vitiates_obligation).
narrative_ontology:cs_axiom_status(duress_vitiates_obligation, holdable).
narrative_ontology:cs_axiom_grounding('13fc9d40-479f-4161-ab07-003196337fa3', duress_vitiates_obligation, deontological).
narrative_ontology:cs_axiom('13fc9d40-479f-4161-ab07-003196337fa3', secondary, armistice_basis_conditions_treaty_legitimacy).
narrative_ontology:cs_axiom_status(armistice_basis_conditions_treaty_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('13fc9d40-479f-4161-ab07-003196337fa3', armistice_basis_conditions_treaty_legitimacy, conventional).
narrative_ontology:cs_reference_frame('13fc9d40-479f-4161-ab07-003196337fa3', consensual_obligation_framework).
narrative_ontology:cs_drift_state('13fc9d40-479f-4161-ab07-003196337fa3', enforcement_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('13fc9d40-479f-4161-ab07-003196337fa3', '').
narrative_ontology:cs_kernel_id(versailles_reparations_clauses__repudiation_reading, versailles_reparations_clauses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__repudiation_reading, french_government).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__repudiation_reading, british_government).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__repudiation_reading, dawes_loan_bondholders).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__repudiation_reading, german_heavy_industry).
narrative_ontology:constraint_victim(versailles_reparations_clauses__repudiation_reading, german_taxpayers).
narrative_ontology:constraint_victim(versailles_reparations_clauses__repudiation_reading, german_savings_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(versailles_reparations_clauses__repudiation_reading, german_government).
narrative_ontology:constraint_victim(versailles_reparations_clauses__repudiation_reading, german_heavy_industry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Standing body of Allied representatives that fixes Germany's annual obligation, values deliveries in kind, adjudicates default, and allocates receipts among the creditor states. Its determinations are made without German participation and are not appealable to any court; it can declare default and recommend sanctions, including occupation. It maintains the ledger that converts a political settlement into an administrable debt.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, reparation_commission, agenda_setter,
    institutional, generational, analytical, continental).

% Principal claimant and the most active enforcer: it seeks payment to rebuild the ten northern departments and to cover its own war debt, and argues that any reduction shifts the cost to French taxpayers. It backed the 1923 Ruhr operation and the seizure of mines and railways. Its own finances are strained and it owes Britain and the United States more than it can collect from Germany, so its seat as a collector is entangled with its seat as a debtor.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, french_government, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(versailles_reparations_clauses__repudiation_reading, french_government, beneficiary).

% Collects a substantial share of receipts but largely passes them through to service its war debt to the United States. It favors German economic recovery to keep a market for British exports and has repeatedly floated reduction, but it cannot forgive the German obligation while its own American debt stands. Its alternatives are wider than France's: it can trade lower reparations for trade revival, and it has done so at Genoa, London, and in the Dawes negotiations.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, british_government, beneficiary,
    institutional, generational, mobile, global).

% Private lenders, largely American, who subscribed the 1924 loan and later commercial credits. They earn interest on capital lent to Germany in order to be paid back as reparations. Their exposure is diversified and liquid; they hold bonds rather than obligations of conscience, and they exit by selling. They are the mechanism by which a political claim became a market instrument.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, dawes_loan_bondholders, beneficiary,
    organized, biographical, mobile, global).

% Bears the demand and administers compliance: it collects payments through taxes and monopoly revenues, negotiates moratoria, and has pursued fulfillment and resistance in turn. Its obligation is coupled with disarmament and occupation, so refusing is also accepting sanctions. Its room to maneuver comes from creditor division and from the fact that the transfer ultimately depends on German cooperation.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, german_government, payer,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(versailles_reparations_clauses__repudiation_reading, german_government, agenda_setter).

% Farmers, renters, and wage earners whose taxes and excises feed the payment. They had no seat at the 1919 negotiation and none at the Reparation Commission. Their only alternative to paying is the ruin of the currency they are paid in; the price of the obligation reaches them as indirect taxes, requisitions, and real-wage losses.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, german_taxpayers, payer,
    powerless, biographical, trapped, national).

% Holders of war loans, bank deposits, and pensions. They are the residual bearer of the transfer when the government answers the demand by inflating: they lose their assets while the state's obligations are retired in worthless marks. Their exit is nil once the currency collapses; their savings and their identity are bound to the same national economy.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, german_savings_holders, payer,
    powerless, biographical, trapped, national).

% Coal and steel firms in the Ruhr. Currency depreciation cheapened their debts and made their exports competitive, and they received state subventions during passive resistance; they were also occupied, requisitioned, and forced to deliver coal and coke. Their leverage over the German state grew as its finances came to depend on them. They favor repudiation and oppose fulfillment for reasons of their own.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, german_heavy_industry, beneficiary,
    organized, biographical, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(versailles_reparations_clauses__repudiation_reading, german_heavy_industry, payer).

% Ultimate creditor of the Allies. It has no seat on the Reparation Commission because the Senate rejected the Versailles Treaty, yet it insists on repayment of the inter-Allied war debts that reparations are expected to fund. It would object to any reparations reduction not paired with a debt reduction, and argues that American loans should not subsidize a European settlement.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__repudiation_reading, us_treasury, excluded,
    institutional, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(versailles_reparations_clauses__repudiation_reading, french_government).
narrative_ontology:fixing_cost_class(versailles_reparations_clauses__repudiation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Turns a wartime destruction-and-debt overhang into a scheduled, negotiable payment stream with a standing administration, so that reconstruction finance and inter-Allied debt service do not require continuing military operations or a renewed war.
% TRANSFER_FUNCTION: Moves gold, coal, coke, rolling stock, shipping, and industrial goods, plus foreign loan proceeds, from German taxpayers and currency holders to Allied treasuries (France, Britain, Belgium, Italy), which in turn service their war debts to the United States; French coal and steel receipts and the Dawes-loan circuit belong to the same flow.
% ABSENT_VOICES: The German population had no seat at the 1919 negotiation or at the Reparation Commission; the populations of the devastated French and Belgian regions are represented by state treasuries rather than by themselves; and the American taxpayer, the ultimate creditor, is excluded from the negotiations by the Senate's rejection of the treaty.
% DISAPPEARANCE_RATIONALE: If the obligation and its enforcement machinery vanished overnight in 1921, the Ruhr operation would not occur, the hyperinflation of 1923 would have no occasion or a different one, the Dawes loan would not be floated, and the inter-Allied debt structure would have to be renegotiated in one step rather than in stages. The rearrangement is real but bounded: the underlying debts and reconstruction needs would not disappear, they would be reassigned to other parties.
% FOUNDING_PROBLEM: Allocate the material cost of a war that destroyed northern France and Belgium, and service the inter-Allied debts contracted during it, without continuing the war or the occupation.
% FOUNDING_PROBLEM_CORROBORATION: The French government attests that reconstruction claims remain unpaid; the British Treasury attests that the war debt remains outstanding; the 1929 Young Committee, outside the German seat, reported that the schedule exceeded sustainable transfer capacity. The German government's attestation that the obligation was duress-born is only partly corroborated from outside the beneficiary set: Allied critics such as Keynes and later economic historians document that net transfers were small and financed circularly, while historians such as Mantoux dispute that the burden was impracticable.
narrative_ontology:disappearance_verdict(versailles_reparations_clauses__repudiation_reading, world_rearranges).
narrative_ontology:founding_problem_status(versailles_reparations_clauses__repudiation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(versailles_reparations_clauses__repudiation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(versailles_reparations_clauses__repudiation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(versailles_reparations_clauses__repudiation_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(versailles_reparations_clauses__repudiation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(versailles_reparations_clauses__repudiation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(versailles_reparations_clauses__repudiation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval spans 1919-1925, from the dictation of the treaty to Locarno, and all three tracked metrics are authored on one shared time grid (0, 1, 2, 3, 4, 6) so no metric is sampled on a grid another does not share. Metrics are authored from the repudiation reading's seat for the standing arrangement under contest, not for the cancellation the reading would prefer. Extractiveness (0.8) reflects payments in gold, coal, goods and shipping plus the currency collapse that retired internal debt; suppression (0.8) reflects the Commission's unilateral, non-appealable determinations, continuous occupation through 1930, and the Ruhr operation that showed the sanctions are real, and it is a raw structural property not scaled by scope. Theater ratio (0.45) rises across the interval: paper C bonds almost no one expected to be paid, elaborate valuation procedures, and after 1924 an experts'-committee format in which a political claim reappears as an economic one. Accessibility collapse is 0.65 rather than higher because default was tried and punished but negotiation, inflation, and creditor division kept real alternatives alive. Resistance is 0.8: passive resistance, currency policy, and continuous diplomatic revision. The claimed type is snare, which is the reading's claim; the structural record also carries a genuine allocative function and active enforcement, so the engine may compute a different type from the same data. That divergence is the measurement, not an error: the claim is the reading's, the metrics are the record's.
 *
 * PERSPECTIVAL GAP:
 *   From the Commission and the French government this is a lawful settlement with a defaulting debtor, and the occupation is enforcement of a judgment; from the German taxpayer it is a demand backed by an army, delivered by a body with no appeal and no German seat; from the Dawes bondholder it is an ordinary investment. One structure produces all three descriptions because the seats differ in exit options, not in facts. The repudiation reading is the articulation of the second seat, and the seat divergence between the Commission's analytical view and the taxpayer's trapped view is what the engine should compute as a per-seat classification gap.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the low-d end: the French government receives the largest share and the coal, the British government passes receipts to its own creditors, the Dawes bondholders earn interest on the circuit, and German heavy industry collects the depreciation subsidy. Victims sit toward the high-d end: German taxpayers pay in real taxes, and German savings holders lose their assets when the state pays by inflating. The German government is in between: it is a target of the enforcement (constrained exit, occupation-limited sovereignty) but also administers collection, so its directionality should be high without reaching the full-target end. The Commission and the US Treasury are structural seats rather than payers or beneficiaries: the Commission sets the agenda and the Treasury is the ultimate creditor who is excluded from the negotiations.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (reconstruction finance and inter-Allied debt settlement) was partly served: the devastated regions were rebuilt largely with German deliveries and the debts were serviced from the proceeds. Whether the mandate had outlived its function is exactly what the readings dispute. The repudiation reading says the mandate was invalid from the start and the arrangement survived on enforcement; the French government says the mandate is live and unpaid; the British Treasury says the mandate has shifted from reparations to debt. The R5 status is therefore authored as contested rather than dead, because the parties attest different things, and the disappearance verdict (world_rearranges) records that real arrangements, not only beliefs, are attached to the constraint.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of this kernel located, and would the classification change if a sibling reading''s location were adopted?',
    'Generate the sibling readings (punitive_liability_reading, limited_responsibility_reading) as separate constraints and compare their extractiveness, beneficiary/victim structure, and claimed types; the disagreement is the difference between structural instantiations, not a difference inside the kernel text.',
    'If the readings differ only in normative evaluation, the kernel is an observer-axis dispute and the three stories should classify identically; if they differ in Îµ and in victim sets, the kernel is genuinely multi-constraint and each reading must be authored as its own story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel decomposition: repudiation reading against its punitive and limited-responsibility siblings.').

omega_variable(
    duress_vitiation,
    'Does duress vitiate a treaty obligation in law, or only in moral argument?',
    'Compare 1919-1925 state practice (Germany signed and paid while protesting; creditors enforced) with later codification (VCLT Article 52 on coercion, Article 75 on aggression) and with the armistice-conditions dispute over the Fourteen Points basis.',
    'If duress is legally operative, the repudiation reading''s Îµ refers to a void obligation and the arrangement is pure extraction; if duress is only moral, the obligation stands and this reading is a bargaining posture inside a valid settlement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(duress_vitiation, conceptual, 'Whether duress is legally operative or only morally weighty.').

omega_variable(
    payment_incidence,
    'Who actually bore the net burden of reparations: German taxpayers, holders of German currency, or foreign bondholders who financed the payment?',
    'Net-transfer accounting for 1924-1930: compare German public and private foreign borrowing with amounts paid over the same period, and track the domestic distribution of the currency loss.',
    'If the burden was carried largely by German savers and by American bond purchasers rather than by German taxpayers, the beneficiary/victim mapping shifts and the arrangement reads as a transfer between creditor publics rather than a transfer out of Germany.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(payment_incidence, empirical, 'Incidence of the reparations burden across German and foreign holdings.').

omega_variable(
    coordination_extraction_separability,
    'Are the reconstruction-finance and debt-settlement functions separable from coercive enforcement, or is coercion what makes any allocation enforceable?',
    'Examine the 1931-1932 endgame (Hoover moratorium, Lausanne cancellation), where the functions were abandoned together, against the Dawes and Young negotiations, where they were partly separated.',
    'If separable, the coercion was surplus extraction around a genuine allocative core; if not, the extraction was the price of any settlement, and the snare claim is overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Separability of the settlement''s coordination and coercive components.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(versailles_reparations_clauses__repudiation_reading, 0, 6).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vers_tr_t0, versailles_reparations_clauses__repudiation_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(vers_tr_t1, versailles_reparations_clauses__repudiation_reading, theater_ratio, 1, 0.24).
narrative_ontology:measurement(vers_tr_t2, versailles_reparations_clauses__repudiation_reading, theater_ratio, 2, 0.28).
narrative_ontology:measurement(vers_tr_t3, versailles_reparations_clauses__repudiation_reading, theater_ratio, 3, 0.3).
narrative_ontology:measurement(vers_tr_t4, versailles_reparations_clauses__repudiation_reading, theater_ratio, 4, 0.38).
narrative_ontology:measurement(vers_tr_t6, versailles_reparations_clauses__repudiation_reading, theater_ratio, 6, 0.45).

% Extraction over time
narrative_ontology:measurement(vers_be_t0, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(vers_be_t1, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 1, 0.7).
narrative_ontology:measurement(vers_be_t2, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 2, 0.78).
narrative_ontology:measurement(vers_be_t3, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 3, 0.92).
narrative_ontology:measurement(vers_be_t4, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 4, 0.86).
narrative_ontology:measurement(vers_be_t6, versailles_reparations_clauses__repudiation_reading, base_extractiveness, 6, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(vers_su_t0, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(vers_su_t1, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 1, 0.78).
narrative_ontology:measurement(vers_su_t2, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 2, 0.86).
narrative_ontology:measurement(vers_su_t3, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 3, 0.96).
narrative_ontology:measurement(vers_su_t4, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 4, 0.9).
narrative_ontology:measurement(vers_su_t6, versailles_reparations_clauses__repudiation_reading, suppression_requirement, 6, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(versailles_reparations_clauses__repudiation_reading, resource_allocation).
narrative_ontology:affects_constraint(versailles_reparations_clauses__repudiation_reading, versailles_reparations_clauses__punitive_liability_reading).
narrative_ontology:affects_constraint(versailles_reparations_clauses__repudiation_reading, versailles_reparations_clauses__limited_responsibility_reading).

% DUAL FORMULATION NOTE:
% The Versailles reparations kernel is decomposed into three readings because the label conflates structurally distinct claims: the punitive reading assigns quasi-unlimited liability (lowest Îµ for German claims, highest for creditors), the limited-responsibility reading accepts the obligation but bounds it by capacity (moderate Îµ), and this repudiation reading denies the obligation's validity (highest Îµ). The readings share a referent (the standing settlement under contest) but not an Îµ, a victim set, or a type.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
