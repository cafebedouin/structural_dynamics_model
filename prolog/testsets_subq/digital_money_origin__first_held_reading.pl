% ============================================================================
% CONSTRAINT STORY: digital_money_origin__first_held_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_digital_money_origin__first_held_reading, []).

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
 *   constraint_id: digital_money_origin__first_held_reading
 *   human_readable: Non-Physical Monetary Holdings as a Practical Store of Value (first-held reading)
 *   domain: monetary/institutional/technological
 *
 * SUMMARY:
 *   This constraint is the holder-facing arrangement of modern money: deposit
 *   balances, card accounts, wallet balances and mobile-money ledgers,
 *   together with the institutions that issue and clear them, the acceptance
 *   networks that make them usable, and the identity and connectivity
 *   requirements that gate access. The reading takes the arrangement as
 *   having emerged at the point where ordinary individuals actually held such
 *   instruments as practical stores of value, so the constraint set it
 *   foregrounds is implementation: device and connectivity access, identity
 *   documentation, merchant acceptance, custodial relationships, and the
 *   network effects that make holding increasingly unavoidable once a
 *   critical mass of counterparties adopts. The arrangement solves a genuine
 *   coordination problem (holding value without a physical carrier,
 *   transferring at a distance, recovering from loss or theft, reconciling
 *   accounts at scale) and it concentrates fee, float and data income in the
 *   intermediaries that operate it while populations outside the
 *   infrastructure bear the costs of exclusion. Extraction rides on real
 *   service rather than replacing it, which is why the story is a hybrid
 *   rather than pure extraction or pure coordination.
 *
 * KEY AGENTS:
 *   - early_adopters_with_access: primary beneficiary (moderate/mobile) - first holders whose balances give the network liquidity and legitimacy; they gain safety, convenience and remote purchasing power.
 *   - payment_network_intermediaries: agenda setter and fee collector (institutional/arbitrage) - issuers, card networks and custodians that set instrument terms and hold the float.
 *   - digital_wallet_platforms: agenda setter and fee collector (institutional/arbitrage) - the software interface that mediates holding and gates account opening.
 *   - mobile_network_operators: agenda setter (organized/arbitrage) - run phone-based ledgers where banks are thin and act as de facto custodians.
 *   - central_banks_and_regulators: agenda setter (institutional/constrained) - authorize intermediaries, set reserve and anti-money-laundering rules, define aggregates and supply settlement.
 *   - merchants_and_employers: beneficiary (organized/mobile) - accept digital payment and pay wages digitally, driving the acceptance effects that make holding practically necessary.
 *   - unbanked_populations_without_infrastructure_access: primary target (powerless/constrained) - lack connectivity, documentation or custody, pay more for cash services, and are shut out of remote commerce.
 *   - privacy_and_cash_advocates: excluded (moderate/constrained) - object to transactional surveillance and cash shrinkage but do not set instrument terms.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(digital_money_origin__first_held_reading, 0.48).
domain_priors:suppression_score(digital_money_origin__first_held_reading, 0.45).
domain_priors:theater_ratio(digital_money_origin__first_held_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(digital_money_origin__first_held_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(digital_money_origin__first_held_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(digital_money_origin__first_held_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(digital_money_origin__first_held_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(digital_money_origin__first_held_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(digital_money_origin__first_held_reading, tangled_rope).
narrative_ontology:human_readable(digital_money_origin__first_held_reading, "Non-Physical Monetary Holdings as a Practical Store of Value (first-held reading)").
narrative_ontology:topic_domain(digital_money_origin__first_held_reading, "monetary/institutional/technological").

domain_priors:requires_active_enforcement(digital_money_origin__first_held_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(digital_money_origin__first_held_reading, 'd038dd41-4d79-4a3b-9684-0910084e54c2').
narrative_ontology:cs_kernel_codification('d038dd41-4d79-4a3b-9684-0910084e54c2', distributed).
narrative_ontology:cs_authority_grounding('d038dd41-4d79-4a3b-9684-0910084e54c2', practice).
narrative_ontology:cs_interpretation_layer_present('d038dd41-4d79-4a3b-9684-0910084e54c2').
narrative_ontology:cs_reading_relation('d038dd41-4d79-4a3b-9684-0910084e54c2', digital_money_origin__became_thinkable_reading, coexists_with).
narrative_ontology:cs_reading_relation('d038dd41-4d79-4a3b-9684-0910084e54c2', digital_money_origin__regulatory_recognition_reading, influences).
narrative_ontology:cs_axiom('d038dd41-4d79-4a3b-9684-0910084e54c2', foundational, practical_holding_is_the_origin_criterion).
narrative_ontology:cs_axiom_status(practical_holding_is_the_origin_criterion, holdable).
narrative_ontology:cs_axiom_grounding('d038dd41-4d79-4a3b-9684-0910084e54c2', practical_holding_is_the_origin_criterion, conventional).
narrative_ontology:cs_axiom('d038dd41-4d79-4a3b-9684-0910084e54c2', secondary, access_infrastructure_conditions_who_counts_as_holder).
narrative_ontology:cs_axiom_status(access_infrastructure_conditions_who_counts_as_holder, holdable).
narrative_ontology:cs_axiom_grounding('d038dd41-4d79-4a3b-9684-0910084e54c2', access_infrastructure_conditions_who_counts_as_holder, empirically_contingent).
narrative_ontology:cs_reference_frame('d038dd41-4d79-4a3b-9684-0910084e54c2', practical_holding_criterion).
narrative_ontology:cs_drift_state('d038dd41-4d79-4a3b-9684-0910084e54c2', contemporary_platform_payment_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('d038dd41-4d79-4a3b-9684-0910084e54c2', '').
narrative_ontology:cs_kernel_id(digital_money_origin__first_held_reading, digital_money_origin).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(digital_money_origin__first_held_reading, early_adopters_with_access).
narrative_ontology:constraint_beneficiary(digital_money_origin__first_held_reading, payment_network_intermediaries).
narrative_ontology:constraint_beneficiary(digital_money_origin__first_held_reading, digital_wallet_platforms).
narrative_ontology:constraint_beneficiary(digital_money_origin__first_held_reading, mobile_network_operators).
narrative_ontology:constraint_beneficiary(digital_money_origin__first_held_reading, merchants_and_employers).
narrative_ontology:constraint_victim(digital_money_origin__first_held_reading, unbanked_populations_without_infrastructure_access).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% First to hold non-physical balances when acceptance was thin: they gain convenience, safety from robbery and loss, remote purchasing and card credit, and their balances give the network its initial liquidity and legitimacy. They can return to cash or switch to a rival instrument if fees rise, so their participation is relatively voluntary.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, early_adopters_with_access, beneficiary,
    moderate, biographical, mobile, national).

% Issuers, card networks and custodians that define instrument terms, set interchange and account fees, clear transfers and hold the float. They operate the standard holders must accept, can adjust pricing and access rules, and can relocate activities across jurisdictions; fee and float income accrues to them as a class.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, payment_network_intermediaries, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(digital_money_origin__first_held_reading, payment_network_intermediaries, beneficiary).

% Software platforms that mediate holding at the point of use: they bundle identity checks, fraud scoring, merchant acceptance and balance display. They collect transaction and data revenue, decide who may open an account, and can shift operations between regulatory regimes.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, digital_wallet_platforms, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(digital_money_origin__first_held_reading, digital_wallet_platforms, beneficiary).

% Telecom operators that run phone-based ledgers in regions where banks are thin, acting as de facto custodians for many first-time holders. They set transaction fees, earn float income on stored balances, and can exit or re-scope the business; their subscribers depend on the phone they already own.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, mobile_network_operators, agenda_setter,
    organized, biographical, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(digital_money_origin__first_held_reading, mobile_network_operators, beneficiary).

% Authorize the intermediaries, set reserve and anti-money-laundering rules, define what enters monetary aggregates and supply final settlement. They enable the arrangement and gate it at the same time; they cannot exit their jurisdiction and bear responsibility for its stability.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, central_banks_and_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Accept non-physical payment and pay wages digitally, shedding cash handling and gaining transaction records, while their acceptance decisions drive the network effects that make holding practically necessary for consumers. They can revert to cash at a cost.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, merchants_and_employers, beneficiary,
    organized, biographical, mobile, national).

% People without connectivity, identity documents or a custodial relationship cannot hold these instruments at all. They pay more for cash services, are shut out of remote work and commerce, and carry the theft risk that digital holding reduces; their position is not a fee they chose but a lack of infrastructure they do not control.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, unbanked_populations_without_infrastructure_access, payer,
    powerless, biographical, constrained, regional).

% Object to transactional surveillance and to the shrinking acceptance of cash. They are heard in consultations but do not set instrument terms, and their preferred alternative erodes as acceptance networks consolidate.
narrative_ontology:constraint_stakeholder(digital_money_origin__first_held_reading, privacy_and_cash_advocates, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(digital_money_origin__first_held_reading, payment_network_intermediaries).
narrative_ontology:fixing_cost_class(digital_money_origin__first_held_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared record-and-settlement layer so that a holder can store value without a physical carrier, pay at a distance, recover from loss or theft, and have balances accepted by otherwise unrelated counterparties; the standards and clearing arrangements solve once what each pair of transactors would otherwise solve separately.
% TRANSFER_FUNCTION: Moves purchasing power and the fees attached to it: from holders, merchants and cash-dependent populations toward the intermediaries that issue, clear and custody the instruments; it also moves convenience, safety and credit in the opposite direction, and moves transaction data from holders to platforms.
% ABSENT_VOICES: Populations with no connectivity, no identity documents or no custodial relationship cannot hold these instruments at all and are absent from the fee-setting and standard-setting tables; privacy and cash advocates who object to transactional surveillance are heard in consultation but do not set instrument terms. Both would contest the terms under which holding is offered.
% DISAPPEARANCE_RATIONALE: If non-physical holding vanished overnight, holders would revert to physical cash and commodity stores, remote payment, e-commerce and wage payment would halt, remittance corridors would collapse, and the intermediaries' fee and float base would disappear; the rearrangement would be immediate and broad, though local cash exchange would continue.
% FOUNDING_PROBLEM: Physical monetary instruments are costly to carry, insecure in transit, hard to use at a distance, and impossible to reconcile at scale; remote trade, wage payment and savings needed a record-based store of value that could be transferred and audited without moving matter.
% FOUNDING_PROBLEM_CORROBORATION: Intermediaries attest that the problem is solved for anyone inside the network. Outside the benefiting parties, the World Bank Global Findex and national financial-inclusion surveys attest that it remains unsolved for the unbanked, and privacy advocates attest that the solution created new costs (surveillance, exclusion). No single status is corroborated by all seats.
narrative_ontology:disappearance_verdict(digital_money_origin__first_held_reading, world_rearranges).
narrative_ontology:founding_problem_status(digital_money_origin__first_held_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(digital_money_origin__first_held_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(digital_money_origin__first_held_reading, 'none', 1).
narrative_ontology:epsilon_provenance(digital_money_origin__first_held_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(digital_money_origin__first_held_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(digital_money_origin__first_held_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(digital_money_origin__first_held_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what the arrangement actually does, independently of the claimed type. Extractiveness is substantial at the end of the interval (0.48) because fee, interchange, float and data income are decoupled from the marginal cost of maintaining an electronic balance, and because the served population is the cheap-to-serve one. Suppression (0.45) is not primarily physical coercion: it is the compound of acceptance network effects, identity gating, anti-money-laundering controls and the shrinking practicality of cash, which together make opting out progressively more expensive. Theater (0.28) is moderate: security, fraud-control and convenience claims are largely real, but a growing share of compliance activity defends the fee structure and the access gate rather than the holder. Accessibility collapse (0.55) records that cash and informal alternatives persist but are progressively harder to use; resistance (0.35) records privacy and cash advocacy, crypto alternatives, and the unorganized pushback of excluded populations. The temporal series share a single grid of calendar years (1950, 1966, 1982, 1998, 2010, 2018, 2026): extractiveness rises as card interchange, platform fees and float accumulate; theater rises slowly as compliance machinery expands; suppression rises as anti-money-laundering controls and acceptance effects harden. The interval-end values equal the base_properties scores; earlier points describe a smaller, less concentrated arrangement. The story does not adjudicate whether the fee is a fair price for settlement - it records who pays and who collects.
 *
 * PERSPECTIVAL GAP:
 *   Intermediary seats experience the arrangement as a settlement utility they built and maintain, so the fee reads as the price of reliability, fraud control and interoperability. Excluded populations experience the same structure as a gate they cannot pass: they carry cash's costs (theft risk, higher remittance prices, missed wages and commerce) without digital holding's protections. Early adopters sit between - a gain from the service and a minor fee - until network effects make opting out costly. Merchants gain from acceptance and lose from fees, and mobile operators experience the arrangement as a profitable extension of an existing subscriber base. The engine computes these differences from power/exit and beneficiary/victim declarations; this story only describes them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (early adopters with access, payment network intermediaries, digital wallet platforms, mobile network operators, merchants) pull derived directionality toward the beneficiary end: they collect convenience, fee income, float, data or lower handling costs, and most have mobile or arbitrage-grade exit. Victim declarations (populations without infrastructure access) pull toward the target end: they bear exclusion costs with constrained exit and negligible power. Central banks and regulators are agenda setters with constrained exit; they authorize and gate the arrangement and share in its legitimacy without being able to leave their jurisdiction. No directionality override is authored, because the beneficiary/victim plus exit derivation already separates the positions this story actually distinguishes.
 *
 * MANDATROPHY ANALYSIS:
 *   A pure-coordination reading would treat the network as a standard everyone voluntarily uses and would miss the fee and access structure that persists because acceptance effects and identity gating enforce it. A pure-extraction reading would treat the whole arrangement as a rent scheme and would miss that holders genuinely gain safety, distance transfer and reconciliation that physical cash cannot provide. The hybrid claim keeps both: the coordination function is real, so the founding problem is not declared dead, and the asymmetric extraction is real, so the arrangement is not certified as pure coordination. The inertia risk is the middle path: if the settlement function atrophied while fee collection and compliance theater continued, the same structure would degrade toward theatrical maintenance. The authored theater ratio (0.28) records that this has not happened yet, while a growing share of activity is defensive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'This constraint is the first_held_reading of kernel digital_money_origin; what would change structurally under a sibling reading?',
    'Compare the three kernel readings side by side: became_thinkable_reading (earlier origin, beneficiaries are technically literate elites and research institutions), regulatory_recognition_reading (origin at formal incorporation, beneficiaries are regulated incumbents and statisticians), and this first-held reading (later origin, implementation barriers and network effects, beneficiaries early adopters with access, victims those without infrastructure).',
    'The origin date, the constraint set and the beneficiary/victim structure all shift; the epsilon referent stays the same (the standing arrangement of digital money), so only reading-indexed values change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Committer structure: which kernel reading this story instantiates and what siblings would change.').

omega_variable(
    origin_criterion_location,
    'Where is the disagreement located: in the criterion for ''emerged'' (conceivability versus practical holding versus formal recognition) or in the underlying historical record?',
    'Separate the event chronology (agreed where documented) from the definition of ''emergence''; test whether each reading''s criterion is applied consistently to earlier instruments (deposits, cheques, telegraphic transfers).',
    'If the disagreement is definitional, no historical evidence settles it and the kernel is a conceptual or preference split; if it is empirical, the origin date can be tested against holding data.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(origin_criterion_location, conceptual, 'Locates the kernel disagreement between definitional and empirical.').

omega_variable(
    practical_holding_threshold,
    'At what point does occasional use of a non-physical instrument become a practical store of value rather than a convenience?',
    'Historical data on balances held, duration of holding, share of household savings, merchant acceptance, and reliance for wages or remittances; compare travelers cheques (1891), charge cards (1950), deposit accounts and mobile money (2007).',
    'A stricter threshold pushes the origin later (mobile money or wallet era); a looser one pulls it earlier (deposits or cheques). The interval and the measurements would shift accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_holding_threshold, empirical, 'Where practical holding begins; moves the origin date by decades.').

omega_variable(
    access_exclusion_extraction_status,
    'Is the exclusion of populations without infrastructure a cost the arrangement imposes or an infrastructure gap independent of it?',
    'Compare fee incidence and cash-related costs across included and excluded populations, and examine whether incumbents resist inclusion-enabling infrastructure (interoperability, low-KYC accounts, cash protections).',
    'If exclusion is imposed and profitable, the victim directionality moves nearer the full-target end and the arrangement leans toward pure extraction; if independent, measured extractiveness is lower than authored and the hybrid reading is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(access_exclusion_extraction_status, empirical, 'Whether exclusion is extraction or independent incapacity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(digital_money_origin__first_held_reading, 1950, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(digi_tr_t1950, digital_money_origin__first_held_reading, theater_ratio, 1950, 0.08).
narrative_ontology:measurement(digi_tr_t1966, digital_money_origin__first_held_reading, theater_ratio, 1966, 0.1).
narrative_ontology:measurement(digi_tr_t1982, digital_money_origin__first_held_reading, theater_ratio, 1982, 0.14).
narrative_ontology:measurement(digi_tr_t1998, digital_money_origin__first_held_reading, theater_ratio, 1998, 0.18).
narrative_ontology:measurement(digi_tr_t2010, digital_money_origin__first_held_reading, theater_ratio, 2010, 0.23).
narrative_ontology:measurement(digi_tr_t2018, digital_money_origin__first_held_reading, theater_ratio, 2018, 0.26).
narrative_ontology:measurement(digi_tr_t2026, digital_money_origin__first_held_reading, theater_ratio, 2026, 0.28).

% Extraction over time
narrative_ontology:measurement(digi_be_t1950, digital_money_origin__first_held_reading, base_extractiveness, 1950, 0.22).
narrative_ontology:measurement(digi_be_t1966, digital_money_origin__first_held_reading, base_extractiveness, 1966, 0.26).
narrative_ontology:measurement(digi_be_t1982, digital_money_origin__first_held_reading, base_extractiveness, 1982, 0.31).
narrative_ontology:measurement(digi_be_t1998, digital_money_origin__first_held_reading, base_extractiveness, 1998, 0.36).
narrative_ontology:measurement(digi_be_t2010, digital_money_origin__first_held_reading, base_extractiveness, 2010, 0.42).
narrative_ontology:measurement(digi_be_t2018, digital_money_origin__first_held_reading, base_extractiveness, 2018, 0.45).
narrative_ontology:measurement(digi_be_t2026, digital_money_origin__first_held_reading, base_extractiveness, 2026, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(digi_su_t1950, digital_money_origin__first_held_reading, suppression_requirement, 1950, 0.12).
narrative_ontology:measurement(digi_su_t1966, digital_money_origin__first_held_reading, suppression_requirement, 1966, 0.15).
narrative_ontology:measurement(digi_su_t1982, digital_money_origin__first_held_reading, suppression_requirement, 1982, 0.2).
narrative_ontology:measurement(digi_su_t1998, digital_money_origin__first_held_reading, suppression_requirement, 1998, 0.25).
narrative_ontology:measurement(digi_su_t2010, digital_money_origin__first_held_reading, suppression_requirement, 2010, 0.33).
narrative_ontology:measurement(digi_su_t2018, digital_money_origin__first_held_reading, suppression_requirement, 2018, 0.39).
narrative_ontology:measurement(digi_su_t2026, digital_money_origin__first_held_reading, suppression_requirement, 2026, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(digital_money_origin__first_held_reading, resource_allocation).
narrative_ontology:affects_constraint(digital_money_origin__first_held_reading, digital_money_origin__became_thinkable_reading).
narrative_ontology:affects_constraint(digital_money_origin__first_held_reading, digital_money_origin__regulatory_recognition_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the digital_money_origin constraint family, decomposed by the criterion for 'emergence' (epsilon-invariance: different criteria yield different epsilon values for the same underlying history). Siblings: digital_money_origin__became_thinkable_reading (conceivability criterion, earlier origin) and digital_money_origin__regulatory_recognition_reading (formal-recognition criterion, beneficiaries are regulated incumbents and statisticians). This first-held reading has the later origin date and the sharpest inclusion/exclusion asymmetry because who counts as a holder is decided by actual holding. Edges point to both siblings: holding depends on prior conceivability and supplies the substrate that recognition later aggregates.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
