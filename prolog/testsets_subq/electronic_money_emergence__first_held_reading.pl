% ============================================================================
% CONSTRAINT STORY: electronic_money_emergence__first_held_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_electronic_money_emergence__first_held_reading, []).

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
 *   constraint_id: electronic_money_emergence__first_held_reading
 *   human_readable: Institutional-Bearer Threshold for Monetary Emergence (First-Held Reading)
 *   domain: economic/monetary/epistemic
 *
 * SUMMARY:
 *   Kernel: electronic_money_emergence. This file instantiates
 *   first_held_reading -- the reading that electronic money emerged at a
 *   discrete institutional event, when a recognized bearer first held
 *   dematerialized currency in a form distinguishable from physical notes,
 *   with the threshold observable in legal and regulatory recognition rather
 *   than in technical possibility or statistical taxonomy. The story models
 *   the standing arrangement that this criterion naturalizes: a monetary
 *   order in which a chartered institutional bearer issues and holds
 *   dematerialized liabilities, admits or excludes participants from final
 *   settlement, and collects the seigniorage and deposit spread that the
 *   criterion legitimizes. Read from the authoring seat, the arrangement
 *   genuinely coordinates -- settlement finality, elastic credit, deposit
 *   insurance, lender-of-last-resort liquidity -- and it asymmetrically
 *   extracts from unbanked households, cash-dependent merchants, and issuers
 *   held outside the money label. Sibling readings (became_thinkable_reading,
 *   m4_m5_collapse_reading) relocate the same threshold to the conceptual
 *   prior or to the later statistical taxonomy; they are separate constraints
 *   with separate extraction profiles, linked through
 *   network.affects_constraints, not folded into this file.
 *
 * KEY AGENTS:
 *   - central_banks: agenda setter and named beneficiary (institutional / arbitrage / civilizational) -- define the criterion, admit or exclude settlement participants, collect seigniorage
 *   - chartered_issuing_banks: primary beneficiary (institutional / constrained / generational) -- create deposit money and capture the spread
 *   - payment_networks: beneficiary (organized / mobile / global) -- collect transaction and interchange fees on dematerialized transfers
 *   - unbanked_households: primary target (powerless / trapped / local) -- excluded from the bearer, pay cash and remittance premiums
 *   - cash_dependent_merchants: target (moderate / constrained / regional) -- absorb card fees and cash-handling costs without a voice in the definition
 *   - alternative_money_issuers: target and excluded party (moderate / constrained / global) -- denied banking access and the money label
 *   - monetary_statisticians: agenda setter (organized / constrained / national) -- draw the aggregate boundaries that render the money supply visible
 *   - monetary_historians: analytical observer (analytical / analytical / global) -- adjudicate between the readings of the emergence threshold
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(electronic_money_emergence__first_held_reading, 0.58).
domain_priors:suppression_score(electronic_money_emergence__first_held_reading, 0.55).
domain_priors:theater_ratio(electronic_money_emergence__first_held_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(electronic_money_emergence__first_held_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(electronic_money_emergence__first_held_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(electronic_money_emergence__first_held_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(electronic_money_emergence__first_held_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(electronic_money_emergence__first_held_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(electronic_money_emergence__first_held_reading, tangled_rope).
narrative_ontology:human_readable(electronic_money_emergence__first_held_reading, "Institutional-Bearer Threshold for Monetary Emergence (First-Held Reading)").
narrative_ontology:topic_domain(electronic_money_emergence__first_held_reading, "economic/monetary/epistemic").

domain_priors:requires_active_enforcement(electronic_money_emergence__first_held_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(electronic_money_emergence__first_held_reading, 'cc3900f9-2398-4259-969e-4dca2ec164d7').
narrative_ontology:cs_kernel_codification('cc3900f9-2398-4259-969e-4dca2ec164d7', formalized).
narrative_ontology:cs_authority_grounding('cc3900f9-2398-4259-969e-4dca2ec164d7', lineage).
narrative_ontology:cs_interpretation_layer_present('cc3900f9-2398-4259-969e-4dca2ec164d7').
narrative_ontology:cs_reading_relation('cc3900f9-2398-4259-969e-4dca2ec164d7', electronic_money_emergence__became_thinkable_reading, coexists_with).
narrative_ontology:cs_reading_relation('cc3900f9-2398-4259-969e-4dca2ec164d7', electronic_money_emergence__m4_m5_collapse_reading, influences).
narrative_ontology:cs_axiom('cc3900f9-2398-4259-969e-4dca2ec164d7', foundational, institutional_custody_constitutes_monetary_being).
narrative_ontology:cs_axiom_status(institutional_custody_constitutes_monetary_being, holdable).
narrative_ontology:cs_axiom_grounding('cc3900f9-2398-4259-969e-4dca2ec164d7', institutional_custody_constitutes_monetary_being, conventional).
narrative_ontology:cs_axiom('cc3900f9-2398-4259-969e-4dca2ec164d7', secondary, recognition_record_is_the_observable_threshold).
narrative_ontology:cs_axiom_status(recognition_record_is_the_observable_threshold, holdable).
narrative_ontology:cs_axiom_grounding('cc3900f9-2398-4259-969e-4dca2ec164d7', recognition_record_is_the_observable_threshold, empirically_contingent).
narrative_ontology:cs_reference_frame('cc3900f9-2398-4259-969e-4dca2ec164d7', bearer_custody_constitutes_money).
narrative_ontology:cs_drift_state('cc3900f9-2398-4259-969e-4dca2ec164d7', stablecoin_and_cbdc_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('cc3900f9-2398-4259-969e-4dca2ec164d7', '').
narrative_ontology:cs_kernel_id(electronic_money_emergence__first_held_reading, electronic_money_emergence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(electronic_money_emergence__first_held_reading, central_banks).
narrative_ontology:constraint_beneficiary(electronic_money_emergence__first_held_reading, chartered_issuing_banks).
narrative_ontology:constraint_beneficiary(electronic_money_emergence__first_held_reading, payment_networks).
narrative_ontology:constraint_victim(electronic_money_emergence__first_held_reading, unbanked_households).
narrative_ontology:constraint_victim(electronic_money_emergence__first_held_reading, cash_dependent_merchants).
narrative_ontology:constraint_victim(electronic_money_emergence__first_held_reading, alternative_money_issuers).
narrative_ontology:constraint_vindicates(electronic_money_emergence__first_held_reading, monetary_sovereignty_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue the ultimate dematerialized liability (reserves), define by rule and statute what counts as money for final settlement, supervise the banks that hold the bulk of it, and decide who is admitted to the payment system. They collect seigniorage on currency and reserves and sit on both sides of the criterion they enforce: they are the first institutional bearer whose holding is taken as the emergence event, and they are the body that adjudicates later claims to the same status.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, central_banks, agenda_setter,
    institutional, civilizational, arbitrage, national).

% Create most of the dematerialized money supply as deposits, hold those liabilities on their balance sheets, and collect the spread between what they pay depositors and what their assets earn, plus transaction fees. They benefit from deposit insurance, lender-of-last-resort access, and the legal finality that the institutional-bearer criterion grants their liabilities. They cannot leave the arrangement: their charters, capital requirements, and clearing access bind them to it.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, chartered_issuing_banks, beneficiary,
    institutional, generational, constrained, national).

% Operate the rails over which dematerialized balances move between institutions and merchants, collecting per-transaction and interchange fees. They profit from the digitization of money and can shift operations across jurisdictions, so they hold leverage over any regulator that wants them to stay.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, payment_networks, beneficiary,
    organized, biographical, mobile, global).

% Have no account at an institutional bearer, so they hold value in cash, informal savings, or goods, and pay check-cashing, remittance, and cash-handling charges for the privilege of participating at the margin. The dematerialized money that counts as money is not available to them, and the digitization of payments raises the cost of the cash they do use. Leaving the local economy entirely is not an option.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, unbanked_households, payer,
    powerless, biographical, trapped, local).

% Take both cash and card payments and pay for both: card interchange to the networks and banks, and cash handling, transport, and insurance costs. They absorb the shift to dematerialized settlement without any voice in the definition of what counts as money, and they cannot refuse the dominant payment rail without losing customers.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, cash_dependent_merchants, payer,
    moderate, biographical, constrained, regional).

% Issue dematerialized claims outside the chartered banking system -- local exchange systems, stablecoins, crypto networks -- and are refused banking access, deposit insurance, and the money label itself. They bear compliance and de-risking costs and are told their instruments are precursors, commodities, or securities rather than money. They would argue in the monetary conversation that they hold dematerialized value just as the institutions do, but they are not admitted to it.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, alternative_money_issuers, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(electronic_money_emergence__first_held_reading, alternative_money_issuers, excluded).

% Compile the monetary aggregates (M1 through M5) from the balance sheets of the banks and the central bank, drawing the boundaries between what counts as money and what counts as near-money. Their definitions determine what the public and the policymakers see as the money supply, and they serve the same authority whose liabilities anchor the criterion. They bear the burden of every definitional revision and cannot set the boundary against the institution they measure.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, monetary_statisticians, agenda_setter,
    organized, generational, constrained, national).

% Read the archival record of institutional holdings, legal recognition, and aggregate definitions to date the emergence of electronic money. They neither collect the seigniorage nor bear the exclusion; they adjudicate between the readings -- event, concept, or statistical artifact -- and their verdicts feed back into how the institutions narrate their own origin.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__first_held_reading, monetary_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(electronic_money_emergence__first_held_reading, central_banks).
narrative_ontology:fixing_cost_class(electronic_money_emergence__first_held_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one recognized unit of account and a final settlement asset so that strangers can discharge obligations, banks can extend elastic credit against dematerialized claims, and a monetary authority can act as lender of last resort in a panic.
% TRANSFER_FUNCTION: Moves purchasing power and value: seigniorage from currency holders to issuers, the deposit-creation spread from borrowers and depositors to banks, and transaction fees from merchants and households to banks and payment networks; in return it moves settlement finality, deposit insurance, and liquidity back toward participants.
% ABSENT_VOICES: Unbanked and cash-only households are absent from the rooms where the aggregates and the emergence date are fixed, and alternative issuers are absent from the banking access that would let them speak as money issuers. They would argue that the institutional-bearer threshold is a regulatory decision dressed as an ontological fact.
% DISAPPEARANCE_RATIONALE: Deposits would lose legal finality, interbank settlement would halt, and every contract denominated in the unit of account would need renegotiation; bilateral credit and commodity money would re-emerge at far lower transaction volume, and the institutions named here would lose their balance sheets.
% FOUNDING_PROBLEM: Commodity money did not scale: coin had to be transported and assayed, credit was fragmented across issuers, and a growing commercial economy had no final settlement asset or lender of last resort in panics.
% FOUNDING_PROBLEM_CORROBORATION: Central banks and chartered issuers attest the problem is still live, citing recurring funding panics and payment-system fragility. Outside the beneficiary set, monetary historians and economists of the banking-school and free-banking lineages, along with the statisticians who compile the aggregates, attest that the settlement problem was solved long before the digitization debate and that the criterion now mostly allocates seigniorage, regulatory privilege, and priority in the historical record. No single party is positioned to settle it.
narrative_ontology:disappearance_verdict(electronic_money_emergence__first_held_reading, world_rearranges).
narrative_ontology:founding_problem_status(electronic_money_emergence__first_held_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(electronic_money_emergence__first_held_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(electronic_money_emergence__first_held_reading, 'none', 1).
narrative_ontology:epsilon_provenance(electronic_money_emergence__first_held_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(electronic_money_emergence__first_held_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(electronic_money_emergence__first_held_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(electronic_money_emergence__first_held_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for what the arrangement does, not for what its defenders say. Base extractiveness 0.58: the seigniorage, the deposit spread, and the transaction fees are real transfers, but the settlement and liquidity services delivered in return are also real, so the extraction rides on a coordination function rather than replacing it. Suppression 0.55: persistence depends on legal tender, charter requirements, capital rules, AML/KYC, and de-risking -- economic and legal coercion, not force -- and alternatives (cash, local exchange, non-bank digital assets) exist but are costly. Accessibility collapse 0.60: once a household understands the arrangement, the practical alternatives shrink to the margin. Resistance 0.35: cash advocacy, local currencies, and crypto are active but fragmented. Theater 0.35: the aggregate definitions and financial-inclusion programming are partly performative, while the settlement core is not. Temporal series share one grid (0, 20, 40, 60, 80, 100) so every metric is authored at every point; the rising curves record digitization and the growth of the compliance apparatus rather than a single cycle.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the central bank's position the criterion is a public good -- a stable unit, a supervised banking system, a lender of last resort. From a chartered issuer's position it is a license with a spread attached. From an unbanked household's position the same arrangement is a gate that charges for entry into one's own economy. From an alternative issuer's position it is a definition enforced through banking access. The engine computes these per-seat readings from power and exit options; the authored metrics do not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries -- central banks, chartered issuers, payment networks -- sit toward the beneficiary end of directionality: value flows to them as seigniorage, spread, and fees, and they set or benefit from the rules. Victims -- unbanked households, cash-dependent merchants, alternative issuers -- sit toward the target end: they pay the exclusion, the fees, and the definitional lockout. Within the victim set the ordering is set by exit and scope: unbanked households are trapped and local-scoped, so their effective extraction is highest; cash-dependent merchants are constrained but regionally mobile and have paying customers; alternative issuers are constrained yet globally scoped and can relocate or exit into the regulated system, so theirs is the lowest of the three. No overrides are authored because the beneficiary/victim declarations plus exit options already carry the true relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The settlement problem the arrangement was built to solve is largely solved, while the seigniorage and the definitional authority persist -- that gap is what a capture reading points at, and why founding_problem_status is authored as contested rather than live. The credit-stability problem, though, recurs in every crisis, so the mandate is not dead either. The classification keeps the two halves separate: reading the arrangement as pure extraction would erase the genuine settlement function, and reading it as pure coordination would erase the exclusion and the rent. The mandate question is left contested in the record rather than resolved by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the emergence of electronic money located in the discrete institutional event (this reading), in the prior conceptual possibility (became_thinkable_reading), or in the later statistical taxonomy that retroactively named the category (m4_m5_collapse_reading)?',
    'Archival comparison of the earliest documented dematerialized institutional holdings against the earlier technical literature and the later aggregate definitions; if the concept was operational before any institution held it, the first-held threshold is a recognition date rather than an ontological one.',
    'Relocating the threshold moves the extraction: under first-held the institutional bearer captures the recognition, under became-thinkable the credit moves to engineers and theorists, and under m4/m5 the extraction is located in the statistical offices.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Which reading of the kernel fixes the emergence threshold.').

omega_variable(
    seigniorage_incidence,
    'Which seat actually captures the extraction of the dematerialized money arrangement -- central banks through seigniorage, chartered banks through the deposit spread, or treasuries through remittances?',
    'Consolidated balance-sheet accounting of central bank remittances, bank net interest margins, and payment-network fees over a common period.',
    'If the chartered banks capture most of it, the gain flow names them and the criterion is a banking-sector privilege; if the central bank does, the criterion is monetary-sovereignty rent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seigniorage_incidence, empirical, 'Where the extraction of the monetary arrangement lands.').

omega_variable(
    institutional_necessity_of_bearer,
    'Is an institutional bearer structurally necessary for dematerialized money to settle, or is the bearer criterion a regulatory monopoly layered over a settlement function that could run on other rails?',
    'Natural experiments from jurisdictions that admit non-bank issuers into settlement (stablecoin regimes, postal and mobile money systems) -- whether finality and stability hold without a chartered bearer.',
    'If the bearer is not necessary, the extraction measured here is rent rather than coordination cost and the arrangement moves toward pure extraction; if it is necessary, most of the measured cost is the price of settlement itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_necessity_of_bearer, conceptual, 'Whether the institutional bearer is coordination necessity or regulatory monopoly.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(electronic_money_emergence__first_held_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(elec_tr_t0, electronic_money_emergence__first_held_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(elec_tr_t20, electronic_money_emergence__first_held_reading, theater_ratio, 20, 0.15).
narrative_ontology:measurement(elec_tr_t40, electronic_money_emergence__first_held_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(elec_tr_t60, electronic_money_emergence__first_held_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(elec_tr_t80, electronic_money_emergence__first_held_reading, theater_ratio, 80, 0.32).
narrative_ontology:measurement(elec_tr_t100, electronic_money_emergence__first_held_reading, theater_ratio, 100, 0.35).

% Extraction over time
narrative_ontology:measurement(elec_be_t0, electronic_money_emergence__first_held_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(elec_be_t20, electronic_money_emergence__first_held_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(elec_be_t40, electronic_money_emergence__first_held_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(elec_be_t60, electronic_money_emergence__first_held_reading, base_extractiveness, 60, 0.5).
narrative_ontology:measurement(elec_be_t80, electronic_money_emergence__first_held_reading, base_extractiveness, 80, 0.55).
narrative_ontology:measurement(elec_be_t100, electronic_money_emergence__first_held_reading, base_extractiveness, 100, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(elec_su_t0, electronic_money_emergence__first_held_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(elec_su_t20, electronic_money_emergence__first_held_reading, suppression_requirement, 20, 0.28).
narrative_ontology:measurement(elec_su_t40, electronic_money_emergence__first_held_reading, suppression_requirement, 40, 0.35).
narrative_ontology:measurement(elec_su_t60, electronic_money_emergence__first_held_reading, suppression_requirement, 60, 0.42).
narrative_ontology:measurement(elec_su_t80, electronic_money_emergence__first_held_reading, suppression_requirement, 80, 0.5).
narrative_ontology:measurement(elec_su_t100, electronic_money_emergence__first_held_reading, suppression_requirement, 100, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(electronic_money_emergence__first_held_reading, resource_allocation).
narrative_ontology:affects_constraint(electronic_money_emergence__first_held_reading, electronic_money_emergence__became_thinkable_reading).
narrative_ontology:affects_constraint(electronic_money_emergence__first_held_reading, electronic_money_emergence__m4_m5_collapse_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the electronic_money_emergence kernel: first_held_reading (this file, the discrete institutional event and its legal/regulatory observability), became_thinkable_reading (the prior conceptual possibility), and m4_m5_collapse_reading (the retroactive statistical category). Each reading has its own extraction profile and its own beneficiary structure -- the first-held reading locates the gain with the institutional bearer and its chartered banks, the thinkable reading with the technical community, the m4/m5 reading with the statistical offices -- so they are separate constraints rather than one constraint with a measurement parameter. They are linked here so contamination or revision in one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
