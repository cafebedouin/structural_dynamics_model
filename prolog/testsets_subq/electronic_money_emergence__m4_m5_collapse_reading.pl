% ============================================================================
% CONSTRAINT STORY: electronic_money_emergence__m4_m5_collapse_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_electronic_money_emergence__m4_m5_collapse_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: electronic_money_emergence__m4_m5_collapse_reading
 *   human_readable: M4/M5 Statistical Distinction as the Constitutive Boundary of Electronic Money
 *   domain: economic/monetary/technology-studies
 *
 * SUMMARY:
 *   The monetary aggregates M4 and M5 were statistical constructs: M4
 *   collected sterling deposits, certificates of deposit, and commercial
 *   paper into a broad measure of the money stock, and M5 added further
 *   wholesale instruments. Because the aggregates counted deposit liabilities
 *   regardless of the medium in which they were recorded, a balance held as
 *   an electronic entry was money by construction. The category 'electronic
 *   money' then took shape against that boundary, largely as a residual:
 *   redeemable stored value issued by non-banks was defined as not-a-deposit,
 *   and therefore as something other than money. On this reading the widely
 *   narrated 'emergence' of electronic money is not an event at all; it is
 *   the retroactive effect of a classification that named its object by where
 *   it drew the line. The claimed type and the authored metrics are
 *   independent facts: the claim is piton, and the metrics describe a
 *   convention that kept being published and revised long after it stopped
 *   informing policy.
 *
 * KEY AGENTS:
 *   - monetary_statistics_authority: agenda setter (institutional/arbitrage) â defines and retires the aggregate rungs and could change the classification at will
 *   - deposit_money_banks: incidental beneficiary (powerful/constrained) â their liabilities are the substance of the measure, yet they did not defend the specific rung
 *   - non_bank_e_money_issuers: target (moderate/constrained) â stored-value liabilities sit outside the aggregates and the legal category is defined as non-deposit
 *   - households_and_savers: diffuse target (powerless/constrained) â savings aggregated with wholesale funding, with no voice in the definitions
 *   - economic_historians: target of category instability (moderate/constrained) â periodizations downstream of rungs they cannot audit
 *   - digital_payment_firms: excluded (organized/constrained) â would argue moneyness should follow function, but are outside the statistical committee
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(electronic_money_emergence__m4_m5_collapse_reading, 0.36).
domain_priors:suppression_score(electronic_money_emergence__m4_m5_collapse_reading, 0.24).
domain_priors:theater_ratio(electronic_money_emergence__m4_m5_collapse_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(electronic_money_emergence__m4_m5_collapse_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(electronic_money_emergence__m4_m5_collapse_reading, suppression_requirement, 0.24).
narrative_ontology:constraint_metric(electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(electronic_money_emergence__m4_m5_collapse_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(electronic_money_emergence__m4_m5_collapse_reading, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(electronic_money_emergence__m4_m5_collapse_reading, piton).
narrative_ontology:human_readable(electronic_money_emergence__m4_m5_collapse_reading, "M4/M5 Statistical Distinction as the Constitutive Boundary of Electronic Money").
narrative_ontology:topic_domain(electronic_money_emergence__m4_m5_collapse_reading, "economic/monetary/technology-studies").

domain_priors:requires_active_enforcement(electronic_money_emergence__m4_m5_collapse_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(electronic_money_emergence__m4_m5_collapse_reading, '65169a59-8739-4a3d-9562-ee85e8f8cd68').
narrative_ontology:cs_kernel_codification('65169a59-8739-4a3d-9562-ee85e8f8cd68', formalized).
narrative_ontology:cs_authority_grounding('65169a59-8739-4a3d-9562-ee85e8f8cd68', expertise).
narrative_ontology:cs_interpretation_layer_present('65169a59-8739-4a3d-9562-ee85e8f8cd68').
narrative_ontology:cs_reading_relation('65169a59-8739-4a3d-9562-ee85e8f8cd68', electronic_money_emergence__became_thinkable_reading, coexists_with).
narrative_ontology:cs_reading_relation('65169a59-8739-4a3d-9562-ee85e8f8cd68', electronic_money_emergence__first_held_reading, influences).
narrative_ontology:cs_axiom('65169a59-8739-4a3d-9562-ee85e8f8cd68', foundational, category_constituted_by_classification).
narrative_ontology:cs_axiom_status(category_constituted_by_classification, holdable).
narrative_ontology:cs_axiom_grounding('65169a59-8739-4a3d-9562-ee85e8f8cd68', category_constituted_by_classification, conventional).
narrative_ontology:cs_axiom('65169a59-8739-4a3d-9562-ee85e8f8cd68', secondary, no_dated_emergence_event).
narrative_ontology:cs_axiom_status(no_dated_emergence_event, holdable).
narrative_ontology:cs_axiom_grounding('65169a59-8739-4a3d-9562-ee85e8f8cd68', no_dated_emergence_event, empirically_contingent).
narrative_ontology:cs_reference_frame('65169a59-8739-4a3d-9562-ee85e8f8cd68', statistical_aggregate_primacy).
narrative_ontology:cs_drift_state('65169a59-8739-4a3d-9562-ee85e8f8cd68', post_m5_retirement, gap(codification_collapse, substantial, true)).
narrative_ontology:cs_created_at('65169a59-8739-4a3d-9562-ee85e8f8cd68', '').
narrative_ontology:cs_kernel_id(electronic_money_emergence__m4_m5_collapse_reading, electronic_money_emergence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(electronic_money_emergence__m4_m5_collapse_reading, deposit_money_banks).
narrative_ontology:constraint_victim(electronic_money_emergence__m4_m5_collapse_reading, non_bank_e_money_issuers).
narrative_ontology:constraint_victim(electronic_money_emergence__m4_m5_collapse_reading, households_and_savers).
narrative_ontology:constraint_victim(electronic_money_emergence__m4_m5_collapse_reading, economic_historians).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Defines the ladder of monetary aggregates, publishes the series, and controls the reporting forms that banks must file. Any rung can be renamed, redefined, or retired by the same body that maintains it, and the highest rung was in fact discontinued. The cost of a bad definition lands mostly on outside users of the data rather than on the authority, whose standing rests on the continuity and technical quality of what it publishes.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, monetary_statistics_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Their liabilities are what the aggregates count, so their balance sheets supply the substance of the measure. They file the returns that constitute the series and are treated as money-creating institutions in policy and in law. They did not object when the broadest rung was retired, which suggests the specific distinction carries little of the benefit they enjoy; the benefit attaches to being inside the deposit boundary at all.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, deposit_money_banks, beneficiary,
    powerful, biographical, constrained, national).

% Issue stored value that is redeemable and usable for payment but is not a deposit. The legal category they occupy is defined negatively: they may not take deposits and must safeguard funds rather than lend them. They carry capital and safeguarding obligations that deposit-taking issuers do not, and their product is classified by what it is not rather than by what it does.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, non_bank_e_money_issuers, payer,
    moderate, biographical, constrained, continental).

% Hold balances that count as money whether or not they use them as a medium of exchange. Their savings are aggregated with wholesale funding, so policy calibrated on the aggregate reacts to things that happen elsewhere. They take no part in choosing the definitions and bear the consequences when the measure misreads the economy.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, households_and_savers, payer,
    powerless, biographical, constrained, national).

% Reconstruct when dematerialized money appeared and find that the answer depends on which rung of the ladder they use as the criterion. Their periodizations inherit a classification they cannot audit, and the series break when a rung is retired or redefined, invalidating comparisons across the break.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, economic_historians, payer,
    moderate, generational, constrained, global).

% Build dematerialized payment instruments and are told by the classification whether what they issue is money, a deposit, or neither. They would argue that the category should follow what an instrument does rather than which balance sheet it sits on, but they are not in the room where the ladder is defined.
narrative_ontology:constraint_stakeholder(electronic_money_emergence__m4_m5_collapse_reading, digital_payment_firms, excluded,
    organized, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(electronic_money_emergence__m4_m5_collapse_reading, diffuse).
narrative_ontology:fixing_cost_class(electronic_money_emergence__m4_m5_collapse_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A statistical standard solves a genuine collective-action problem: institutions, contracts, and policy all need to refer to the same object when they say 'the money stock'. Without a shared definition each participant's measure would be incomparable with everyone else's, and monetary policy could neither be conducted nor audited against anything.
% TRANSFER_FUNCTION: Moves the status of money onto the liabilities of deposit-taking institutions and away from other issuers of redeemable value; moves analytical attention and policy calibration toward the counted sector and away from the uncounted one; and moves compliance cost onto uncounted issuers, who must safeguard rather than lend.
% ABSENT_VOICES: Non-bank issuers and payment firms would argue that moneyness should follow function rather than issuer balance sheet; households whose balances are aggregated with wholesale funding have no representative at all; and historians of technology are consulted only after the definitions are settled. They are outside the statistical committee, which is the room where the distinction is drawn.
% DISAPPEARANCE_RATIONALE: The evidence points both ways. The broadest rung was discontinued and the aggregates continued without it, which suggests the world does not depend on the distinction. But the legal category of electronic money is defined against the deposit boundary that the aggregates draw, so dissolving the classification entirely would reopen deposit insurance, settlement access, and safeguarding rules. The parties dispute which of these is the relevant object of disappearance.
% FOUNDING_PROBLEM: Give the monetary authority a single measure of the public's means of payment and store of value, broad enough to include dematerialized and wholesale money, so that policy could be calibrated and the banking system's liabilities monitored.
% FOUNDING_PROBLEM_CORROBORATION: The administering authority itself attests the problem is dead: the broadest rung was discontinued and the main aggregate was subsequently redefined after it diverged from nominal activity and was distorted by the intermediation it counted. Independent corroboration comes from academic critics of simple-sum aggregation, who argued the measure was not a measure of anything policy-relevant, and from the parallel construction of a separate non-deposit e-money category by other authorities, which conceded that the aggregate boundary did not capture the new instruments.
narrative_ontology:disappearance_verdict(electronic_money_emergence__m4_m5_collapse_reading, contested).
narrative_ontology:founding_problem_status(electronic_money_emergence__m4_m5_collapse_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(electronic_money_emergence__m4_m5_collapse_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(electronic_money_emergence__m4_m5_collapse_reading, 'none', 1).
narrative_ontology:epsilon_provenance(electronic_money_emergence__m4_m5_collapse_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(electronic_money_emergence__m4_m5_collapse_reading_tests).
:- end_tests(electronic_money_emergence__m4_m5_collapse_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.36) rather than high: the classification does allocate the status of money asymmetrically, but no seat captures a rent from the M4/M5 line specifically, and the line was retired without objection. Theater is high (0.58) because the series was maintained after it had ceased to inform policy â published, revised, and cited long after its divergence from nominal activity was documented. Suppression is low (0.24): the reporting requirement is real and legally backed, but no one is prevented from holding or using other forms of value. Accessibility collapse is low-to-moderate (0.35) because alternative money concepts (Divisia indices, flow-of-funds, functional payment measures) remain available to anyone who wants them. Resistance is low (0.22) because sustained opposition came only from academic monetary economists and alternative-money advocates, who had no institutional leverage. The temporal profile uses one shared grid (0, 8, 16, 24, 32, 40): extractiveness rises slowly as the aggregate's function narrows toward legitimating the counted sector and then flattens after retirement, since the category outlived the series; theater rises more steeply and peaks at retirement, which is the clearest evidence that the later years of the distinction were maintained rather than used.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the statistical authority's position the arrangement is a technical service: it publishes a definition, revises it when it fails, and is answerable for accuracy. From the non-bank issuer's position the same arrangement is a boundary that determines what they may do â they may not lend the balances they safeguard, and their product is named by exclusion. From the household's position it is invisible and consequential: the measure shapes the policy that sets the return on savings, but the household cannot contest the definition. The engine computes these divergences from power and exit; this commentary only records where they come from.
 *
 * DIRECTIONALITY LOGIC:
 *   The statistical authority sits nearest the beneficiary end of its own constraint because it can redefine at will and bears little of the cost of a bad definition. Deposit banks sit nearer the beneficiary end than other issuers because their liabilities are the substance of the measure, though their benefit attaches to the deposit boundary rather than to the M4/M5 line. Non-bank issuers, households, and historians all sit toward the target end with constrained exit: they must use the categories to operate but cannot change them. The excluded payment firms are the clearest target-of-exclusion case: they are not coordinated by the classification, they are kept out by it. No overrides are authored because the beneficiary and victim declarations already produce the correct ordering.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim is piton and the metrics support an inertial reading rather than an extractive one. The founding problem is dead: the aggregate was retired by the authority that maintained it. Yet the category it produced persists, so the arrangement is not merely vestigial. The piton/snare distinction matters here: if deposit banks were defending the M4/M5 line for the rents it produced, this would be a snare and we would expect resistance to its retirement. There was none. What persists is not the rung but the boundary it shared with the deposit definition, which is why the disappearance verdict is contested rather than unchanged.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (m4_m5_collapse_reading) of the kernel electronic_money_emergence: what would the sibling readings (became_thinkable_reading, first_held_reading) change structurally?',
    'Hold the referent fixed (the standing monetary-classification arrangement of the late twentieth century) and compare the three readings'' epsilon, victim sets, and periodization: the thinkable reading would name technologists and standards bodies as beneficiaries of the conceptual shift; the first-held reading would name the first dematerialized-liability holder and the settlement institution.',
    'If the sibling readings locate a genuine event, this reading''s claim that the category is a measurement artifact is bounded rather than general: the artifact account would describe the legal-regulatory category while the event account describes the payment practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer omega: sibling readings of the same kernel would restructure the victim set and the periodization.').

omega_variable(
    functional_reality_of_the_category,
    'Does the legal category ''electronic money'' track a functional distinction (dematerialized stored-value payment) or only the balance-sheet boundary that the aggregates draw?',
    'Compare the obligations attached to each side of the boundary: if e-money institutions and deposit-taking banks face different insurance, settlement, and safeguarding regimes for economically identical liabilities, the boundary is classificatory; if the liabilities differ in redemption and credit risk, it tracks function.',
    'If classificatory, the measured extractiveness is attributable to the convention and the reading''s artifact claim holds for the legal category; if functional, the convention is a rough proxy for a real distinction and the extractiveness sits in the underlying chartering arrangement instead.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(functional_reality_of_the_category, empirical, 'Whether the money/deposit boundary corresponds to a functional difference.').

omega_variable(
    retirement_counterfactual,
    'When the broadest rung was discontinued and the main aggregate redefined, did the ''electronic money'' category change? If not, the category is not constituted by the aggregate distinction.',
    'Trace the category through its legal codification: if the e-money category survived the aggregate''s retirement unchanged, the causal direction claimed by this reading is weakened; if the category was re-derived from the deposit boundary each time, it is supported.',
    'A null result would reduce this reading to a claim about origins rather than constitution, shifting the constraint toward the first_held reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(retirement_counterfactual, empirical, 'Natural experiment on the reading''s causal claim: the retirement of the broadest aggregate rung.').

omega_variable(
    incidence_of_the_classification_cost,
    'Who actually bears the cost of a mis-specified money measure: excluded issuers, deposit holders, or the policy authority itself?',
    'Compare the distributional effects of aggregate-guided policy errors (inflation surprises borne by savers) with the compliance costs borne by excluded issuers; both are measurable in principle.',
    'If the cost is concentrated on households, the powerless seat''s directionality moves toward the target end; if borne mainly by the authority''s credibility, it is symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(incidence_of_the_classification_cost, preference, 'Distribution of the classification''s costs.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(electronic_money_emergence__m4_m5_collapse_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(elec_tr_t0, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(elec_tr_t8, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 8, 0.36).
narrative_ontology:measurement(elec_tr_t16, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 16, 0.44).
narrative_ontology:measurement(elec_tr_t24, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 24, 0.52).
narrative_ontology:measurement(elec_tr_t32, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 32, 0.58).
narrative_ontology:measurement(elec_tr_t40, electronic_money_emergence__m4_m5_collapse_reading, theater_ratio, 40, 0.58).

% Extraction over time
narrative_ontology:measurement(elec_be_t0, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(elec_be_t8, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 8, 0.3).
narrative_ontology:measurement(elec_be_t16, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 16, 0.32).
narrative_ontology:measurement(elec_be_t24, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 24, 0.34).
narrative_ontology:measurement(elec_be_t32, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 32, 0.36).
narrative_ontology:measurement(elec_be_t40, electronic_money_emergence__m4_m5_collapse_reading, base_extractiveness, 40, 0.36).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(electronic_money_emergence__m4_m5_collapse_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(electronic_money_emergence__m4_m5_collapse_reading, information_standard).
narrative_ontology:affects_constraint(electronic_money_emergence__m4_m5_collapse_reading, became_thinkable_reading).
narrative_ontology:affects_constraint(electronic_money_emergence__m4_m5_collapse_reading, first_held_reading).

% DUAL FORMULATION NOTE:
% The kernel electronic_money_emergence decomposes into three readings that share a referent but not an epsilon: became_thinkable_reading (emergence at conceptual availability), first_held_reading (emergence at first institutional holding), and m4_m5_collapse_reading (the category was constituted retroactively by the M4/M5 statistical distinction). This reading's epsilon is authored for the standing classification arrangement, not for its own endorsed alternative, and its victim set (excluded issuers, aggregated savers, category-dependent historians) differs from what the sibling readings would declare.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
