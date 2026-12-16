% ============================================================================
% CONSTRAINT STORY: digital_money_emergence_boundary__consumer_holdings_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_digital_money_emergence_boundary__consumer_holdings_reading, []).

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
 *   constraint_id: digital_money_emergence_boundary__consumer_holdings_reading
 *   human_readable: Consumer-Holdings Boundary for Digital Money (E-Money Category and Separate Monetary Aggregate)
 *   domain: economic/financial/monetary
 *
 * SUMMARY:
 *   This is the consumer-holdings reading of the digital-money emergence
 *   boundary: digital money exists when an individual can hold and spend
 *   digital value outside a traditional bank account. On this reading the
 *   decisive events are the 1990s e-purses and stored-value cards and the
 *   2000 E-Money Directive, which made non-bank issuance a legal category and
 *   forced the statistical question of whether a euro in a purse is the same
 *   object as a euro in a deposit. The reading requires the split between
 *   broad bank-deposit aggregates and a separate e-money line (the M4/M5-type
 *   distinction), because if e-money were simply folded into deposits the
 *   boundary would have no content. The seats that draw the boundary are
 *   regulators - the ECB's statisticians for the aggregates, the EU
 *   legislator and national supervisors for the licence - and the seats that
 *   bear it are holders and the 1990s pioneers. The interval 0-30 indexes
 *   1990-2020 at one unit per year.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(digital_money_emergence_boundary__consumer_holdings_reading, 0.52).
domain_priors:suppression_score(digital_money_emergence_boundary__consumer_holdings_reading, 0.6).
domain_priors:theater_ratio(digital_money_emergence_boundary__consumer_holdings_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__consumer_holdings_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(digital_money_emergence_boundary__consumer_holdings_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(digital_money_emergence_boundary__consumer_holdings_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(digital_money_emergence_boundary__consumer_holdings_reading, tangled_rope).
narrative_ontology:human_readable(digital_money_emergence_boundary__consumer_holdings_reading, "Consumer-Holdings Boundary for Digital Money (E-Money Category and Separate Monetary Aggregate)").
narrative_ontology:topic_domain(digital_money_emergence_boundary__consumer_holdings_reading, "economic/financial/monetary").

domain_priors:requires_active_enforcement(digital_money_emergence_boundary__consumer_holdings_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(digital_money_emergence_boundary__consumer_holdings_reading, '22567482-c641-4568-bbea-b9768239af91').
narrative_ontology:cs_kernel_codification('22567482-c641-4568-bbea-b9768239af91', formalized).
narrative_ontology:cs_authority_grounding('22567482-c641-4568-bbea-b9768239af91', expertise).
narrative_ontology:cs_interpretation_layer_present('22567482-c641-4568-bbea-b9768239af91').
narrative_ontology:cs_reading_relation('22567482-c641-4568-bbea-b9768239af91', digital_money_emergence_boundary__conceptualization_reading, coexists_with).
narrative_ontology:cs_reading_relation('22567482-c641-4568-bbea-b9768239af91', digital_money_emergence_boundary__infrastructure_reading, forecloses).
narrative_ontology:cs_axiom('22567482-c641-4568-bbea-b9768239af91', foundational, individual_holding_outside_bank_accounts_constitutes_money).
narrative_ontology:cs_axiom_status(individual_holding_outside_bank_accounts_constitutes_money, holdable).
narrative_ontology:cs_axiom_grounding('22567482-c641-4568-bbea-b9768239af91', individual_holding_outside_bank_accounts_constitutes_money, conventional).
narrative_ontology:cs_axiom('22567482-c641-4568-bbea-b9768239af91', secondary, emoney_requires_aggregate_separation_from_bank_deposits).
narrative_ontology:cs_axiom_status(emoney_requires_aggregate_separation_from_bank_deposits, holdable).
narrative_ontology:cs_axiom_grounding('22567482-c641-4568-bbea-b9768239af91', emoney_requires_aggregate_separation_from_bank_deposits, instrumental).
narrative_ontology:cs_reference_frame('22567482-c641-4568-bbea-b9768239af91', consumer_bearer_holding_criterion).
narrative_ontology:cs_drift_state('22567482-c641-4568-bbea-b9768239af91', post_psd2_digital_wallet_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('22567482-c641-4568-bbea-b9768239af91', '').
narrative_ontology:cs_kernel_id(digital_money_emergence_boundary__consumer_holdings_reading, digital_money_emergence_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__consumer_holdings_reading, ecb_monetary_statisticians).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__consumer_holdings_reading, eu_emoney_regulators).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__consumer_holdings_reading, incumbent_deposit_banks).
narrative_ontology:constraint_beneficiary(digital_money_emergence_boundary__consumer_holdings_reading, licensed_emoney_institutions).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__consumer_holdings_reading, emoney_holders).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__consumer_holdings_reading, stored_value_pioneers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(digital_money_emergence_boundary__consumer_holdings_reading, licensed_emoney_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Compiles the euro-area monetary aggregates and decides which liabilities count as money. Bank deposits sit inside the broad aggregates; e-money balances are measured on a separate line so that a euro held in a purse or wallet is not the same statistical object as a euro in a deposit account. Has definitional discretion - it could consolidate non-bank e-money into the aggregates, and it has restated its treatment repeatedly - and gains authority over the money-concept itself from the fact that someone has to decide where the line falls. It bears almost none of the cost of where it draws the line.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, ecb_monetary_statisticians, agenda_setter,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__consumer_holdings_reading, ecb_monetary_statisticians, beneficiary).

% Drafts the e-money directive and, through national competent authorities, licenses and supervises the institutions allowed to issue it. Defines e-money as stored value representing a claim on the issuer, issued on receipt of funds, accepted by third parties; sets initial capital, safeguarding of the float, and redemption rules; and can widen or narrow the category by amendment, as it did in 2009 and again in the payment-services revision. Its authority rests on being the body that decides what legally counts as electronic money rather than a deposit or a mere payment service, and its reach is increased by every new instrument that has to be classified.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, eu_emoney_regulators, agenda_setter,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__consumer_holdings_reading, eu_emoney_regulators, beneficiary).

% Hold the existing monetary franchise: their sight deposits are money, they create money by lending, and they were among the first issuers of 1990s e-purses. The new category leaves their balance sheets inside the aggregates while confining non-bank issuers to fully backed, non-lending value, so the bank-centred monetary order is preserved even as digital issuance grows. They can participate in the new category, ignore it, or lobby over its perimeter, and the boundary costs them little either way.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, incumbent_deposit_banks, beneficiary,
    powerful, generational, mobile, continental).

% Obtain the legal category of e-money institution, which lets them issue electronic value across the EU under a passport without becoming banks. What flows to them is the right to exist as issuers, to hold customer funds, and to earn income on the safeguarded float; what flows from them is initial and ongoing own funds, restrictions on the assets backing the value, a prohibition on lending the float, and redemption at par on demand. The licence is simultaneously their benefit and their cost, and leaving the category means becoming a payment institution, a bank, or unlicensed.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, licensed_emoney_institutions, beneficiary,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(digital_money_emergence_boundary__consumer_holdings_reading, licensed_emoney_institutions, payer).

% Individuals who load value onto a card, purse, or wallet and spend it. They receive a convenient instrument and a claim against the issuer; they bear weaker protection than depositors, redemption conditions and early-period fees, acceptance gaps where merchants do not take the value, and the risk that safeguarded funds are imperfectly protected if the issuer fails. Their balances are defined out of the money stock even while they are holding them. Exit is to cash or a bank account, both of which remain available, so the boundary acts on them less as a cage than as a ceiling on what the instrument can become.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, emoney_holders, payer,
    moderate, biographical, constrained, national).

% The 1990s operators of e-purses, stored-value cards, and digital cash: bank consortia, independent firms, and telecommunications companies wanting to put value on phones. They bore the development cost of consumer-held digital value and then found either that their product was not legally money, or that staying legal meant becoming a licensed institution or partnering with a bank. Several exited by failure or acquisition; the category that survived was the regulated one, not the one that innovated.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, stored_value_pioneers, payer,
    organized, biographical, constrained, continental).

% Would press for deposit-equivalent protection for holders: redemption at par without fee, insurance of the float, clear liability rules, and inclusion of e-money balances in the deposit-guarantee conversation. They are heard in consultations but are not the body that defines the aggregates or licenses the issuers, and the early redemption-fee regime and the lighter prudential treatment were precisely what they objected to. Their absence from the definitional decision is structural: the boundary is negotiated between issuers and supervisors, and holders are represented only indirectly.
narrative_ontology:constraint_stakeholder(digital_money_emergence_boundary__consumer_holdings_reading, consumer_advocacy_groups, excluded,
    organized, biographical, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(digital_money_emergence_boundary__consumer_holdings_reading, incumbent_deposit_banks).
narrative_ontology:fixing_cost_class(digital_money_emergence_boundary__consumer_holdings_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a common legal and statistical object out of many incompatible stored-value schemes: one definition of electronic money, one passportable licence, and one aggregate line that lets a holder's balance be measured distinctly from a bank deposit. Without it, each issuer's value is a private coupon and no one - issuer, supervisor, or statistician - can say what is money.
% TRANSFER_FUNCTION: Moves value from holders to issuers as a safeguarded float; moves the monetary franchise away from non-bank issuers and back toward deposit institutions by keeping the money-creating perimeter with banks; and moves definitional authority to the regulators who decide which balances count as money.
% ABSENT_VOICES: Merchants who must accept the value, holders who want deposit-equivalent protection, and issuers who wanted to pay interest on or lend the float would all object if seated. Merchants are outside the definition entirely - acceptance is assumed, not negotiated; holders are represented only through consultation; issuers wanting to lend are excluded by the prohibition itself.
% DISAPPEARANCE_RATIONALE: If the boundary vanished overnight, e-money issuers would be treated either as banks, with deposit insurance and credit creation, or as unregulated stored value; the aggregates would have to absorb non-bank float; and holders would carry digital value with no defined claim. The licensing, safeguarding, and measurement arrangements all depend on the distinction existing, and each would have to be rebuilt on a different basis.
% FOUNDING_PROBLEM: By the mid-1990s an individual could carry digital value on a card or purse issued by a bank, a consortium, or a technology firm, but nothing said whether that value was a deposit, a security, or money; issuers faced divergent national rules and statistical authorities could not measure the balances. The problem was to define the object so that it could be issued, supervised, and counted.
% FOUNDING_PROBLEM_CORROBORATION: Regulators attest that the definition problem was real and remains open: the 2009 revision and the 2015 payment-services revision each rewrote the category, and the later crypto-asset frameworks reopened it again. Issuers and consumer advocates attest that it was solved in the banks' favour rather than the holders', pointing to the non-lending restriction, the separate aggregate line, and the early redemption-fee regime. No source outside the benefiting parties attests that the current boundary is the natural one.
narrative_ontology:disappearance_verdict(digital_money_emergence_boundary__consumer_holdings_reading, world_rearranges).
narrative_ontology:founding_problem_status(digital_money_emergence_boundary__consumer_holdings_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(digital_money_emergence_boundary__consumer_holdings_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(digital_money_emergence_boundary__consumer_holdings_reading, 'none', 1).
narrative_ontology:epsilon_provenance(digital_money_emergence_boundary__consumer_holdings_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(digital_money_emergence_boundary__consumer_holdings_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(digital_money_emergence_boundary__consumer_holdings_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(digital_money_emergence_boundary__consumer_holdings_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement does two things at once and both are real. It coordinates: a single definition of e-money, a passportable licence, safeguarding rules, and an aggregate line turn hundreds of incompatible stored-value schemes into one measurable object. It extracts: the same definition - fully backed, non-lending, redeemable at par - confines non-bank issuers to a wrapper role while bank deposits stay inside the money-creating perimeter, and the licence that lets issuers exist is the licence that limits them. Extractiveness is authored at 0.52: the arrangement transfers real value (float income, franchise, definitional authority) but most of its cost is compliance rather than expropriation. Suppression is 0.60: a licence is compulsory to issue legally and the category excludes unlicensed stored value, though holders keep cash and deposit exits. Theater is 0.40: the stated rationale (consumer protection, market integration) is partly the actual function and partly cover for the bank-centred perimeter. Accessibility collapse is 0.45 and resistance 0.40: alternatives remained workable, and the 1990s e-purse market resisted adoption so effectively that most pioneers failed. Claim and metrics are authored independently - the claim is what I take the structure to be, the metrics what I take its operation to be - so any divergence the engine computes is the measurement, not an error. The measurement grid is shared: all three tracked metrics are authored at t = 0, 5, 10, 15, 20, 25, 30. The trajectory is not monotonic: extractiveness and suppression jump at 2000 when the directive creates the licence, peak around 2005 as the e-purses collapse and the category hardens, dip around 2010 as the 2009 revision relaxes capital and investment rules, and rise again toward 2020 as anti-money-laundering requirements and the payment-services revision reallocate the boundary. Theater rises slowly and monotonically, the expected signature of a category whose original justification (enabling innovation) has been progressively replaced by perimeter maintenance.
 *
 * PERSPECTIVAL GAP:
 *   From the regulators' seats the boundary is a definitional achievement: someone must say what counts as money, and the separation of e-money from deposits is what makes supervision and measurement possible at all. From the issuers' seat the same boundary is a ceiling: the licence is granted on condition that they do not do what banks do. From the holders' seat it is nearly invisible: the difference between a purse balance and a deposit appears only at redemption, at fees, or at insolvency. From the pioneers' seat it is exclusion: the design that made the product interesting - lending the float, interest-bearing value, non-bank issuance at scale - was precisely what the category forbade.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the ECB statisticians and the EU e-money regulators, who gain definitional authority from the boundary and whose framework is preserved by it; incumbent deposit banks, whose liabilities remain the canonical money while new issuers are confined to fully backed value; and licensed e-money institutions, which gain a legal existence and a passport they would not otherwise have. Payers: e-money holders, who carry the instrument's risk with weaker protection than depositors and whose balances are defined out of the money stock; and stored-value pioneers, who paid the development cost and then faced the choice between the regulated category and the market. The asymmetry is specific: the two seats that decide the boundary are also among its beneficiaries, while the seats that bear it have no role in defining it. gain_flow names incumbent_deposit_banks because the material receipt of the boundary is the preservation of the deposit-money franchise - the regulators' receipt is authority rather than gain, and the issuers' is a licence with conditions. fixing_cost is prohibitive: reopening the monetary perimeter would require legislation, bank consent, and a statistical rebuild, and twenty-five years of record show incremental rather than fundamental reform.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem here is distinguishing a genuine coordination function from a definitional rent. If the boundary were pure extraction, the e-money category would exist only to suppress non-bank issuance and its persistence would rest on coercion alone. If it were pure coordination, the category would be a neutral standard and the separate aggregate line a measurement convenience with no distributional content. The tangled_rope reading holds that both are true of the same instrument: the passport and safeguarding rules are real coordination, and the non-lending restriction plus the aggregate separation are real extraction. The mandatrophy question is whether the coordination function has since atrophied - e-money's float is now largely a wrapper around deposits, and the payment-services revision moved much of the interesting activity out of the category - which would push the arrangement toward piton. The evidence is mixed and is recorded in the omegas rather than resolved here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the emergence boundary located in what became thinkable, in what became transferable, or in what an individual could hold outside a bank account?',
    'Compare the readings'' structural deltas on the same kernel: the conceptualization reading turns on formalization (Chaum 1985), the infrastructure reading on settlement rails (ATM 1967, ACH 1972, SWIFT 1977), and this consumer-holdings reading on bearer holding plus a legal category for non-bank issuance (2000 EMD). The disagreement is in the criterion for money - a thinkable protocol, a transferable claim, or a held instrument - not in the dates.',
    'If holding is the criterion, the legal category is constitutive and the extraction measured here is real; if transfer is the criterion, this reading''s boundary is administrative and its extraction is regulatory overhead on a settlement system that already existed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel digital_money_emergence_boundary; this story instantiates consumer_holdings_reading. The readings disagree on the criterion for money, not on chronology.').

omega_variable(
    aggregate_separation_contingency,
    'Is the separate aggregate line for e-money a measurement necessity or an institutional choice that protects the deposit franchise?',
    'Compare jurisdictions and issuer types: where e-money is issued by banks and backed by deposits it is consolidated into the aggregates; where it is issued by non-banks it has been measured separately or excluded. Comparing the same instrument issued by a bank and by an e-money institution would isolate the status effect from the instrument effect.',
    'If technical, the boundary is a measurement artifact with no extraction; if institutional, the separation is the mechanism by which banks retain the money-creating perimeter and the extraction measured here is real.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(aggregate_separation_contingency, conceptual, 'Whether the M4/M5-type split is measurement necessity or franchise protection.').

omega_variable(
    redemption_backing_wrapper,
    'Does 1:1 backing plus redemption at par make e-money a wrapper for bank money rather than a distinct money form?',
    'Trace the backing assets: if the float is held as bank deposits, every unit of e-money is a claim on a deposit and net money creation is nil; if it is held in other safe assets, the issuer substitutes for bank issuance. Aggregate data on the float''s composition would settle it.',
    'If a wrapper, the consumer-holding criterion identifies a payment convenience rather than a monetary innovation, and the extraction measured here is almost entirely regulatory.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(redemption_backing_wrapper, empirical, 'Whether e-money is a wrapper around deposits or a distinct money form.').

omega_variable(
    epurse_market_failure_cause,
    'Why did the 1990s e-purses fail commercially while the legal category persisted?',
    'Case comparison across bank-led purses (Mondex, Visa Cash), independent digital cash (DigiCash), and successful national schemes (Octopus, GeldKarte), plus the later success of wallets built on cards and phones. If successful schemes share a regulatory status with failures, regulation is not the cause.',
    'If failure was driven by merchant acceptance and network effects, the suppression authored here is too high; if it was driven by the category''s conditions, suppression is too low.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epurse_market_failure_cause, empirical, 'Cause of e-purse commercial failure versus persistence of the category.').

omega_variable(
    holder_protection_gap,
    'Is an e-money holder materially less protected than a depositor, and did the 2009 revision close or narrow the gap?',
    'Compare safeguarding requirements, insolvency priority, and guarantee coverage for e-money against deposit insurance before and after 2009/110/EC, using a failed issuer''s resolution as the test case.',
    'If materially weaker, holders are victims in a stronger sense and the extraction from them is higher; if roughly equivalent, the victim set should narrow to issuers and pioneers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(holder_protection_gap, empirical, 'Holder protection relative to depositors, before and after the 2009 revision.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(digital_money_emergence_boundary__consumer_holdings_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dm_consumer_holdings_tr_t0, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(dm_consumer_holdings_tr_t5, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(dm_consumer_holdings_tr_t10, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(dm_consumer_holdings_tr_t15, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 15, 0.36).
narrative_ontology:measurement(dm_consumer_holdings_tr_t20, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(dm_consumer_holdings_tr_t25, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 25, 0.39).
narrative_ontology:measurement(dm_consumer_holdings_tr_t30, digital_money_emergence_boundary__consumer_holdings_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(dm_consumer_holdings_be_t0, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(dm_consumer_holdings_be_t5, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement(dm_consumer_holdings_be_t10, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 10, 0.46).
narrative_ontology:measurement(dm_consumer_holdings_be_t15, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 15, 0.52).
narrative_ontology:measurement(dm_consumer_holdings_be_t20, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 20, 0.48).
narrative_ontology:measurement(dm_consumer_holdings_be_t25, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 25, 0.5).
narrative_ontology:measurement(dm_consumer_holdings_be_t30, digital_money_emergence_boundary__consumer_holdings_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dm_consumer_holdings_su_t0, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(dm_consumer_holdings_su_t5, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 5, 0.32).
narrative_ontology:measurement(dm_consumer_holdings_su_t10, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(dm_consumer_holdings_su_t15, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(dm_consumer_holdings_su_t20, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(dm_consumer_holdings_su_t25, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(dm_consumer_holdings_su_t30, digital_money_emergence_boundary__consumer_holdings_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(digital_money_emergence_boundary__consumer_holdings_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__consumer_holdings_reading, digital_money_emergence_boundary__conceptualization_reading).
narrative_ontology:affects_constraint(digital_money_emergence_boundary__consumer_holdings_reading, digital_money_emergence_boundary__infrastructure_reading).

% DUAL FORMULATION NOTE:
% The digital_money_emergence_boundary kernel decomposes into three readings with different referents: conceptualization (the protocol becomes thinkable), infrastructure (transfer becomes electronic), and consumer holdings (the individual can hold value outside a bank account). This story is the consumer-holdings reading; its extractiveness is assessed on the standing arrangement that defines digital money by consumer holding and separates e-money from bank deposits. The readings are not measurement variants of one constraint - each has its own stakeholders, its own extraction profile, and its own legal apparatus.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
