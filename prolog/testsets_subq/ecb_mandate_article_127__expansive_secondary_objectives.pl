% ============================================================================
% CONSTRAINT STORY: ecb_mandate_article_127__expansive_secondary_objectives
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ecb_mandate_article_127__expansive_secondary_objectives, []).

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
 *   constraint_id: ecb_mandate_article_127__expansive_secondary_objectives
 *   human_readable: ECB Mandate Article 127 Read as Expansive Secondary Objectives
 *   domain: monetary_policy/constitutional_law/eu_institutional_governance
 *
 * SUMMARY:
 *   Article 127(1) TFEU gives the European System of Central Banks the
 *   primary objective of price stability and, 'without prejudice to' that
 *   objective, support for the Union's general economic policies, including
 *   full employment and balanced economic growth. This constraint is one
 *   reading of that kernel: the expansive reading, which treats the second
 *   clause as operational authority. Under it, when price stability is not
 *   threatened, the Governing Council may give real weight to employment and
 *   growth, and the 'without prejudice' clause structures a discretionary
 *   balance rather than a strict priority rule. The sibling readings of the
 *   same text are the orthodox reading (exclusive focus on a 2% inflation
 *   target, secondary objectives non-operational) and the
 *   climate-incorporation reading (an Article 11 TFEU environmental
 *   integration duty reaching asset purchases and collateral). The three
 *   share a legal text but not a beneficiary set, so they are separate
 *   constraints.
 *
 * KEY AGENTS:
 *   - ecb_governing_council: agenda setter (institutional/constrained) - administers and interprets the mandate
 *   - workers_and_wage_earners: beneficiary and inflation payer (organized/constrained) - gains employment support, bears price-level cost
 *   - indebted_households_and_firms: beneficiary (moderate/constrained) - solvency depends on the policy path
 *   - peripheral_sovereign_issuers: beneficiary (institutional/constrained) - refinancing costs and rollover depend on the policy path
 *   - net_creditor_savers: payer (moderate/constrained) - real returns fall under accommodation
 *   - northern_creditor_member_states: payer and euro beneficiary (institutional/constrained) - carries backstop and political cost, outvoted inside the council
 *   - european_court_of_justice: analytical observer (institutional/analytical) - adjudicates the legal frame
 *   - national_parliamentarians_and_voters: excluded (moderate/constrained) - democratic authority barred from instruction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ecb_mandate_article_127__expansive_secondary_objectives, 0.55).
domain_priors:suppression_score(ecb_mandate_article_127__expansive_secondary_objectives, 0.45).
domain_priors:theater_ratio(ecb_mandate_article_127__expansive_secondary_objectives, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__expansive_secondary_objectives, extractiveness, 0.55).
narrative_ontology:constraint_metric(ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__expansive_secondary_objectives, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(ecb_mandate_article_127__expansive_secondary_objectives, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ecb_mandate_article_127__expansive_secondary_objectives, tangled_rope).
narrative_ontology:human_readable(ecb_mandate_article_127__expansive_secondary_objectives, "ECB Mandate Article 127 Read as Expansive Secondary Objectives").
narrative_ontology:topic_domain(ecb_mandate_article_127__expansive_secondary_objectives, "monetary_policy/constitutional_law/eu_institutional_governance").

domain_priors:requires_active_enforcement(ecb_mandate_article_127__expansive_secondary_objectives).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ecb_mandate_article_127__expansive_secondary_objectives, '2e113e83-e894-4b3c-9f2c-c3f8fca3edea').
narrative_ontology:cs_kernel_codification('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', fixed_text).
narrative_ontology:cs_authority_grounding('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', lineage).
narrative_ontology:cs_interpretation_layer_present('2e113e83-e894-4b3c-9f2c-c3f8fca3edea').
narrative_ontology:cs_reading_relation('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', ecb_mandate_article_127__orthodox_price_stability, coexists_with).
narrative_ontology:cs_reading_relation('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', ecb_mandate_article_127__climate_incorporation, influences).
narrative_ontology:cs_axiom('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', foundational, secondary_objectives_carry_operational_weight).
narrative_ontology:cs_axiom_status(secondary_objectives_carry_operational_weight, holdable).
narrative_ontology:cs_axiom_grounding('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', secondary_objectives_carry_operational_weight, conventional).
narrative_ontology:cs_axiom('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', foundational, discretionary_balancing_legitimate_without_priority_rule).
narrative_ontology:cs_axiom_status(discretionary_balancing_legitimate_without_priority_rule, holdable).
narrative_ontology:cs_axiom_grounding('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', discretionary_balancing_legitimate_without_priority_rule, instrumental).
narrative_ontology:cs_reference_frame('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', treaty_objectives_integration_framework).
narrative_ontology:cs_drift_state('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', post_pandemic_inflation_episode, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2e113e83-e894-4b3c-9f2c-c3f8fca3edea', '').
narrative_ontology:cs_kernel_id(ecb_mandate_article_127__expansive_secondary_objectives, ecb_mandate_article_127).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__expansive_secondary_objectives, workers_and_wage_earners).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__expansive_secondary_objectives, indebted_households_and_firms).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__expansive_secondary_objectives, peripheral_sovereign_issuers).
narrative_ontology:constraint_victim(ecb_mandate_article_127__expansive_secondary_objectives, net_creditor_savers).
narrative_ontology:constraint_victim(ecb_mandate_article_127__expansive_secondary_objectives, northern_creditor_member_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__expansive_secondary_objectives, northern_creditor_member_states).
narrative_ontology:constraint_victim(ecb_mandate_article_127__expansive_secondary_objectives, workers_and_wage_earners).
narrative_ontology:constraint_vindicates(ecb_mandate_article_127__expansive_secondary_objectives, central_bank_independence_doctrine).
narrative_ontology:constraint_vindicates(ecb_mandate_article_127__expansive_secondary_objectives, medium_term_orientation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets rates, asset purchases, collateral terms and the operative interpretation of Article 127. Under this reading it may give employment and growth real weight whenever price stability is not threatened, and the 'without prejudice' clause lets it choose the balance case by case without a fixed priority rule. Its members are unelected, cannot be instructed by member states, and must reconcile twenty national views inside one vote; no exit from the euro system is available to it, only exit from particular decisions.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, ecb_governing_council, agenda_setter,
    institutional, generational, constrained, continental).

% Employment and real wages are supported when policy stays accommodative through slack instead of tightening pre-emptively. The same people bear the inflation that follows when the balancing goes the other way, which is why unions press for the expansive reading while also demanding fiscal compensation. Their exit is constrained: they cannot leave the currency area, and their voice runs through unions and, indirectly, elections.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, workers_and_wage_earners, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ecb_mandate_article_127__expansive_secondary_objectives, workers_and_wage_earners, payer).

% Mortgage holders and leveraged small firms in both periphery and core benefit when rates stay low through weakness. Their debt is denominated in a currency they cannot print, so the policy path decides solvency. They are numerous, dispersed, unorganized as a class, and cannot negotiate with the central bank; exit means default or migration, both costly.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, indebted_households_and_firms, beneficiary,
    moderate, biographical, constrained, national).

% Refinancing costs fall when the central bank can credibly act on growth and employment grounds, and discretionary purchases give their debt room to roll. They sit inside the decision through one council seat each, and their fiscal plans are disciplined by market rates the central bank partly controls. Leaving the euro is prohibitively costly for them, so they depend on the policy path.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, peripheral_sovereign_issuers, beneficiary,
    institutional, generational, constrained, national).

% Households holding deposits and nominal savings receive real returns that shrink when policy stays accommodative. They are dispersed, unorganized, and cannot observe the balancing decisions that cost them. Their exit is to move into other assets, which shifts risk rather than avoiding it, and they have no seat at the table.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, net_creditor_savers, payer,
    moderate, biographical, constrained, national).

% Creditor governments, parliaments and constitutional courts carry the fiscal backstop and political cost of discretionary balancing they do not authorize. They sit inside the Governing Council through their national central banks but are regularly outvoted, and their constitutional courts have asserted review over central-bank operations. They gain from the euro's stability and pay for its transfers, and exit would mean leaving the currency their export economies depend on.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, northern_creditor_member_states, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(ecb_mandate_article_127__expansive_secondary_objectives, northern_creditor_member_states, beneficiary).

% Adjudicates the legal limits of the mandate when national courts or critics bring challenges. It has upheld crisis instruments while attaching conditions, and its reasoning fixes whether the 'without prejudice' clause is treated as a grant of discretion or a subordination rule. It sets no policy, but it determines the frame within which policy can be legally defended.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, european_court_of_justice, observer,
    institutional, generational, analytical, continental).

% Hold the democratic authority the Treaty deliberately places outside monetary policy: member states and institutions are barred from instructing the central bank, and treaty revision requires unanimity. They would object to discretionary balancing on both creditor and debtor grounds, but no vote can reverse a council decision; their levers are appointments and treaty amendment, both slow.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__expansive_secondary_objectives, national_parliamentarians_and_voters, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ecb_mandate_article_127__expansive_secondary_objectives, diffuse).
narrative_ontology:fixing_cost_class(ecb_mandate_article_127__expansive_secondary_objectives, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one monetary policy, one payment and settlement system, one price-level anchor and a lender-of-last-resort function for twenty sovereign fiscal authorities sharing a currency. Without it, member states return to competitive devaluation and exchange-rate conflict, and no national central bank can anchor euro-wide prices alone.
% TRANSFER_FUNCTION: Moves real income and wealth between net debtors and net creditors, between wage earners and holders of nominal claims, and between peripheral and core sovereign issuers, through policy rates, asset purchases and collateral terms. Under this reading, employment and growth outcomes are legitimate inputs into how much is moved and when.
% ABSENT_VOICES: National parliamentarians and voters, who hold democratic authority over monetary policy in principle but are barred from instructing the central bank, and future holders of euro balances, who bear the inflation risk of present balancing and have no seat at all. Both would object to transfers they did not authorize. Their absence is structural, not accidental.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would leave the payment system, the price anchor and the crisis backstop without an operator. Member states would have to reconstitute something like the same institution within weeks, as they did around every crisis instrument, and the distributional conflict now contained inside the mandate would move into open fiscal bargaining among governments.
% FOUNDING_PROBLEM: Post-war European monetary instability and competitive devaluation: how to anchor price expectations in a currency union of unequal economies without subordinating monetary policy to any single national fiscal authority.
% FOUNDING_PROBLEM_CORROBORATION: The central bank and its legal service attest that anchoring remains live and secondary objectives stay subordinate. Outside the benefiting set, monetary economists in both orthodox and post-Keynesian camps, the German Constitutional Court and the European Parliament's economic committee attest that anchoring is largely solved and the mandate now carries distributional questions. No party attests that the founding problem is simply dead, which is why it is contested rather than dead.
narrative_ontology:disappearance_verdict(ecb_mandate_article_127__expansive_secondary_objectives, world_rearranges).
narrative_ontology:founding_problem_status(ecb_mandate_article_127__expansive_secondary_objectives, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ecb_mandate_article_127__expansive_secondary_objectives, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ecb_mandate_article_127__expansive_secondary_objectives, 'none', 1).
narrative_ontology:epsilon_provenance(ecb_mandate_article_127__expansive_secondary_objectives, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ecb_mandate_article_127__expansive_secondary_objectives_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ecb_mandate_article_127__expansive_secondary_objectives, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ecb_mandate_article_127__expansive_secondary_objectives_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is moderate-to-high because monetary policy is a real coordination service that also redistributes large stocks of wealth, and the choice of objective weights is itself distributional: a reading that widens the objective set widens the transfer. Suppression (0.45) is moderate: central-bank independence and the prohibitive cost of euro exit close off alternatives, but the interpretive contest is genuinely open and excluded parties can still litigate and influence appointments. Theater (0.40) is the gap between the mandate language recited in communication and the narrower reaction function observed in practice, widest before 2013 and again after 2022. All three series run on a single shared grid (1999, 2003, 2008, 2011, 2015, 2020, 2022, 2026), so every metric is authored at every examined point; 1999 is the pre-crisis baseline and 2026 equals the base_properties scalar. Extractiveness peaks at the pandemic (0.60), when the balance sheet and the fiscal-monetary boundary were widest, and falls back as inflation forced the 2022-2024 tightening. Suppression requirement is authored because enforcement capacity itself changed: it hardens through the sovereign-debt and pandemic operations and then erodes as inflationary pressure reasserted the price-stability limit.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently from the same structural data. From the agenda-setter seat this is a coordination instrument it manages under legal limits; from the creditor-payer seats the same decisions look like unaccountable transfers; from the debtor-beneficiary seats they look like insurance against unemployment; from the excluded-voter seat the whole arrangement looks like legally protected discretion. The claimed type does not adjudicate that divergence, the engine computes it per seat.
 *
 * DIRECTIONALITY LOGIC:
 *   Workers, indebted households and peripheral issuers are declared beneficiaries, so the engine places them toward the beneficiary end, with their constrained exit keeping them short of the extreme. Net-creditor savers and northern creditor states are declared victims, so the engine places them toward the target end. The court sits analytical with no extraction direction. No directionality overrides are authored: the beneficiary and victim declarations already separate the two institutional seats (peripheral issuers versus northern creditor states) that the power atom alone would conflate, and an atom-level override would wrongly move both.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, anchoring expectations after the inflationary twentieth century, is largely solved, and the expansive reading is one way of re-mandating the institution onto a different problem (employment and distribution) without amending the treaty. That is why the founding-problem status is contested rather than dead: if anchoring were dead while the arrangement still rearranged the world, the genealogy mismatch should flag a zombie, and I do not believe it is dead, because the 2022 inflation episode showed the anchoring problem can return. The opposite mandatrophy risk is real too: that 'employment and growth' becomes cover for discretion benefiting incumbents. Claiming tangled rope rather than rope keeps the extraction in view; claiming it rather than snare keeps the genuine coordination function in view. Receipt check: every named seat was examined and none captures the extraction, because the transfer lands on a dispersed borrower class and the same financial seats appear on both the paying and receiving side of different channels, so gain flow is authored as diffuse rather than as a seat. Fixing cost is prohibitive independently: treaty change requires unanimity and national ratification, and euro exit is prohibitive for every participant. That prohibitive cost does not imply the function has atrophied, so the inert-receipt hypothesis stays a hypothesis, not a verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Does ''without prejudice'' grant operational discretion across the Union''s secondary objectives, or subordinate them to an exclusive price-stability rule?',
    'European Court of Justice preliminary rulings on the mandate''s justiciability, the central bank''s published strategy-review decisions, and estimated reaction functions in episodes when inflation was below target.',
    'If the subordination reading is correct, this constraint collapses into the orthodox reading: the beneficiary set narrows to creditors and core sovereigns, and the extractiveness experienced by debtors falls. If discretion is correct, the broader beneficiary set and the authored extractiveness stand.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel ecb_mandate_article_127 read as expansive_secondary_objectives; sibling readings change the beneficiary set and extractiveness.').

omega_variable(
    secondary_objectives_justiciability,
    'Can secondary objectives be enforced before the European Court of Justice, or are they non-justiciable balancing considerations?',
    'Analysis of the court''s monetary-policy judgments for whether they review the proportionality of balancing or only manifest error and ultra vires.',
    'Non-justiciability would leave the expansive reading as discretionary authority with no external check, raising suppression and pushing authority grounding toward extraction; justiciability would constrain it and could convert the excluded-voter seat into a real participant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secondary_objectives_justiciability, empirical, 'Whether the expansive balancing is legally reviewable.').

omega_variable(
    distributional_incidence_counterfactual,
    'Who actually bears the cost of discretionary balancing, given that measured incidence depends on the unobserved counterfactual policy path?',
    'Counterfactual estimation from episodes where the same shock met different policy paths, plus wealth-account data on who holds nominal versus real assets.',
    'If savers and creditor states are not net losers, the victim set shrinks and the constraint reads closer to rope; if debtor gains concentrate among financial asset holders, the beneficiary set is wrong and the expansive framing is a cover story.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(distributional_incidence_counterfactual, empirical, 'Counterfactual dependence of distributional incidence.').

omega_variable(
    independence_insulation_or_exclusion,
    'Is central-bank independence structural insulation from electoral cycles, or exclusion of democratic alternatives from monetary choice?',
    'Comparative evidence on independence and inflation performance, plus normative analysis of the democratic deficit and of treaty-revision possibilities.',
    'If insulation, the authored suppression overstates coercion because it is a legitimate coordination device; if exclusion, suppression is understated and the excluded-voter seat becomes a central victim rather than a peripheral one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(independence_insulation_or_exclusion, preference, 'Status of central-bank independence: insulation or exclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ecb_mandate_article_127__expansive_secondary_objectives, 1999, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ecb__tr_t1999, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 1999, 0.22).
narrative_ontology:measurement(ecb__tr_t2003, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2003, 0.25).
narrative_ontology:measurement(ecb__tr_t2008, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2008, 0.3).
narrative_ontology:measurement(ecb__tr_t2011, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2011, 0.36).
narrative_ontology:measurement(ecb__tr_t2015, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2015, 0.4).
narrative_ontology:measurement(ecb__tr_t2020, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2020, 0.46).
narrative_ontology:measurement(ecb__tr_t2022, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2022, 0.43).
narrative_ontology:measurement(ecb__tr_t2026, ecb_mandate_article_127__expansive_secondary_objectives, theater_ratio, 2026, 0.4).

% Extraction over time
narrative_ontology:measurement(ecb__be_t1999, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 1999, 0.38).
narrative_ontology:measurement(ecb__be_t2003, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2003, 0.4).
narrative_ontology:measurement(ecb__be_t2008, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2008, 0.46).
narrative_ontology:measurement(ecb__be_t2011, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2011, 0.52).
narrative_ontology:measurement(ecb__be_t2015, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2015, 0.55).
narrative_ontology:measurement(ecb__be_t2020, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2020, 0.6).
narrative_ontology:measurement(ecb__be_t2022, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2022, 0.58).
narrative_ontology:measurement(ecb__be_t2026, ecb_mandate_article_127__expansive_secondary_objectives, base_extractiveness, 2026, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(ecb__su_t1999, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 1999, 0.35).
narrative_ontology:measurement(ecb__su_t2003, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2003, 0.35).
narrative_ontology:measurement(ecb__su_t2008, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2008, 0.4).
narrative_ontology:measurement(ecb__su_t2011, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2011, 0.48).
narrative_ontology:measurement(ecb__su_t2015, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2015, 0.47).
narrative_ontology:measurement(ecb__su_t2020, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2020, 0.52).
narrative_ontology:measurement(ecb__su_t2022, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2022, 0.48).
narrative_ontology:measurement(ecb__su_t2026, ecb_mandate_article_127__expansive_secondary_objectives, suppression_requirement, 2026, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ecb_mandate_article_127__expansive_secondary_objectives, resource_allocation).
narrative_ontology:affects_constraint(ecb_mandate_article_127__expansive_secondary_objectives, ecb_mandate_article_127__orthodox_price_stability).
narrative_ontology:affects_constraint(ecb_mandate_article_127__expansive_secondary_objectives, ecb_mandate_article_127__climate_incorporation).

% DUAL FORMULATION NOTE:
% The Article 127 kernel is decomposed into three readings because the same text yields different extractiveness under different readings: orthodox (price stability exclusive, low extraction from creditors), expansive (secondary objectives operational, transfers toward debtors), climate (Article 11 TFEU integration duty). They share a kernel and a legal text but not a beneficiary set, so they are separate constraints linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
