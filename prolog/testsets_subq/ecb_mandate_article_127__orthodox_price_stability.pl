% ============================================================================
% CONSTRAINT STORY: ecb_mandate_article_127__orthodox_price_stability
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ecb_mandate_article_127__orthodox_price_stability, []).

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
 *   constraint_id: ecb_mandate_article_127__orthodox_price_stability
 *   human_readable: Article 127 TFEU under the orthodox price-stability reading: exclusive 2% inflation focus with secondary objectives treated as non-operational
 *   domain: economic/political/legal
 *
 * SUMMARY:
 *   Article 127(1) TFEU assigns the European System of Central Banks the
 *   primary objective of price stability and directs it to support the
 *   Union's general economic policies without prejudice to that objective.
 *   This story is one reading of that kernel: the orthodox reading, under
 *   which the primary objective is exclusive and the secondary objectives are
 *   subordinate to the point of non-operability, with the 2% HICP target as
 *   the operational definition of price stability. The constraint is not the
 *   Treaty text alone but the text as administered by the Governing Council
 *   and defended by the creditor-oriented constituency of the currency union.
 *   It is enforced through interest-rate setting, through the interpretive
 *   apparatus (the 1998 stability-oriented strategy, the 2003 review, the
 *   2021 review's symmetric 2% target and climate action plan), and through
 *   central-bank independence. Its coordination function is real: a credible
 *   nominal anchor solves a genuine expectations problem in a multi-state
 *   currency union with no fiscal union. Its distributive function is also
 *   real: the disinflationary path transfers real wealth from net debtors to
 *   net creditors, allocates adjustment onto wage earners and high-debt
 *   sovereigns, and treats climate risk as outside the mandate. Sibling
 *   readings of the same kernel instantiate different constraints with
 *   different beneficiary sets; this file generates only the orthodox
 *   reading.
 *
 * KEY AGENTS:
 *   - ecb_governing_council: administrator of the mandate hierarchy (institutional/constrained) - decides what counts as monetary-policy justification
 *   - financial_creditors_and_bondholders: primary beneficiary (powerful/mobile) - hold nominal claims whose real value the arrangement protects
 *   - net_creditor_households: passive beneficiary (moderate/constrained) - savers without policy leverage
 *   - creditor_member_states: institutional beneficiary (institutional/constrained) - low-debt creditor sovereigns sheltered by the stance
 *   - net_debtor_households: primary target (powerless/trapped) - owe nominal debt in a currency they cannot leave
 *   - high_debt_peripheral_sovereigns: institutional target (institutional/constrained) - carry adjustment without mandate-based accommodation
 *   - wage_earners_and_organised_labour: organized target (organized/constrained) - wages disciplined by the disinflation path
 *   - climate_exposed_populations: excluded target (powerless/trapped) - bear externalized climate risk with no seat
 *   - european_court_of_justice: analytical observer and ultimate legal interpreter (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ecb_mandate_article_127__orthodox_price_stability, 0.58).
domain_priors:suppression_score(ecb_mandate_article_127__orthodox_price_stability, 0.72).
domain_priors:theater_ratio(ecb_mandate_article_127__orthodox_price_stability, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__orthodox_price_stability, extractiveness, 0.58).
narrative_ontology:constraint_metric(ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__orthodox_price_stability, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(ecb_mandate_article_127__orthodox_price_stability, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ecb_mandate_article_127__orthodox_price_stability, tangled_rope).
narrative_ontology:human_readable(ecb_mandate_article_127__orthodox_price_stability, "Article 127 TFEU under the orthodox price-stability reading: exclusive 2% inflation focus with secondary objectives treated as non-operational").
narrative_ontology:topic_domain(ecb_mandate_article_127__orthodox_price_stability, "economic/political/legal").

domain_priors:requires_active_enforcement(ecb_mandate_article_127__orthodox_price_stability).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ecb_mandate_article_127__orthodox_price_stability, 'de46f23a-c95e-4ce2-9f9b-3b943eb8c49a').
narrative_ontology:cs_kernel_codification('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', fixed_text).
narrative_ontology:cs_authority_grounding('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', expertise).
narrative_ontology:cs_interpretation_layer_present('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a').
narrative_ontology:cs_reading_relation('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', ecb_mandate_article_127__expansive_secondary_objectives, coexists_with).
narrative_ontology:cs_reading_relation('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', ecb_mandate_article_127__climate_incorporation, influences).
narrative_ontology:cs_axiom('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', foundational, price_stability_priority_excludes_discretionary_balancing).
narrative_ontology:cs_axiom_status(price_stability_priority_excludes_discretionary_balancing, holdable).
narrative_ontology:cs_axiom_grounding('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', price_stability_priority_excludes_discretionary_balancing, conventional).
narrative_ontology:cs_axiom('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', secondary, credibility_depends_on_single_numeric_anchor).
narrative_ontology:cs_axiom_status(credibility_depends_on_single_numeric_anchor, holdable).
narrative_ontology:cs_axiom_grounding('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', credibility_depends_on_single_numeric_anchor, empirically_contingent).
narrative_ontology:cs_reference_frame('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', price_stability_primacy).
narrative_ontology:cs_drift_state('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', post_2021_strategy_review, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('de46f23a-c95e-4ce2-9f9b-3b943eb8c49a', '').
narrative_ontology:cs_kernel_id(ecb_mandate_article_127__orthodox_price_stability, ecb_mandate_article_127).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__orthodox_price_stability, financial_creditors_and_bondholders).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__orthodox_price_stability, net_creditor_households).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__orthodox_price_stability, creditor_member_states).
narrative_ontology:constraint_victim(ecb_mandate_article_127__orthodox_price_stability, net_debtor_households).
narrative_ontology:constraint_victim(ecb_mandate_article_127__orthodox_price_stability, high_debt_peripheral_sovereigns).
narrative_ontology:constraint_victim(ecb_mandate_article_127__orthodox_price_stability, wage_earners_and_organised_labour).
narrative_ontology:constraint_victim(ecb_mandate_article_127__orthodox_price_stability, climate_exposed_populations).
narrative_ontology:constraint_vindicates(ecb_mandate_article_127__orthodox_price_stability, price_stability_primacy_doctrine).
narrative_ontology:constraint_vindicates(ecb_mandate_article_127__orthodox_price_stability, single_numeric_anchor_credibility_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Governing Council, with the Executive Board, sets policy rates, designs asset-purchase and collateral frameworks, and publishes the strategy that defines what price stability means. It administers the mandate hierarchy: it decides whether a given action is justified by the primary objective or by a secondary one, and it revisits that decision in periodic strategy reviews. Members serve long non-renewable terms and cannot be removed for policy disagreement, so exiting the constraint while in office is effectively unavailable; they are bound by a Treaty text they cannot amend.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, ecb_governing_council, agenda_setter,
    institutional, generational, constrained, global).

% Hold institutional and household nominal claims (bonds, deposits, pension assets) whose real value is protected when inflation is held at or below target. They press policy through market pricing, can reallocate across currencies and instruments, and argue publicly that the target should be met without tolerance. The 2022-24 inflation episode cut their real returns too, so their benefit is conditional on the target being met, not on its mere declaration.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, financial_creditors_and_bondholders, beneficiary,
    powerful, biographical, mobile, global).

% Savers with deposits and funded pensions who receive the mandated protection of real value but hold no lever over policy. They cannot opt out of the currency, and years of low real rates during asset purchases hurt them as much as inflation does; their benefit is real but passive and uneven across the cycle.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, net_creditor_households, beneficiary,
    moderate, biographical, constrained, national).

% Member states with net external creditor positions and low debt, represented in the Eurogroup and Council, whose fiscal position is sheltered by low inflation and by the refusal to treat fiscal support as an operational objective. They can influence the mandate through Treaty-amendment proposals and through appointments to the ECB bodies; they cannot leave the currency without destroying the arrangement they benefit from.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, creditor_member_states, beneficiary,
    institutional, generational, constrained, national).

% Households with mortgages and consumer debt owing fixed nominal amounts in a currency they cannot leave. Disinflation raises the real burden of their debt, and the mandate hierarchy gives them no seat where relief could be argued; they absorb adjustment through real income losses rather than debt restructuring. Emigrating does not remove euro-denominated liabilities, so exit is not available to them.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, net_debtor_households, payer,
    powerless, biographical, trapped, national).

% Governments with large debt stocks that carry the adjustment burden of a disinflationary stance and are denied mandate-based fiscal accommodation. They argue in the Council and in public that the without-prejudice clause should allow operational weight on growth and employment; they face bond-market discipline that the creditor stance has no incentive to relax. Their formal standing in the Council is equal, but the mandate reading leaves them as policy takers.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, high_debt_peripheral_sovereigns, payer,
    institutional, generational, constrained, national).

% Workers and the unions bargaining for them, whose nominal wages are the variable a disinflationary path most directly disciplines. They bear adjustment through real wage compression and higher unemployment when the target is enforced from above, and they contest the claim that their bargaining is the source of inflation. Their access to the interpretive process is limited to consultations and public advocacy.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, wage_earners_and_organised_labour, payer,
    organized, biographical, constrained, national).

% People exposed to climate hazards with no standing in the mandate's interpretive process. The orthodox reading holds that environmental policy belongs to the Union's legislative actors, so monetary tools are not used for climate ends, and these populations bear the consequences of a macro policy that treats climate risk as external. They cannot exit the hazard and are not represented in the Governing Council.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, climate_exposed_populations, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(ecb_mandate_article_127__orthodox_price_stability, climate_exposed_populations, excluded).

% Adjudicates the legal meaning of Article 127 when the mandate's scope is challenged, as in the Gauweiler and Weiss judgments on asset purchases and the 2020 clash with the Bundesverfassungsgericht. It can declare an ECB act ultra vires or disproportionate; it has not declared secondary objectives non-operational, so its adjudication remains a live site of the kernel contest. It neither collects from nor pays for the mandate's operation.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__orthodox_price_stability, european_court_of_justice, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ecb_mandate_article_127__orthodox_price_stability, financial_creditors_and_bondholders).
narrative_ontology:fixing_cost_class(ecb_mandate_article_127__orthodox_price_stability, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a public nominal anchor for a currency union of many states without a fiscal union: it coordinates wage- and price-setting expectations, lending and borrowing contracts, and cross-border capital pricing around one announced target, so that dispersed agents can plan long-term contracts without each having to forecast the central bank's discretion.
% TRANSFER_FUNCTION: Moves real purchasing power from net nominal debtors to net nominal creditors along the disinflation path, and moves the adjustment burden (unemployment, real wage compression, fiscal consolidation) from creditor states and bondholders to wage earners, debtor households and high-debt sovereigns; it also shifts climate-related risk-bearing costs onto vulnerable and future populations by keeping environmental considerations outside the operational mandate.
% ABSENT_VOICES: Climate-exposed populations and future generations have no seat in the Governing Council; debtor households in peripheral member states are represented only by national officials whose votes are outvoted or bargained away; labour is consulted rather than seated; the European Parliament has only appointment and testimony roles. They would contest the claim that the 2% target is a technical, distribution-neutral standard.
% DISAPPEARANCE_RATIONALE: If the 2% anchor and the primacy doctrine vanished overnight, markets would reprice the euro's nominal anchor within hours, long-term contracts would be renegotiated on wider uncertainty premia, wage- and price-setters would lose their focal point, and both creditor and debtor member states would face a redistribution shock. The coordination function is real and would be missed, which is exactly why the distributive question cannot be settled by pointing to it.
% FOUNDING_PROBLEM: The 1970s stagflation and the European inflation traumas of the twentieth century, plus the credibility problem of discretionary monetary policy: a currency union lacking a credible nominal anchor would inherit the Bundesbank's discipline only partially while having no common fiscal policy, and would be vulnerable to inflation-driven fiscal dominance.
% FOUNDING_PROBLEM_CORROBORATION: The ECB and the Bundesbank attest the problem is still live, citing the 2022-24 inflation surge; the European Court of Justice in Weiss and Gauweiler attests the mandate is legally settled but subject to proportionality review; outside the beneficiary set, the ETUC, climate advocacy organisations and peripheral-state fiscal officials attest that price stability has been secured while the hierarchy now performs a distributional function, and academic monetary economics is split between the credibility literature and dual-mandate or price-level-targeting critics.
narrative_ontology:disappearance_verdict(ecb_mandate_article_127__orthodox_price_stability, world_rearranges).
narrative_ontology:founding_problem_status(ecb_mandate_article_127__orthodox_price_stability, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ecb_mandate_article_127__orthodox_price_stability, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ecb_mandate_article_127__orthodox_price_stability, 'none', 1).
narrative_ontology:epsilon_provenance(ecb_mandate_article_127__orthodox_price_stability, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ecb_mandate_article_127__orthodox_price_stability_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ecb_mandate_article_127__orthodox_price_stability, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ecb_mandate_article_127__orthodox_price_stability_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are authored from the orthodox reading's operation, not from the Treaty's aspirations. Extractiveness 0.58: the arrangement delivers a genuine public good while distributing its costs asymmetrically; it is not pure extraction, but the adjustment burden and climate exclusion are substantial. Suppression 0.72: suppression here is interpretive closure rather than coercion - Treaty revision requires unanimity, the Governing Council controls what counts as a monetary-policy justification, and independence insulates the doctrine from electoral challenge. Accessibility collapse 0.58: rival frameworks (price-level targeting, nominal-GDP targeting, dual mandates, climate-sensitive collateral) remain alive in journals and partly in the European Parliament but are nearly unavailable operationally. Resistance 0.55: labour, climate organisations, peripheral-state officials and heterodox economists contest the reading, and the ECJ has kept the contest legally open. Theater 0.38: strategy reviews, projections and the communication of a reaction function are partly genuine analysis and partly ritual that presents distributive choices as technical necessity. The measurement grid runs 1999 to 2026 (years since the euro's launch) and every tracked metric is authored at every point on the single shared grid.
 *
 * PERSPECTIVAL GAP:
 *   From the Governing Council's seat the constraint is a technical standard: the target measures price stability and the hierarchy is what independence exists to protect. From net-debtor households and peripheral sovereigns the same constraint appears as an unaccountable allocator setting the real value of their debts. From the creditor seats it appears as the guarantee that nominal contracts will be honoured. The divergence is structural - it follows from power, exit options and role - not from a disagreement about facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Creditor seats (bondholders, creditor households, creditor states) sit near the beneficiary end: the arrangement protects the real value of their claims and gives them structural influence without bearing adjustment costs. Debtor households sit near the full-target end: they owe nominal debt, cannot leave the currency, and bear the real burden of disinflation. Peripheral sovereigns are targets at the institutional level despite formal equality in the Council. Wage earners are intermediate but target-leaning: organized, yet disciplined in bargaining. Climate-exposed populations are the extreme target case - powerless, trapped, unseated - so their costs are wholly externalized. The Governing Council both exercises and is constrained by the mandate, so it sits mid-range, neither pure beneficiary nor pure target.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (inflation credibility) is arguably solved, and the mandate persists partly as a distributional and disciplinary apparatus. If the founding problem were judged dead while the world would clearly rearrange without the anchor, the arrangement would be a zombie: an institution performing a solved problem while capturing rents. I judged the status contested rather than dead because the 2022-24 inflation episode is genuine evidence that the anchoring problem can return. Theater (0.38) is below the range where the arrangement is mostly performance: the coordination function is still operational. But the reading must not be confused with the coordination function itself - the kernel could retain the anchor while redistributing the adjustment burden, which is exactly what the sibling readings propose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of Article 127 TFEU is authoritative: orthodox primacy, expansive secondary objectives, or climate incorporation?',
    'This story instantiates only the orthodox_price_stability reading of kernel ecb_mandate_article_127; the sibling readings are separate constraints. Resolution would require an ECJ ruling on the operational weight of the without-prejudice clause or a Treaty amendment.',
    'If the expansive reading prevails, the victim set shrinks (labour gains a seat), suppression falls, and the constraint moves toward the coordination end; if the climate reading prevails, climate-exposed populations move from victim to beneficiary and the collateral framework becomes a site of contest over carbon-intensive assets.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading contest: one reading of ecb_mandate_article_127; sibling readings change the beneficiary set and suppression structure.').

omega_variable(
    beneficiary_narrowness,
    'Do the benefits of a 2% anchor concentrate in net creditors and savers, or diffuse across everyone who holds money and plans contracts?',
    'Distributional incidence studies of disinflation episodes (household balance-sheet positions by net-worth decile) combined with counterfactual policy paths after inflation shocks.',
    'If the benefit is diffuse, the creditor beneficiary declaration overstates narrowness, creditor directionality moves toward symmetric, and the coordination component grows relative to the distributive one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_narrowness, empirical, 'Whether price stability''s benefits are narrowly captured by creditors or broadly public.').

omega_variable(
    climate_externalization_attribution,
    'Does the orthodox reading externalize climate risk onto vulnerable populations, or does monetary policy simply lack comparative advantage in climate policy, so the externalization claim misattributes the harm?',
    'Comparative analysis of collateral and asset-purchase frameworks (market neutrality versus climate-sensitive tilts) and evidence on whether central-bank purchases affect carbon-intensive issuers'' cost of capital.',
    'If externalization is attributed, climate-exposed populations remain victims; if not, they are bystanders and the victim set is narrower. The sibling climate_incorporation reading turns on exactly this question.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(climate_externalization_attribution, empirical, 'Whether the mandate hierarchy, rather than climate policy''s location elsewhere, leaves climate risk unaddressed.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of mandate expansion structural (Treaty unanimity, independence statutes, standing rules) or internalized (a technocratic epistemic culture that makes expansion seem unsound to the central bankers themselves)?',
    'Post-exit trajectory of the doctrine: if expansion re-emerges when political pressure is removed or personnel change, suppression is structural; if it persists after legal and institutional barriers relax, it is internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests because interpreters carry the constraint with them; if structural, political intervention could reopen the mandate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, conceptual, 'Structural versus internalized suppression of mandate expansion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ecb_mandate_article_127__orthodox_price_stability, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ecb__tr_t0, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ecb__tr_t6, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 6, 0.25).
narrative_ontology:measurement(ecb__tr_t12, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 12, 0.29).
narrative_ontology:measurement(ecb__tr_t18, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 18, 0.32).
narrative_ontology:measurement(ecb__tr_t24, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 24, 0.36).
narrative_ontology:measurement(ecb__tr_t27, ecb_mandate_article_127__orthodox_price_stability, theater_ratio, 27, 0.38).

% Extraction over time
narrative_ontology:measurement(ecb__be_t0, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(ecb__be_t6, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(ecb__be_t12, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(ecb__be_t18, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(ecb__be_t24, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(ecb__be_t27, ecb_mandate_article_127__orthodox_price_stability, base_extractiveness, 27, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(ecb__su_t0, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(ecb__su_t6, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 6, 0.65).
narrative_ontology:measurement(ecb__su_t12, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(ecb__su_t18, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 18, 0.73).
narrative_ontology:measurement(ecb__su_t24, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 24, 0.71).
narrative_ontology:measurement(ecb__su_t27, ecb_mandate_article_127__orthodox_price_stability, suppression_requirement, 27, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ecb_mandate_article_127__orthodox_price_stability, information_standard).
narrative_ontology:affects_constraint(ecb_mandate_article_127__orthodox_price_stability, ecb_mandate_article_127__expansive_secondary_objectives).
narrative_ontology:affects_constraint(ecb_mandate_article_127__orthodox_price_stability, ecb_mandate_article_127__climate_incorporation).

% DUAL FORMULATION NOTE:
% Constraint family from one kernel (Article 127 TFEU). The orthodox reading is the upstream, institutionally entrenched member; the expansive and climate readings are downstream challenges that cite the same text and the same 2021 strategy review. Orthodoxy influences their operating environment by fixing what counts as a legitimate monetary-policy justification; it does not logically foreclose them, since the ECJ has left the clause's operational weight open.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
