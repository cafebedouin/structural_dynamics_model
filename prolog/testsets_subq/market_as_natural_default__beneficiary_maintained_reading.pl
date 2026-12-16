% ============================================================================
% CONSTRAINT STORY: market_as_natural_default__beneficiary_maintained_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_as_natural_default__beneficiary_maintained_reading, []).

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
 *   constraint_id: market_as_natural_default__beneficiary_maintained_reading
 *   human_readable: Market-as-Natural-Default: Beneficiary-Maintained Naturalization
 *   domain: political_economy/ideology_studies/economic_history
 *
 * SUMMARY:
 *   This story is the beneficiary-maintained reading of the
 *   market_as_natural_default kernel. The constraint is not the market's
 *   allocation machinery itself but the standing arrangement that presents
 *   one institutional settlement as the default against which every
 *   alternative must argue. On this reading the default is actively produced
 *   and defended after the fact by the parties who benefit from it: finance
 *   and corporate incumbents fund the advocacy apparatus, place personnel in
 *   the institutions that speak about the market, and treat the current
 *   arrangement as the baseline. Alternatives are suppressed rather than
 *   forgotten: they remain available in the literature and in memory but are
 *   kept off the agenda. The arrangement does genuine coordination work
 *   (exchange among strangers requires stable expectations), which is why it
 *   is claimed as a hybrid rather than as pure extraction: the coordination
 *   is real and the burden-of-proof transfer through the same structure is
 *   also real.
 *
 * KEY AGENTS:
 *   - financial_incumbents: primary beneficiary (institutional/arbitrage) - holds the concentrated gains of the naturalized default
 *   - corporate_incumbents: beneficiary (institutional/mobile) - secondary recipient of the burden-of-proof shift
 *   - market_naturalization_advocacy_network: agenda setter (organized/mobile) - produces the public defense and places personnel
 *   - economic_policy_establishment: agenda setter (institutional/constrained) - administers and communicates the default
 *   - wage_earners_without_capital_income: primary target (powerless/constrained) - bears adjustment costs
 *   - displaced_workers: target (powerless/trapped) - bears concentrated losses
 *   - organized_labor: excluded (organized/constrained) - admitted on distribution, not on foundations
 *   - heterodox_economists: excluded (moderate/constrained) - marginalized within the discipline
 *   - economic_historians_comparativists: analytical observer (moderate/analytical) - documents the construction of market orders
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_as_natural_default__beneficiary_maintained_reading, 0.46).
domain_priors:suppression_score(market_as_natural_default__beneficiary_maintained_reading, 0.58).
domain_priors:theater_ratio(market_as_natural_default__beneficiary_maintained_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_as_natural_default__beneficiary_maintained_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_as_natural_default__beneficiary_maintained_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(market_as_natural_default__beneficiary_maintained_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_as_natural_default__beneficiary_maintained_reading, tangled_rope).
narrative_ontology:human_readable(market_as_natural_default__beneficiary_maintained_reading, "Market-as-Natural-Default: Beneficiary-Maintained Naturalization").
narrative_ontology:topic_domain(market_as_natural_default__beneficiary_maintained_reading, "political_economy/ideology_studies/economic_history").

domain_priors:requires_active_enforcement(market_as_natural_default__beneficiary_maintained_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_as_natural_default__beneficiary_maintained_reading, '66fab5c5-ee14-4719-bb40-346d0ed1b72f').
narrative_ontology:cs_kernel_codification('66fab5c5-ee14-4719-bb40-346d0ed1b72f', distributed).
narrative_ontology:cs_authority_grounding('66fab5c5-ee14-4719-bb40-346d0ed1b72f', extraction).
narrative_ontology:cs_interpretation_layer_present('66fab5c5-ee14-4719-bb40-346d0ed1b72f').
narrative_ontology:cs_reading_relation('66fab5c5-ee14-4719-bb40-346d0ed1b72f', market_as_natural_default__lapsed_alternative_reading, coexists_with).
narrative_ontology:cs_reading_relation('66fab5c5-ee14-4719-bb40-346d0ed1b72f', market_as_natural_default__hybrid_amnesia_reading, influences).
narrative_ontology:cs_axiom('66fab5c5-ee14-4719-bb40-346d0ed1b72f', foundational, naturalization_requires_active_defense).
narrative_ontology:cs_axiom_status(naturalization_requires_active_defense, holdable).
narrative_ontology:cs_axiom_grounding('66fab5c5-ee14-4719-bb40-346d0ed1b72f', naturalization_requires_active_defense, empirically_contingent).
narrative_ontology:cs_axiom('66fab5c5-ee14-4719-bb40-346d0ed1b72f', foundational, beneficiary_interest_disqualifies_default_claim).
narrative_ontology:cs_axiom_status(beneficiary_interest_disqualifies_default_claim, holdable).
narrative_ontology:cs_axiom_grounding('66fab5c5-ee14-4719-bb40-346d0ed1b72f', beneficiary_interest_disqualifies_default_claim, deontological).
narrative_ontology:cs_reference_frame('66fab5c5-ee14-4719-bb40-346d0ed1b72f', politically_embedded_market_order).
narrative_ontology:cs_drift_state('66fab5c5-ee14-4719-bb40-346d0ed1b72f', contemporary_financialized_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('66fab5c5-ee14-4719-bb40-346d0ed1b72f', '').
narrative_ontology:cs_kernel_id(market_as_natural_default__beneficiary_maintained_reading, market_as_natural_default).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_as_natural_default__beneficiary_maintained_reading, financial_incumbents).
narrative_ontology:constraint_beneficiary(market_as_natural_default__beneficiary_maintained_reading, corporate_incumbents).
narrative_ontology:constraint_victim(market_as_natural_default__beneficiary_maintained_reading, wage_earners_without_capital_income).
narrative_ontology:constraint_victim(market_as_natural_default__beneficiary_maintained_reading, displaced_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the largest positions in existing credit, equity, and payment arrangements. They fund advocacy organizations, endow economics departments and policy shops, and sit on the boards of the institutions that speak about 'the market'. The default status of the order keeps their positions from being re-examined as one arrangement among several, and they can move capital across jurisdictions faster than any rule can follow.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, financial_incumbents, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(market_as_natural_default__beneficiary_maintained_reading, financial_incumbents, agenda_setter).

% Operate large firms whose market position is treated as the outcome of competition rather than as a settlement that policy could reorganize. They participate in the same advocacy networks, gain from the burden of proof that naturalization places on reformers, and can relocate production or legal domicile when a jurisdiction becomes less hospitable.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, corporate_incumbents, beneficiary,
    institutional, generational, mobile, global).

% Think tanks, business associations, endowed chairs, and op-ed networks that produce the public case for the market order as the default. They are funded by the incumbent firms and financial institutions, place personnel into ministries and central banks, and shift the vocabulary in which policy is discussed from 'who decides' to 'what the market requires'.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, market_naturalization_advocacy_network, agenda_setter,
    organized, generational, mobile, national).

% Treasuries, central banks, and international financial institutions that administer the existing order and communicate about it in naturalized terms ('structural reform', 'market confidence'). Their credibility is tied to the order they administer, personnel move between them and the incumbent firms, and de-naturalizing the order would raise the cost of their own decisions.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, economic_policy_establishment, agenda_setter,
    institutional, generational, constrained, national).

% Sell labor in the order that naturalization presents as given. They bear the adjustment costs when policy changes are justified as market requirements, and they encounter alternatives (shorter hours, different ownership forms, public provision) only as marginal proposals. Moving jurisdiction or opting out is costly and rarely available.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, wage_earners_without_capital_income, payer,
    powerless, biographical, constrained, national).

% Bear the concentrated losses of trade, technology, and austerity adjustments described as impersonal market forces. Retraining and relocation schemes are on offer; the question of whether the adjustment itself is a political choice is not. Their communities carry the costs while the gains are booked elsewhere.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, displaced_workers, payer,
    powerless, biographical, trapped, regional).

% Is consulted about distribution (wages, benefits, working conditions) but not about the foundational question of whether the market order is the default. Its proposals for different ownership or provision forms are treated as outside the discussable range. It would object to the naturalization if the agenda admitted the question.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, organized_labor, excluded,
    organized, biographical, constrained, national).

% Model alternative institutional forms and contest the naturalness of the default from within the discipline. They are marginalized in hiring, funding, and central-bank consultation; their work is available but not admitted to the venues where the default is asserted.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, heterodox_economists, excluded,
    moderate, biographical, constrained, national).

% Document the political construction of market orders across cases and periods (embedded liberalism, structural adjustment, post-socialist transitions). They can compare arrangements and identify when natural claims were made and by whom, but they neither administer the order nor bear its costs directly.
narrative_ontology:constraint_stakeholder(market_as_natural_default__beneficiary_maintained_reading, economic_historians_comparativists, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_as_natural_default__beneficiary_maintained_reading, financial_incumbents).
narrative_ontology:fixing_cost_class(market_as_natural_default__beneficiary_maintained_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, stable background expectation about how resources will be allocated and claims adjudicated, so that exchange, contract, and investment can proceed among strangers without renegotiating the institutional foundations at every step. Treating one arrangement as the default reduces decision complexity and coordinates expectations about continuity.
% TRANSFER_FUNCTION: Moves legitimacy, agenda access, and the burden of proof toward incumbent capital holders: the naturalized default makes existing claimants the baseline and reformers the exception, so returns from the current allocation (rents, market position, credit access) accrue to incumbents while adjustment costs and the cost of suppressed alternatives fall on wage earners and displaced workers.
% ABSENT_VOICES: Wage earners and displaced workers who bear the adjustment costs are not in the venues where the default is asserted (central-bank communication, business associations, editorial pages), and economists who model alternative institutional forms are marginalized within the discipline. Organized labor is present on distribution but absent on the foundational question.
% DISAPPEARANCE_RATIONALE: If the naturalization vanished overnight, the range of discussable arrangements would open immediately: ownership forms, public provision, and different allocation rules would become live policy options rather than marginal proposals, and incumbents would lose the burden-of-proof advantage the default confers. Exchange coordination would still be needed, but it would have to be argued for rather than assumed.
% FOUNDING_PROBLEM: How to sustain impersonal exchange and long-horizon investment among strangers without continuous political renegotiation of the rules of allocation.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians and comparative political economists attest from outside the beneficiary set that the coordination problem is real but that market orders were politically constructed and repeatedly re-settled; organized labor attests that the distributional settlement is contested. Incumbents attest that the problem remains live and requires the current order. No independent source attests that naturalization is necessary to solve it.
narrative_ontology:disappearance_verdict(market_as_natural_default__beneficiary_maintained_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_as_natural_default__beneficiary_maintained_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_as_natural_default__beneficiary_maintained_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_as_natural_default__beneficiary_maintained_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_as_natural_default__beneficiary_maintained_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_as_natural_default__beneficiary_maintained_reading_tests).
:- end_tests(market_as_natural_default__beneficiary_maintained_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.46) sits in the band expected for this reading: the arrangement coordinates, but a substantial share of what it moves is legitimacy toward incumbents rather than service to participants. Suppression (0.58) is authored above extractiveness because the mechanism is agenda closure rather than direct transfer: persistence depends on keeping the foundational question off the table, not on coercing dissenters. Theater (0.42) is moderate: much of the public defense is ritual assertion ('the market has decided') that does no coordinating work, while the functional part is institutional placement (personnel, funding, chairs). Accessibility collapse (0.52) is middling: alternatives remain thinkable and documented, but pursuing them is expensive. Resistance (0.40) is real yet mostly outside the venues that matter. All three tracked metrics are authored on one shared time grid (0, 8, 16, 24, 32, 40): extractiveness and suppression harden across the interval, theater rises as the defense becomes more ritualized, with a slight extractiveness dip at the crisis point (t=32) followed by recovery.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. Incumbent seats (institutional power, arbitrage or mobile exit) experience the arrangement as the economy itself: coordination that works, maintained at their cost. Payer seats (powerless, constrained or trapped) experience the same arrangement as a closed agenda: costs arrive as impersonal adjustment while the question of alternatives is pre-empted. The policy establishment is dual-positioned: it administers the order, derives credibility from it, and its personnel circulate between it and the incumbents, so even sympathetic individuals face seat-level incentives to maintain the default. Excluded seats (organized labor, heterodox economists) are neither coordinated nor directly coerced: they are kept out of the room. The engine computes each seat's classification from role, power, exit, and scope; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are financial and corporate incumbents: they collect the burden-of-proof advantage and hold exits (arbitrage, mobile) that make the constraint cheap for them to carry, placing them near the beneficiary end. Declared victims are wage earners and displaced workers: they bear adjustment costs with constrained or trapped exits, placing them near the target end. No directionality override is declared: the beneficiary/victim declarations plus exit modulation already differentiate the seats, and an override keyed to a power atom would apply bluntly to every institutional seat at once, including the policy establishment, which the structural data already handles as neither beneficiary nor victim.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (stable expectations for impersonal exchange) is live, but the naturalization is only one solution to it. The reading's claim is that the arrangement persists because beneficiaries maintain it, not because this particular solution remains necessary. R5 status is authored contested rather than dead: the coordination problem is real, and what is disputed is whether the default is required to solve it. The mismatch consumer reads status against disappearance_verdict (world_rearranges); a dead status would flag capture, but the honest answer is that the founding problem is live while the specific arrangement is contested. The capture hypothesis is carried by the corroboration field and the omegas, not asserted as a verdict. If the coordination function proves separable from the burden-of-proof transfer, the constraint moves toward pure extraction; if inseparable, toward genuine coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel market_as_natural_default (reading: beneficiary_maintained_reading). Is the naturalization actively maintained by beneficiaries, or does market dominance instead result from historical forgetting (lapsed_alternative_reading), or from an initial lapse that enabled later capture (hybrid_amnesia_reading)?',
    'Evidence on funding, personnel flows, and institutional investment in naturalization advocacy; comparative cases in which alternatives were demonstrably forgotten versus actively suppressed; longitudinal histories of specific policy reversals.',
    'Under the lapsed reading the constraint would be closer to atrophied inertia with a small active-defense component; under the hybrid it would be a two-stage history in which this reading''s active defense is the second stage. This reading attributes the maintenance to beneficiaries, which raises authored extractiveness and requires_active_enforcement relative to the lapsed account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Which mechanism maintains the market default: active defense, forgetting, or lapse-then-capture.').

omega_variable(
    coordination_extraction_separability,
    'Is the shared expectation of a stable market order separable from the burden-of-proof transfer that benefits incumbents, or does the coordination require the naturalization?',
    'Comparative cases of de-naturalized market economies (post-war embedded liberalism, Nordic mixed provision, post-socialist transitions) in which exchange continued while the default was openly contested.',
    'If separable, the extraction is overhead on a real coordination function and the constraint sits closer to pure extraction; if inseparable, part of the measured extractiveness is the price of coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether exchange coordination requires treating the current order as the default.').

omega_variable(
    gain_receipt_concentration,
    'Do the gains of naturalization concentrate in finance, in corporate incumbents, or diffuse across capital holders generally?',
    'Distributional analysis of regulatory outcomes, tax treatment, and bailout incidence across sectors; disclosure of advocacy funding by sector.',
    'Concentration would support naming a single capturing seat; diffusion would support a diffuse receipt and a reading in which no party captures enough to maintain the arrangement deliberately.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_receipt_concentration, empirical, 'Where the gains from the naturalized default actually land.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_as_natural_default__beneficiary_maintained_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t0, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(mark_tr_t8, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 8, 0.24).
narrative_ontology:measurement(mark_tr_t16, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 16, 0.3).
narrative_ontology:measurement(mark_tr_t24, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(mark_tr_t32, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 32, 0.4).
narrative_ontology:measurement(mark_tr_t40, market_as_natural_default__beneficiary_maintained_reading, theater_ratio, 40, 0.42).

% Extraction over time
narrative_ontology:measurement(mark_be_t0, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(mark_be_t8, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 8, 0.37).
narrative_ontology:measurement(mark_be_t16, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(mark_be_t24, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 24, 0.46).
narrative_ontology:measurement(mark_be_t32, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 32, 0.47).
narrative_ontology:measurement(mark_be_t40, market_as_natural_default__beneficiary_maintained_reading, base_extractiveness, 40, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(mark_su_t0, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(mark_su_t8, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 8, 0.44).
narrative_ontology:measurement(mark_su_t16, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 16, 0.51).
narrative_ontology:measurement(mark_su_t24, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 24, 0.56).
narrative_ontology:measurement(mark_su_t32, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 32, 0.57).
narrative_ontology:measurement(mark_su_t40, market_as_natural_default__beneficiary_maintained_reading, suppression_requirement, 40, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_as_natural_default__beneficiary_maintained_reading, resource_allocation).
narrative_ontology:affects_constraint(market_as_natural_default__beneficiary_maintained_reading, market_as_natural_default__lapsed_alternative_reading).
narrative_ontology:affects_constraint(market_as_natural_default__beneficiary_maintained_reading, market_as_natural_default__hybrid_amnesia_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel market_as_natural_default: three readings of one commitment (active beneficiary maintenance, lapsed alternatives, hybrid amnesia-then-capture). Each reading is written as its own epsilon-invariant story; this one locates the mechanism in active defense, the lapsed reading in forgetting, and the hybrid in a two-stage sequence. They share the kernel but not the epsilon: this reading authors moderate extractiveness with active enforcement, the lapsed reading would author lower enforcement and higher inertia, the hybrid would author a lower early epsilon rising into capture.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
