% ============================================================================
% CONSTRAINT STORY: fair_use_statutory_exception__transformative_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fair_use_statutory_exception__transformative_right_reading, []).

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
 *   constraint_id: fair_use_statutory_exception__transformative_right_reading
 *   human_readable: Fair Use as Transformative-Reuse Exception
 *   domain: intellectual property law / legal interpretation / information economics
 *
 * SUMMARY:
 *   Fair use is the statutory exception that permits reuse of copyrighted
 *   expression without a license when the use serves a purpose the market
 *   does not supply: criticism, parody, scholarship, search indexing,
 *   preservation, teaching. This story instantiates the transformative-right
 *   reading of that exception: the doctrine exists to enable transformative
 *   reuse and cultural production, courts must facilitate innovation,
 *   transformativeness disciplines all four factors, potential licensing
 *   revenue is not dispositive of market harm, and the burden of
 *   justification is shared between user and owner rather than resting
 *   entirely on the defendant. Structurally the arrangement is neither pure
 *   permission nor pure taking. It clears a real holdout problem across
 *   millions of uses no licensing market could price, and through the same
 *   machinery it transfers licensing value from owners to users and
 *   concentrates litigation risk on whoever can least afford it. Enforcement
 *   is judicial and case-by-case; the measurement grid runs from the era in
 *   which transformativeness became the organizing inquiry to the
 *   contemporary narrowing.
 *
 * KEY AGENTS:
 *   - federal_courts: agenda setter (institutional/analytical) - adjudicate the statutory factors and define transformativeness
 *   - congressional_copyright_committees: agenda setter (institutional/constrained) - wrote the exception, boxed in on reform
 *   - transformative_follow_on_creators: beneficiary (moderate/constrained) - receive permission the market would not sell
 *   - established_copyright_holders: payer (powerful/constrained) - bear forgone licensing, litigate to shape the boundary
 *   - individual_authors_photographers: payer (powerless/trapped) - bear the same cost without litigation capacity
 *   - licensing_collectives_stock_agencies: payer (organized/constrained) - lose the dispositive-market argument
 *   - technology_platforms: beneficiary (institutional/arbitrage) - convert broad reuse into commercial value at scale
 *   - libraries_and_archives: beneficiary (organized/constrained) - need clarity more than latitude, under-use out of risk aversion
 *   - chilled_non_litigating_users: excluded (powerless/trapped) - self-censor and never appear in reported cases
 *   - copyright_scholars_economists: observer (analytical/analytical) - supply the outside evidence on production effects
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fair_use_statutory_exception__transformative_right_reading, 0.45).
domain_priors:suppression_score(fair_use_statutory_exception__transformative_right_reading, 0.4).
domain_priors:theater_ratio(fair_use_statutory_exception__transformative_right_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__transformative_right_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(fair_use_statutory_exception__transformative_right_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fair_use_statutory_exception__transformative_right_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(fair_use_statutory_exception__transformative_right_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fair_use_statutory_exception__transformative_right_reading, tangled_rope).
narrative_ontology:human_readable(fair_use_statutory_exception__transformative_right_reading, "Fair Use as Transformative-Reuse Exception").
narrative_ontology:topic_domain(fair_use_statutory_exception__transformative_right_reading, "intellectual property law / legal interpretation / information economics").

domain_priors:requires_active_enforcement(fair_use_statutory_exception__transformative_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fair_use_statutory_exception__transformative_right_reading, '3254dbe3-b747-41df-ac74-8321300190db').
narrative_ontology:cs_kernel_codification('3254dbe3-b747-41df-ac74-8321300190db', fixed_text).
narrative_ontology:cs_authority_grounding('3254dbe3-b747-41df-ac74-8321300190db', practice).
narrative_ontology:cs_interpretation_layer_present('3254dbe3-b747-41df-ac74-8321300190db').
narrative_ontology:cs_reading_relation('3254dbe3-b747-41df-ac74-8321300190db', fair_use_statutory_exception__narrow_defense_reading, influences).
narrative_ontology:cs_reading_relation('3254dbe3-b747-41df-ac74-8321300190db', fair_use_statutory_exception__market_licensing_reading, forecloses).
narrative_ontology:cs_axiom('3254dbe3-b747-41df-ac74-8321300190db', foundational, transformativeness_is_the_touchstone).
narrative_ontology:cs_axiom_status(transformativeness_is_the_touchstone, holdable).
narrative_ontology:cs_axiom_grounding('3254dbe3-b747-41df-ac74-8321300190db', transformativeness_is_the_touchstone, instrumental).
narrative_ontology:cs_axiom('3254dbe3-b747-41df-ac74-8321300190db', foundational, potential_license_revenue_is_not_presumptive_market_harm).
narrative_ontology:cs_axiom_status(potential_license_revenue_is_not_presumptive_market_harm, holdable).
narrative_ontology:cs_axiom_grounding('3254dbe3-b747-41df-ac74-8321300190db', potential_license_revenue_is_not_presumptive_market_harm, empirically_contingent).
narrative_ontology:cs_axiom('3254dbe3-b747-41df-ac74-8321300190db', secondary, burden_of_justification_is_shared_between_user_and_rightsholder).
narrative_ontology:cs_axiom_status(burden_of_justification_is_shared_between_user_and_rightsholder, holdable).
narrative_ontology:cs_axiom_grounding('3254dbe3-b747-41df-ac74-8321300190db', burden_of_justification_is_shared_between_user_and_rightsholder, conventional).
narrative_ontology:cs_reference_frame('3254dbe3-b747-41df-ac74-8321300190db', transformative_use_facilitation_framework).
narrative_ontology:cs_drift_state('3254dbe3-b747-41df-ac74-8321300190db', post_narrowing_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3254dbe3-b747-41df-ac74-8321300190db', '').
narrative_ontology:cs_kernel_id(fair_use_statutory_exception__transformative_right_reading, fair_use_statutory_exception).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__transformative_right_reading, transformative_follow_on_creators).
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__transformative_right_reading, technology_platforms).
narrative_ontology:constraint_beneficiary(fair_use_statutory_exception__transformative_right_reading, libraries_and_archives).
narrative_ontology:constraint_victim(fair_use_statutory_exception__transformative_right_reading, established_copyright_holders).
narrative_ontology:constraint_victim(fair_use_statutory_exception__transformative_right_reading, individual_authors_photographers).
narrative_ontology:constraint_victim(fair_use_statutory_exception__transformative_right_reading, licensing_collectives_stock_agencies).
narrative_ontology:constraint_vindicates(fair_use_statutory_exception__transformative_right_reading, transformativeness_touchstone_doctrine).
narrative_ontology:constraint_vindicates(fair_use_statutory_exception__transformative_right_reading, first_amendment_breathing_space).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicate every fair use claim under the four non-exclusive statutory factors. They set the operative meaning of transformative and decide how much weight a potential license carries in the market-harm inquiry. They cannot exit the doctrine: each opinion becomes the material the next court works from. Their case-by-case method is the enforcement machinery itself, and it is what makes the standard simultaneously adaptable and unpredictable.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% Wrote the statutory exception and can amend it, but are boxed in by treaty obligations, entrenched industry lobbying, and the difficulty of codifying a standard courts already administer. They hold oversight hearings and introduce reform bills that rarely move. Their inaction delegates the operative definition of the exception to the judiciary.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, congressional_copyright_committees, agenda_setter,
    institutional, generational, constrained, national).

% Parodists, documentarians, critics, collage artists, scholars, and fan-work makers who reuse existing expression in ways the market does not supply. The exception gives them permission they could not buy: many of the uses are ones no owner would license at any price, or would license only to a rival. They benefit from the standard's breadth but bear its uncertainty, because asserting it means facing an owner with statutory damages at stake and legal fees they usually cannot cover.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, transformative_follow_on_creators, beneficiary,
    moderate, biographical, constrained, national).

% Studios, labels, and major publishers whose exclusive rights end where the exception begins. They forgo licensing revenue for uses a court calls transformative, and they litigate to shape the boundary. They can afford the fight, which is why they shape doctrine while individual owners do not; but they cannot opt out of the standard, and their own news, criticism, and documentary production depends on it defensively.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, established_copyright_holders, payer,
    powerful, generational, constrained, global).

% Working photographers, illustrators, and songwriters whose licensing income is the same revenue the exception displaces. They rarely litigate: registration formalities, discovery costs, and fee-shifting risk make even an obviously substitutive use impossible to challenge. Their works are the raw material of the disputes, but their voices reach courts mainly through collectives and trade associations.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, individual_authors_photographers, payer,
    powerless, biographical, trapped, national).

% Collecting societies and stock agencies that price and administer reuse. A reading that refuses to treat a potential license as market harm removes their strongest argument that a use should have been paid for, and each ruling creates a free alternative to the license they offer. They adapt by inventing new license categories, which also feeds evidence back into the market-harm inquiry.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, licensing_collectives_stock_agencies, payer,
    organized, biographical, constrained, national).

% Search engines, hosting services, and model developers whose products depend on reusing third-party expression at scale. They gain most from a broad transformative standard and can absorb litigation costs that would bankrupt an individual creator; they can also shift operations across jurisdictions and structure products around whichever legal theory is cheapest. Their litigation produces the precedent smaller participants then rely on.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, technology_platforms, beneficiary,
    institutional, generational, arbitrage, global).

% Preservation, digitization, accessibility, and teaching uses that have no market substitute. They are risk-averse by necessity: statutory damages could exceed an entire budget, so they under-use the exception even where it is strongest. They support a broad reading but need clarity more than latitude.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, libraries_and_archives, beneficiary,
    organized, generational, constrained, national).

% Teachers, remixers, and small publishers who abandon or self-censor uses they believe lawful, because the cost of being wrong is ruinous. They never appear in the reported cases that define the standard, so the doctrine is built from the disputes of the well-resourced. Their objection exists but is not in the room.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, chilled_non_litigating_users, excluded,
    powerless, biographical, trapped, national).

% Study the doctrine's effects on follow-on production and licensing markets without collecting from it or paying into it. Their empirical work is cited by both users and owners, and it is the main outside source for whether the exception actually produces the cultural production it justifies itself by.
narrative_ontology:constraint_stakeholder(fair_use_statutory_exception__transformative_right_reading, copyright_scholars_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fair_use_statutory_exception__transformative_right_reading, technology_platforms).
narrative_ontology:fixing_cost_class(fair_use_statutory_exception__transformative_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It settles in one forum who may reuse existing expression without negotiating: it sets the price of a class of uses at zero where no licensing market could clear them (criticism, parody, search, preservation, teaching), avoiding holdout and transaction-cost failure across millions of uses too small or too illiquid to license.
% TRANSFER_FUNCTION: It moves permission from owners to users, and with it the value of unlicensed reuse: licensing revenue forgone by owners arrives as saved cost to follow-on creators and, above all, to platforms that reuse at scale. It also moves risk: the cost of predicting how a court will weigh transformativeness lands on whoever asserts the use.
% ABSENT_VOICES: Individual owners who cannot fund a case and users who never litigate because they cannot risk being sued are both absent from the reported decisions that define the standard; the doctrine is built from disputes between the well-resourced. Their objections reach the record only indirectly, through collectives and scholarship.
% DISAPPEARANCE_RATIONALE: Without the exception every reuse would need a license or fall inside the exclusive rights: search indexing, quotation in reviews, parody, documentary borrowing, preservation digitization, and training would all become licensable or enjoinable. Licensing markets would expand sharply, many uses would simply stop, and a free-expression problem would surface immediately. The arrangement is doing real structural work, not describing a natural fact.
% FOUNDING_PROBLEM: Copyright grants a monopoly over expression. That monopoly creates a holdout problem for follow-on uses the market cannot price, and threatens criticism, parody, education, and preservation, so the exception was built to reconcile the incentive to create with the public interest in reuse.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated outside the beneficiary set by owners themselves, who rely on the exception for news, criticism, and documentary; by the legislature's codification and by comparable fair-dealing doctrines in other jurisdictions; and by libraries and archives, which are non-commercial users. Whether the problem's scope justifies the current breadth is contested; whether it exists is not.
narrative_ontology:disappearance_verdict(fair_use_statutory_exception__transformative_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(fair_use_statutory_exception__transformative_right_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fair_use_statutory_exception__transformative_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fair_use_statutory_exception__transformative_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fair_use_statutory_exception__transformative_right_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fair_use_statutory_exception__transformative_right_reading_tests).
:- end_tests(fair_use_statutory_exception__transformative_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.45) is moderate rather than high because the exception's dominant operation is permissive: it removes a veto rather than imposing one. What it does cost is real but indirect - licensing revenue forgone by owners, and litigation risk plus proof costs borne by whoever asserts the use. Suppression (0.40) comes from the background enforcement the exception operates inside: statutory damages, fee-shifting risk, and the cost of proof make the exception unusable for most of the people it protects. The theater ratio (0.42) is elevated because the four-factor test is partly ritual: courts typically decide on transformativeness and then rationalize the remaining factors, and the contemporary narrowing has folded market harm back into the first-factor inquiry, making the analysis circular in a way the factors' recitation disguises. Accessibility collapse (0.30) is low: fair use sits alongside live alternatives (licensing, public domain, other exceptions) and forecloses none of them. Resistance (0.58) is substantial: owners litigate and lobby against the standard's breadth, users litigate against its narrowness. All three temporal series share one six-point grid so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the platform seat the constraint reads as coordination: a standard that clears transaction costs and lets products exist, with litigation as a manageable cost of business. From the individual owner seat the same standard reads as uncompensated taking: a use that would have been licensed goes unpaid and the remedy is theoretical because a case cannot be funded. From the follow-on creator seat it is a subsidy that arrives only with risk. From the excluded user seat it is not usable at all. The authored claim is the hybrid of these seats, not the view from any one; the engine should compute seat divergence rather than unanimity.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries map to the low-d end: technology platforms (institutional, arbitrage exit) sit nearest full beneficiary because they convert the exception into commercial value and can relocate or restructure; libraries and archives (organized, constrained) sit low but not at the floor because they are risk-averse users rather than capturers; follow-on creators (moderate, constrained) are beneficiaries with real cost exposure. Declared victims map to the high-d end: individual authors and photographers (powerless, trapped) are the most exposed because the cost of proof binds hardest; licensing collectives (organized, constrained) bear the loss of the market-harm argument; established owners (powerful, constrained) bear the largest absolute revenue loss but the least relative harm, since they can litigate and also use the exception defensively. The courts (institutional, analytical exit) sit near the midpoint as administrators who bear neither the license loss nor the litigation risk. No overrides are authored: the beneficiary and victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   Read as pure coordination, the doctrine would look like a solved holdout problem and the concentrated costs on individual owners and on non-litigating users would vanish from the model. Read as pure taking, it would look like expropriation dressed as a public good, ignoring that most participants are net beneficiaries and that no licensing market could clear the uses it enables. The hybrid classification keeps both halves: the coordination is genuine and the cost is asymmetric through the same machinery. The genealogy interview is consistent - the founding problem is live and the disappearance verdict is world_rearranges - so no capture or zombie flag is warranted from the R5 mismatch check.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    factor_location_of_market_harm,
    'Is potential licensing revenue analyzed inside the transformativeness inquiry of the first factor, or kept as an independent fourth-factor market-harm question?',
    'Doctrinal analysis of how opinions structure the factors: whether transformativeness is treated as absorbing market harm (circular) or the two inquiries are kept separate with distinct evidence.',
    'If market harm is absorbed into factor one, this reading converges toward the market-licensing sibling on substitutive uses; if kept independent, transformativeness remains the touchstone while licensing evidence regains weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(factor_location_of_market_harm, conceptual, 'Where the market-harm inquiry is located determines how protective transformative uses remain.').

omega_variable(
    empirical_effect_on_follow_on_production,
    'Does a broad transformative standard actually increase follow-on cultural production, or does it mainly subsidize large-scale commercial reuse?',
    'Econometric comparison of derivative-work output and licensing revenue across jurisdictions with narrower and broader exceptions, plus natural experiments after doctrinal shifts.',
    'If the production effect is small and concentrated in platforms, the coordination justification is weaker than claimed and the extraction component dominates; if substantial and diffuse, the coordination reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(empirical_effect_on_follow_on_production, empirical, 'Whether the innovation-facilitation justification matches measured effects.').

omega_variable(
    market_harm_counterfactual,
    'For a given transformative use, what would the owner actually have earned absent the exception: a license fee, or nothing?',
    'Transaction evidence from licensing markets for the specific use type, including refusals, price data, and evidence of market creation after the use appears.',
    'Where the counterfactual is zero the cost to owners is nominal and the constraint is near-pure coordination; where the counterfactual is a real license the cost is genuine and the hybrid reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(market_harm_counterfactual, empirical, 'The counterfactual license value determines whether the cost to owners is real or notional.').

omega_variable(
    shared_burden_allocation,
    'Should the burden of proving market harm shift to the owner once a use is shown to be transformative?',
    'Comparative analysis of burden rules'' effects on claim rates, settlements, and abandonment; normative assessment of error costs.',
    'If the burden stays on users, practical cost rises for the powerless regardless of the substantive standard, since the cost of proof is the binding constraint; if shared, the exception becomes usable by those who cannot fund litigation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(shared_burden_allocation, preference, 'Allocation of the burden of proof determines who bears the cost of uncertainty.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fair_use_statutory_exception__transformative_right_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fair_tr_t0, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(fair_tr_t6, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(fair_tr_t12, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(fair_tr_t18, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(fair_tr_t24, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(fair_tr_t30, fair_use_statutory_exception__transformative_right_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(fair_be_t0, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 0, 0.31).
narrative_ontology:measurement(fair_be_t6, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(fair_be_t12, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(fair_be_t18, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 18, 0.4).
narrative_ontology:measurement(fair_be_t24, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(fair_be_t30, fair_use_statutory_exception__transformative_right_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(fair_su_t0, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(fair_su_t6, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 6, 0.29).
narrative_ontology:measurement(fair_su_t12, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 12, 0.32).
narrative_ontology:measurement(fair_su_t18, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 18, 0.35).
narrative_ontology:measurement(fair_su_t24, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 24, 0.38).
narrative_ontology:measurement(fair_su_t30, fair_use_statutory_exception__transformative_right_reading, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fair_use_statutory_exception__transformative_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fair_use_statutory_exception__transformative_right_reading, fair_use_statutory_exception__narrow_defense_reading).
narrative_ontology:affects_constraint(fair_use_statutory_exception__transformative_right_reading, fair_use_statutory_exception__market_licensing_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the fair_use_statutory_exception constraint family. All members instantiate the same statutory kernel under different readings; extractiveness differs across the family because each reading assesses the same uses against a different market-harm referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
