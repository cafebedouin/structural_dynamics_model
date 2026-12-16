% ============================================================================
% CONSTRAINT STORY: market_as_natural_default__hybrid_amnesia_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_as_natural_default__hybrid_amnesia_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: market_as_natural_default__hybrid_amnesia_reading
 *   human_readable: Market as Natural Default (Hybrid Amnesia Reading)
 *   domain: political_economy/ideology_studies/economic_history
 *
 * SUMMARY:
 *   This constraint is the claim that the market order is the natural
 *   default, read through a two-stage account of amnesia and capture. In the
 *   first stage, roughly the 1930s through the 1970s, classical laissez-faire
 *   lost its authority under depression and war, and the memory of
 *   alternative arrangements faded not because the alternatives were refuted
 *   but because the institutions that carried them were displaced. In the
 *   second stage, roughly the 1980s to the present, a beneficiary network
 *   inherited that amnesia and converted it into defensive rationalization:
 *   the absence of live alternatives was cited as evidence that none were
 *   possible. The constraint is therefore hybrid. It retains a genuine
 *   coordination function, since markets do coordinate dispersed information,
 *   but the naturalness claim is maintained by organized advocacy and
 *   distributes its gains upward to asset holders. Base metrics are authored
 *   at the end of the interval; the measurement series shows the U-shaped
 *   trajectory of extraction and the late rise of performative maintenance.
 *
 * KEY AGENTS:
 *   - - asset_owning_incumbents: primary beneficiary (powerful/arbitrage) â collects the gains of naturalization while remaining mobile across jurisdictions
 *   - - market_naturalization_advocacy_network: agenda setter and beneficiary (organized/mobile) â produces and enforces the natural-default account
 *   - - wage_earners: primary target (moderate/constrained) â bear the distributional costs
 *   - - deindustrialized_communities: concentrated target (powerless/trapped) â bear localized losses narrated as natural adjustment
 *   - - heterodox_economists: excluded (moderate/constrained) â carry the memory of alternatives outside the adjudicating network
 *   - - economic_historians: analytical observer (analytical/analytical) â reconstruct the sequence of forgetting and rationalization
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_as_natural_default__hybrid_amnesia_reading, 0.45).
domain_priors:suppression_score(market_as_natural_default__hybrid_amnesia_reading, 0.55).
domain_priors:theater_ratio(market_as_natural_default__hybrid_amnesia_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_as_natural_default__hybrid_amnesia_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_as_natural_default__hybrid_amnesia_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(market_as_natural_default__hybrid_amnesia_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_as_natural_default__hybrid_amnesia_reading, tangled_rope).
narrative_ontology:human_readable(market_as_natural_default__hybrid_amnesia_reading, "Market as Natural Default (Hybrid Amnesia Reading)").
narrative_ontology:topic_domain(market_as_natural_default__hybrid_amnesia_reading, "political_economy/ideology_studies/economic_history").

domain_priors:requires_active_enforcement(market_as_natural_default__hybrid_amnesia_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_as_natural_default__hybrid_amnesia_reading, 'b28f004c-d67a-48c3-aff0-292021a10491').
narrative_ontology:cs_kernel_codification('b28f004c-d67a-48c3-aff0-292021a10491', distributed).
narrative_ontology:cs_authority_grounding('b28f004c-d67a-48c3-aff0-292021a10491', extraction).
narrative_ontology:cs_interpretation_layer_present('b28f004c-d67a-48c3-aff0-292021a10491').
narrative_ontology:cs_reading_relation('b28f004c-d67a-48c3-aff0-292021a10491', market_as_natural_default__lapsed_alternative_reading, influences).
narrative_ontology:cs_reading_relation('b28f004c-d67a-48c3-aff0-292021a10491', market_as_natural_default__beneficiary_maintained_reading, coexists_with).
narrative_ontology:cs_axiom('b28f004c-d67a-48c3-aff0-292021a10491', foundational, amnesia_precedes_beneficiary_capture).
narrative_ontology:cs_axiom_status(amnesia_precedes_beneficiary_capture, holdable).
narrative_ontology:cs_axiom_grounding('b28f004c-d67a-48c3-aff0-292021a10491', amnesia_precedes_beneficiary_capture, empirically_contingent).
narrative_ontology:cs_axiom('b28f004c-d67a-48c3-aff0-292021a10491', secondary, post_1980_defense_rationalizes_inherited_forgetting).
narrative_ontology:cs_axiom_status(post_1980_defense_rationalizes_inherited_forgetting, holdable).
narrative_ontology:cs_axiom_grounding('b28f004c-d67a-48c3-aff0-292021a10491', post_1980_defense_rationalizes_inherited_forgetting, instrumental).
narrative_ontology:cs_created_at('b28f004c-d67a-48c3-aff0-292021a10491', '').
narrative_ontology:cs_kernel_id(market_as_natural_default__hybrid_amnesia_reading, market_as_natural_default).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_as_natural_default__hybrid_amnesia_reading, asset_owning_incumbents).
narrative_ontology:constraint_beneficiary(market_as_natural_default__hybrid_amnesia_reading, market_naturalization_advocacy_network).
narrative_ontology:constraint_victim(market_as_natural_default__hybrid_amnesia_reading, wage_earners).
narrative_ontology:constraint_victim(market_as_natural_default__hybrid_amnesia_reading, deindustrialized_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold diversified financial and productive assets whose valuations are protected when market outcomes are treated as natural rather than as policy choices. They do not run the naturalization apparatus, but they collect its gains and can move capital across jurisdictions far more easily than the people who bear its costs.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, asset_owning_incumbents, beneficiary,
    powerful, generational, arbitrage, global).

% Think tanks, economics departments, and policy entrepreneurs that produce textbooks, commentary, and model-based justifications presenting the market order as the baseline. They set the terms of policy debate and staff the agencies that adjudicate economic questions; their own funding and careers are tied to the account's credibility.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, market_naturalization_advocacy_network, agenda_setter,
    organized, generational, mobile, national).

% Sell labor in markets whose outcomes are increasingly treated as natural. As the natural-default account hardens, bargaining claims are recast as interference with market outcomes, so they bear slower wage growth and weaker claims on the surplus. They can vote and organize, but they cannot exit the national economy.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, wage_earners, payer,
    moderate, biographical, constrained, national).

% Bear concentrated job loss and decline that is narrated as natural adjustment. They lack the resources to relocate or to challenge the account that explains their losses as market necessity; their children inherit the diminished local economy.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, deindustrialized_communities, payer,
    powerless, generational, trapped, regional).

% Maintain the memory of alternative arrangements such as planning, institutional economics, and industrial policy, and argue that the natural-default account is a historical artifact. They sit outside the policy network that adjudicates economic questions; their accounts are rarely funded or taught in core curricula.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, heterodox_economists, excluded,
    moderate, biographical, constrained, national).

% Reconstruct the sequence from archives: when alternatives were discussed, when they disappeared, and when defenses of naturalness intensified. They neither collect nor pay within the arrangement, but their accounts can support or undermine the naturalization narrative.
narrative_ontology:constraint_stakeholder(market_as_natural_default__hybrid_amnesia_reading, economic_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_as_natural_default__hybrid_amnesia_reading, asset_owning_incumbents).
narrative_ontology:fixing_cost_class(market_as_natural_default__hybrid_amnesia_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A market order coordinates dispersed information and decentralized exchange; the natural-default account lowers the cost of maintaining that order by making it the baseline against which alternatives must justify themselves.
% TRANSFER_FUNCTION: Moves income, risk, and policy attention from wage earners and deindustrialized communities toward asset-owning incumbents by treating market outcomes as natural and therefore outside the scope of correction.
% ABSENT_VOICES: Heterodox economists and organized labor would object that the natural baseline is a historical product and that alternatives remain feasible. Heterodox economists are present but outside the adjudicating network; the communities most affected are not represented in the venues where the account is reproduced.
% DISAPPEARANCE_RATIONALE: If the natural-default account disappeared overnight, policy would lose its baseline: redistribution, industrial policy, and planning alternatives would become discussable again, asset valuations would be renegotiated, and the advocacy network would lose its adjudicating authority. The market order itself would persist, but its justification and the policy settlements resting on it would reorganize.
% FOUNDING_PROBLEM: The 1930s collapse of classical laissez-faire left capitalist economies without a defensible account of order after mass unemployment and war mobilization; the natural-default account was one answer to the problem of justifying market coordination when the market's own performance had discredited it.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians and heterodox economists attest the sequence and argue the account outlived its problem; the market naturalization advocacy network attests that the coordination problem is still live. No source outside the beneficiary set attests the natural-default account as a neutral description rather than a defended position.
narrative_ontology:disappearance_verdict(market_as_natural_default__hybrid_amnesia_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_as_natural_default__hybrid_amnesia_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_as_natural_default__hybrid_amnesia_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_as_natural_default__hybrid_amnesia_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_as_natural_default__hybrid_amnesia_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_as_natural_default__hybrid_amnesia_reading_tests).
:- end_tests(market_as_natural_default__hybrid_amnesia_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.45 at the end of the interval. It is moderate rather than extreme because the market order does real coordination work and many participants are genuine beneficiaries of it; the extraction is layered onto that function rather than substituting for it. The temporal series is deliberately U-shaped: extraction sits near 0.20 during the era when alternatives were institutionally alive, dips as the memory fades without anyone yet exploiting it, and climbs after 1980 as the advocacy network converts amnesia into policy authority. Suppression is 0.55: it is not police coercion but the organized production of curriculum, funding, and expert consensus that keeps alternatives off the agenda. Theater is 0.45 because a substantial share of naturalization activity is ritual assertion of inevitability rather than coordination work. Accessibility collapse is 0.60: alternatives are forgotten but recoverable by historians and heterodox economists. Resistance is 0.35, reflecting labor and heterodox pushback that is real but poorly resourced. The suppression series tracks the build-up of the advocacy network's enforcement capacity, which is the second stage of the story, so all three series share one time grid and are authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the advocacy network's seat the account is a public good: it describes how the economy actually works and protects policy from wishful alternatives. From the wage earner's seat it is a constraint that recodes bargaining claims as market interference. From the deindustrialized community's seat it is a narrative imposed from outside that explains their losses as necessity. The engine computes these per-seat differences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Asset-owning incumbents and the naturalization advocacy network are declared beneficiaries, so their directionality sits near the beneficiary end: the constraint subsidizes their position. Wage earners and deindustrialized communities are declared victims and carry the payer role, with constrained and trapped exits respectively, so their directionality sits near the target end and the trapped community is nearer still. Heterodox economists are excluded rather than targeted: they are not in the beneficiary or victim declarations, but their constrained exit places them above the midpoint. Economic historians are an analytical seat and do not enter the extraction derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The natural-default account is a candidate mandatrophy: its founding problem, justifying market order after laissez-faire collapsed, may be dead while the arrangement persists. It is authored as tangled rope rather than snare because the market coordination function is real and participants are partly beneficiaries; rather than piton because a concentrated beneficiary network actively maintains it, not mere inertia. If the coordination function were shown absent, the correct classification would move toward snare; if the beneficiary network were shown absent, toward piton. The R5 interview records the founding problem as contested because the parties dispute whether it is live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the market_as_natural_default kernel does this constraint instantiate, and is the two-stage sequence of forgetting then capture structurally separable from the sibling readings?',
    'Compare the three readings'' structural data over the same kernel: if the post-1980 defense cannot be distinguished from pre-existing forgetting, this reading collapses into lapsed_alternative_reading; if the 1930s-1970s forgetting is shown to be actively produced, it collapses into beneficiary_maintained_reading.',
    'The reading assignment determines whether the kernel''s extraction is attributed to passive forgetting, active maintenance, or inherited amnesia weaponized later.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-axis identity: this is the hybrid amnesia reading of the market-as-natural-default kernel.').

omega_variable(
    amnesia_authenticity_mid_century,
    'Was the mid-century forgetting of alternatives genuine, or was it itself produced by active closure by incumbent interests?',
    'Archival study of economics curricula, foundation funding, and business lobbying from 1930 to 1980, looking for deliberate suppression rather than drift.',
    'If active closure is found early, the hybrid reading loses its first stage and the beneficiary_maintained_reading gains support; if forgetting is genuine, the hybrid reading''s sequencing holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(amnesia_authenticity_mid_century, empirical, 'Whether the initial amnesia was a genuine lapse or already beneficiary-managed.').

omega_variable(
    extraction_attribution_post_1980,
    'How much of the post-1980 rise in extractiveness is attributable to naturalization rather than to other market dynamics such as financialization and globalization?',
    'Decompose policy outcomes across jurisdictions with different naturalization intensities but similar market exposure; compare wage shares, redistribution, and antitrust enforcement.',
    'If naturalization explains little of the rise, the reading''s extractiveness trajectory overstates the constraint''s contribution; if it explains much, the capture story is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_attribution_post_1980, empirical, 'Attribution of the extraction increase to the naturalization mechanism.').

omega_variable(
    natural_default_truth_status,
    'Is the market order a natural default that requires no justification, or a constructed arrangement whose naturalness is an ideological effect?',
    'Normative and explanatory analysis of whether market coordination can be justified without the natural-default premise, and whether alternatives are feasible at scale.',
    'If naturalness is defensible, the constraint is closer to coordination than extraction; if not, the naturalness claim is pure rationalization.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_default_truth_status, conceptual, 'The kernel''s core naturalness question.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_as_natural_default__hybrid_amnesia_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t0, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(mark_tr_t15, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 15, 0.11).
narrative_ontology:measurement(mark_tr_t30, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 30, 0.1).
narrative_ontology:measurement(mark_tr_t45, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 45, 0.09).
narrative_ontology:measurement(mark_tr_t60, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 60, 0.18).
narrative_ontology:measurement(mark_tr_t75, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 75, 0.32).
narrative_ontology:measurement(mark_tr_t90, market_as_natural_default__hybrid_amnesia_reading, theater_ratio, 90, 0.45).

% Extraction over time
narrative_ontology:measurement(mark_be_t0, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(mark_be_t15, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 15, 0.19).
narrative_ontology:measurement(mark_be_t30, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 30, 0.18).
narrative_ontology:measurement(mark_be_t45, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 45, 0.17).
narrative_ontology:measurement(mark_be_t60, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 60, 0.24).
narrative_ontology:measurement(mark_be_t75, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 75, 0.34).
narrative_ontology:measurement(mark_be_t90, market_as_natural_default__hybrid_amnesia_reading, base_extractiveness, 90, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(mark_su_t0, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(mark_su_t15, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 15, 0.18).
narrative_ontology:measurement(mark_su_t30, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 30, 0.16).
narrative_ontology:measurement(mark_su_t45, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 45, 0.14).
narrative_ontology:measurement(mark_su_t60, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 60, 0.26).
narrative_ontology:measurement(mark_su_t75, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 75, 0.41).
narrative_ontology:measurement(mark_su_t90, market_as_natural_default__hybrid_amnesia_reading, suppression_requirement, 90, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_as_natural_default__hybrid_amnesia_reading, identity_coordination).
narrative_ontology:affects_constraint(market_as_natural_default__hybrid_amnesia_reading, market_as_natural_default__lapsed_alternative_reading).
narrative_ontology:affects_constraint(market_as_natural_default__hybrid_amnesia_reading, market_as_natural_default__beneficiary_maintained_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings. The lapsed_alternative_reading explains dominance by forgetting without active closure; the beneficiary_maintained_reading explains it by active post-hoc defense; this hybrid_amnesia_reading sequences the two, treating the post-1980 defense as rationalization of an amnesia it inherited. The three share a kernel but differ in where they locate the extraction, so they are separate constraints rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
