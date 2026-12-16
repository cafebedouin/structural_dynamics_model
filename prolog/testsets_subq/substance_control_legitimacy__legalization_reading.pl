% ============================================================================
% CONSTRAINT STORY: substance_control_legitimacy__legalization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_legitimacy__legalization_reading, []).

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
 *   constraint_id: substance_control_legitimacy__legalization_reading
 *   human_readable: Legal Adult Access with Third-Party Harm Authority (legalization reading)
 *   domain: public_health_policy/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This story models the legalization reading of the
 *   substance_control_legitimacy kernel: competent adults hold autonomy over
 *   their own consumption, and state authority reaches only third-party harm.
 *   The standing arrangement is the regulated legal market with harm-based
 *   restrictions: licensing, excise, age limits, public-use and
 *   impaired-driving enforcement. By this reading's lights users leave the
 *   victim set; third parties, dependent heavy users, and excluded legacy
 *   sellers inherit the cost side; and the licensed industry becomes the
 *   concentrated beneficiary of a regulatory barrier it helps shape. The
 *   story is one member of a family: the prohibition and harm-reduction
 *   readings instantiate different constraints over the same kernel, with
 *   different victim sets and different epsilon values.
 *
 * KEY AGENTS:
 *   - licensed_producers_retailers: Primary beneficiary (institutional/mobile) - holds the licensing barrier and collects the margin from high-volume consumption
 *   - adult_consumers: Beneficiary (moderate/mobile) - gains legal, tested access; pays tax and restriction costs
 *   - dependent_heavy_users: Primary payer (powerless/constrained) - supplies much of the revenue and absorbs most enforcement
 *   - third_parties_exposed: Payer (organized/constrained) - bears secondhand exposure and impairment risk that justify the state's authority
 *   - state_regulatory_authorities: Agenda setter and excise collector (institutional/constrained) - administers the regime it depends on for revenue
 *   - law_enforcement_officers: Enforcement seat (organized/constrained) - applies discretion unevenly across user populations
 *   - unlicensed_legacy_sellers: Payer (powerless/trapped) - criminalized outside the market they built
 *   - young_people_targeted_by_marketing: Excluded seat (powerless/constrained) - bears initiation risk with no voice in the bargain
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_legitimacy__legalization_reading, 0.55).
domain_priors:suppression_score(substance_control_legitimacy__legalization_reading, 0.5).
domain_priors:theater_ratio(substance_control_legitimacy__legalization_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__legalization_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(substance_control_legitimacy__legalization_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(substance_control_legitimacy__legalization_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__legalization_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(substance_control_legitimacy__legalization_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_legitimacy__legalization_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_legitimacy__legalization_reading, "Legal Adult Access with Third-Party Harm Authority (legalization reading)").
narrative_ontology:topic_domain(substance_control_legitimacy__legalization_reading, "public_health_policy/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_legitimacy__legalization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_legitimacy__legalization_reading, '904f9726-c348-4f1a-8a19-aa24fab32dbc').
narrative_ontology:cs_kernel_codification('904f9726-c348-4f1a-8a19-aa24fab32dbc', fixed_text).
narrative_ontology:cs_authority_grounding('904f9726-c348-4f1a-8a19-aa24fab32dbc', practice).
narrative_ontology:cs_interpretation_layer_present('904f9726-c348-4f1a-8a19-aa24fab32dbc').
narrative_ontology:cs_reading_relation('904f9726-c348-4f1a-8a19-aa24fab32dbc', substance_control_legitimacy__prohibition_reading, forecloses).
narrative_ontology:cs_reading_relation('904f9726-c348-4f1a-8a19-aa24fab32dbc', substance_control_legitimacy__harm_reduction_reading, influences).
narrative_ontology:cs_axiom('904f9726-c348-4f1a-8a19-aa24fab32dbc', foundational, adult_use_outside_state_coercion).
narrative_ontology:cs_axiom_status(adult_use_outside_state_coercion, holdable).
narrative_ontology:cs_axiom_grounding('904f9726-c348-4f1a-8a19-aa24fab32dbc', adult_use_outside_state_coercion, deontological).
narrative_ontology:cs_axiom('904f9726-c348-4f1a-8a19-aa24fab32dbc', foundational, third_party_harm_is_the_authority_boundary).
narrative_ontology:cs_axiom_status(third_party_harm_is_the_authority_boundary, holdable).
narrative_ontology:cs_axiom_grounding('904f9726-c348-4f1a-8a19-aa24fab32dbc', third_party_harm_is_the_authority_boundary, deontological).
narrative_ontology:cs_reference_frame('904f9726-c348-4f1a-8a19-aa24fab32dbc', adult_autonomy_third_party_harm_floor).
narrative_ontology:cs_drift_state('904f9726-c348-4f1a-8a19-aa24fab32dbc', commercialized_legal_market_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('904f9726-c348-4f1a-8a19-aa24fab32dbc', '').
narrative_ontology:cs_kernel_id(substance_control_legitimacy__legalization_reading, substance_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__legalization_reading, licensed_producers_retailers).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__legalization_reading, adult_consumers).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__legalization_reading, state_regulatory_authorities).
narrative_ontology:constraint_victim(substance_control_legitimacy__legalization_reading, dependent_heavy_users).
narrative_ontology:constraint_victim(substance_control_legitimacy__legalization_reading, third_parties_exposed).
narrative_ontology:constraint_victim(substance_control_legitimacy__legalization_reading, unlicensed_legacy_sellers).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__legalization_reading, harm_principle).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__legalization_reading, adult_autonomy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold state licenses to cultivate, process, and sell legal substances. Their revenue concentrates on high-volume and dependent customers, so growth depends on expanding consumption rather than on the number of moderate users. They lobby on tax rates, marketing limits, and license caps, and they fund responsible-use campaigns while opposing advertising restrictions. As capital they can leave a jurisdiction or a product line easily; what they cannot leave is the licensing barrier that makes a license valuable.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, licensed_producers_retailers, beneficiary,
    institutional, generational, mobile, global).

% Buy tested products without criminal risk and can choose potency, form, or abstention. They pay excise taxes and prices that embed both tax and license cost, and they absorb marketing that shapes what they want. For most, leaving is genuinely open: stop, switch product, or buy elsewhere. Frequency and dependence, not formal status, decide who ends up paying the most.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, adult_consumers, beneficiary,
    moderate, biographical, mobile, national).

% A minority of consumers who account for a large share of legal sales. They pay excise repeatedly, are the main targets of public-use and impaired-behavior enforcement, and are offered treatment as the legitimate way out. Their dependence is the industry's most reliable revenue and the state's sharpest revenue-versus-health conflict. They hold no seat in licensing or tax negotiations.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, dependent_heavy_users, payer,
    powerless, immediate, constrained, local).

% Nonsmokers, neighbors, children in smoking households, and road users who bear secondhand exposure and impairment risk without choosing it. The state's authority is nominally justified by protecting them, but protection is partial: smoke-free rules vary by venue, impairment enforcement is reactive, and they cannot opt out of living near retail. They are organized enough to press for restrictions, which the industry contests.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, third_parties_exposed, payer,
    organized, biographical, constrained, regional).

% Set license caps, tax rates, potency limits, marketing rules, and public-use restrictions, and collect excise revenue that funds agencies and programs. They describe the regime as harm-based regulation, but revenue dependence and industry lobbying shape what actually gets restricted. They cannot leave the arrangement they administer; they can change it, at the cost of revenue and industry pushback.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, state_regulatory_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__legalization_reading, state_regulatory_authorities, beneficiary).

% Enforce age limits, impaired driving, public use, and unlicensed sales. After legalization the workload shifted from users toward sellers and visible public use, and discretion still falls hardest on poor, unhoused, and racially targeted users. Evaluation on stops and seizures rewards enforcement volume over harm reduction.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, law_enforcement_officers, agenda_setter,
    organized, biographical, constrained, local).

% Sell the same product outside the license system: often people with prior convictions, without capital for fees and compliance, and from the communities most punished under prohibition. They remain subject to arrest while the licensed market they cannot enter collects the customers they built. Their exit is blocked by record-based exclusion and fee thresholds, not by choice.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, unlicensed_legacy_sellers, payer,
    powerless, biographical, trapped, local).

% Not legally permitted to buy, but exposed to packaging, retail placement, and social-media promotion. They carry the initiation risk that the legal market's future customer base depends on. They have no seat in the regulatory bargain; their interests are represented by public health agencies that compete with revenue authorities.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__legalization_reading, young_people_targeted_by_marketing, excluded,
    powerless, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_legitimacy__legalization_reading, licensed_producers_retailers).
narrative_ontology:fixing_cost_class(substance_control_legitimacy__legalization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a legal, inspectable supply of substances for adults and channels consumption into regulated settings, so that purity, potency, age limits, and points of sale can be monitored, taxed, and restricted, while releasing the state from policing private adult use.
% TRANSFER_FUNCTION: Moves money and risk: excise taxes and license fees from consumers and producers to the state; margin from high-volume and dependent users to licensed producers and retailers; criminal liability off adult users and onto unlicensed sellers and onto public-use and driving conduct; and health costs from users onto third parties.
% ABSENT_VOICES: People who will be exposed to secondhand smoke and impaired driving, and future cohorts recruited by legal marketing, are absent from the regulatory bargain; unlicensed vendors with prior convictions are excluded from licensing proceedings; dependent heavy users are represented as a public health problem rather than as the industry's core customers.
% DISAPPEARANCE_RATIONALE: Excise revenue, licensing, the industry's distribution network, and the enforcement apparatus policing unlicensed sales would reorganize within months. Consumers would return to unregulated or gray channels, price and purity would shift, third-party protections tied to retail regulation would lapse, and the criminal-justice burden would move back onto users. The autonomy principle would not vanish, but everything built on it would.
% FOUNDING_PROBLEM: Prohibition-era control criminalized adult use, produced a violent unregulated market, and generated mass incarceration and racially skewed enforcement without eliminating availability.
% FOUNDING_PROBLEM_CORROBORATION: Epidemiologists and criminal-justice researchers outside the benefiting parties attest that arrests and illicit-market violence fell while heavy-use prevalence and commercial promotion rose. The licensed industry attests the problem is fully solved and any residual harm is an enforcement matter. Dependent users and unlicensed sellers, who bear the costs, are not heard in the forums where the status is attested.
narrative_ontology:disappearance_verdict(substance_control_legitimacy__legalization_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_legitimacy__legalization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_legitimacy__legalization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_legitimacy__legalization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_legitimacy__legalization_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_legitimacy__legalization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_legitimacy__legalization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_legitimacy__legalization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is moderate (0.55) rather than low because the arrangement's revenue depends on high-volume consumption and its license barrier transfers value from consumers and excluded sellers to incumbents; it is not higher because legal access genuinely removes criminal exposure from adults and redirects supply through inspected channels. Suppression is 0.50: private adult use is barely suppressed, while public use, minors, and unlicensed sales are. Theater is 0.40: harm language is partly functional (purity testing, age gating, driving limits) and partly a frame around revenue and marketing decisions. Alternatives have not collapsed (0.40) since black and gray markets, home cultivation, and other jurisdictions persist. The temporal series share one grid: extractiveness rises with market consolidation and tax escalation, theater rises as the public-health rationale is stretched over commercial promotion, and suppression follows a U-shape as user-directed enforcement fell and market-directed enforcement rose.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. From licensed producers and retailers it is a stable, low-cost framework they helped write. From adult consumers it is mostly a gain with a tax and restriction tail. From dependent heavy users, powerless and constrained, effective extraction is far higher than the story-level figure: they are revenue base and enforcement target at once. From unlicensed sellers the arrangement is coercive and closed. From third parties, protection is promised but delivered unevenly. The engine derives these per-seat types; the story-level claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (licensed producers and retailers, adult consumers, state authorities collecting excise) sit toward the beneficiary end: the arrangement subsidizes their position. Payers (dependent heavy users, exposed third parties, unlicensed legacy sellers) sit toward the target end: they bear the transfer. Exit options differentiate within each set - mobile capital at the industry seat, constrained exit for dependent users, trapped for legacy sellers, constrained for exposed third parties. State authorities are dual: they administer and collect, so their directionality is not clean.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate - protect adult autonomy while policing third-party harm - has partly outlived its original function: the third-party harm authority now carries a commercial apparatus whose revenue depends on consumption volume. Classification prevents two errors. It prevents reading the arrangement as pure coordination by keeping the industry's dependence on heavy users, the exclusion of legacy sellers, and the revenue conflict visible on the cost side. It also prevents reading it as a pure extraction scheme by keeping the genuine functions it performs (tested supply, age gating, decriminalization of adults, tax-funded services) in the beneficiary structure. The R5 mismatch consumer can independently test whether a 'dead' founding problem is being paired with a world that plainly rearranges around the arrangement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly is the contest between this legalization reading and its sibling readings located?',
    'Compare the three readings'' victim sets and authority claims against the same substance: prohibition locates the harm in use itself, harm reduction locates it in unmanaged use, this reading locates it in third parties only.',
    'If the disagreement turns out to be about which harms count as third-party rather than about the legitimacy of coercion, this reading is a boundary dispute inside one constraint rather than a distinct constraint, and the family would need re-decomposition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the substance_control_legitimacy kernel; sibling readings would change the victim set and the locus of state authority.').

omega_variable(
    users_exit_victim_set,
    'Do adult users genuinely leave the victim set under legalization, or do they leave only the defendant set while remaining the revenue base?',
    'Revenue concentration by consumption decile in legal markets, plus tax-incidence analysis: if a small dependent minority supplies most sales and pays most excise, the formal exit is not an economic one.',
    'If heavy users supply most revenue, the premise that users are not victims holds formally but not materially, and the payer seat is where the arrangement''s cost actually lands; seat-level classification would diverge sharply from the story-level claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(users_exit_victim_set, empirical, 'Whether the reading''s central move (users exit the victim set) survives revenue and tax-incidence data.').

omega_variable(
    third_party_harm_boundary,
    'Where does preventing third-party harm end and paternalistic restriction of the user begin (public-use bans, potency caps, marketing limits, taxation)?',
    'Compare jurisdictions that vary these restrictions while holding supply constant, and test which measures demonstrably reduce secondhand exposure or impairment versus which only reduce consumption.',
    'A wide boundary pushes state authority beyond this reading''s own premise and toward the prohibition reading; a narrow one leaves third parties with real, uncompensated risk. The claimed type shifts accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(third_party_harm_boundary, conceptual, 'The location of the harm boundary the reading depends on.').

omega_variable(
    coordination_extraction_separability,
    'Are the quality-control, age-gating, and harm-prevention functions separable from the commercial licensing apparatus that produces the rents?',
    'Natural experiments: state-monopoly retail, non-commercial or home cultivation, and jurisdictions with lower license barriers; check whether purity and age-gating outcomes hold while rents fall.',
    'If separable, the commercial apparatus is extraction riding on real coordination and the arrangement should read closer to a snare from the payer seats; if inseparable, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the legal market''s coordination and extraction components are structurally separable.').

omega_variable(
    revenue_dependence_shapes_regulation,
    'Does dependence on excise revenue and industry lobbying measurably weaken the restrictions that third-party protection would require?',
    'Track restrictions (marketing, potency, retail density) against revenue forecasts and lobbying disclosure across jurisdictions over time.',
    'If confirmed, the harm-prevention authority is partly a revenue instrument and the theater ratio is understated; if not, the harm framing is more functional than the metrics assume.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revenue_dependence_shapes_regulation, empirical, 'Whether fiscal and commercial interests drive the regulation justified as third-party protection.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_legitimacy__legalization_reading, 0, 14).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_legitimacy__legalization_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(subs_tr_t2, substance_control_legitimacy__legalization_reading, theater_ratio, 2, 0.22).
narrative_ontology:measurement(subs_tr_t4, substance_control_legitimacy__legalization_reading, theater_ratio, 4, 0.26).
narrative_ontology:measurement(subs_tr_t6, substance_control_legitimacy__legalization_reading, theater_ratio, 6, 0.29).
narrative_ontology:measurement(subs_tr_t8, substance_control_legitimacy__legalization_reading, theater_ratio, 8, 0.32).
narrative_ontology:measurement(subs_tr_t10, substance_control_legitimacy__legalization_reading, theater_ratio, 10, 0.35).
narrative_ontology:measurement(subs_tr_t12, substance_control_legitimacy__legalization_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(subs_tr_t14, substance_control_legitimacy__legalization_reading, theater_ratio, 14, 0.4).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_legitimacy__legalization_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(subs_be_t2, substance_control_legitimacy__legalization_reading, base_extractiveness, 2, 0.36).
narrative_ontology:measurement(subs_be_t4, substance_control_legitimacy__legalization_reading, base_extractiveness, 4, 0.42).
narrative_ontology:measurement(subs_be_t6, substance_control_legitimacy__legalization_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(subs_be_t8, substance_control_legitimacy__legalization_reading, base_extractiveness, 8, 0.49).
narrative_ontology:measurement(subs_be_t10, substance_control_legitimacy__legalization_reading, base_extractiveness, 10, 0.51).
narrative_ontology:measurement(subs_be_t12, substance_control_legitimacy__legalization_reading, base_extractiveness, 12, 0.53).
narrative_ontology:measurement(subs_be_t14, substance_control_legitimacy__legalization_reading, base_extractiveness, 14, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_legitimacy__legalization_reading, suppression_requirement, 0, 0.65).
narrative_ontology:measurement(subs_su_t2, substance_control_legitimacy__legalization_reading, suppression_requirement, 2, 0.58).
narrative_ontology:measurement(subs_su_t4, substance_control_legitimacy__legalization_reading, suppression_requirement, 4, 0.48).
narrative_ontology:measurement(subs_su_t6, substance_control_legitimacy__legalization_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(subs_su_t8, substance_control_legitimacy__legalization_reading, suppression_requirement, 8, 0.43).
narrative_ontology:measurement(subs_su_t10, substance_control_legitimacy__legalization_reading, suppression_requirement, 10, 0.45).
narrative_ontology:measurement(subs_su_t12, substance_control_legitimacy__legalization_reading, suppression_requirement, 12, 0.47).
narrative_ontology:measurement(subs_su_t14, substance_control_legitimacy__legalization_reading, suppression_requirement, 14, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_legitimacy__legalization_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(substance_control_legitimacy__legalization_reading, substance_control_legitimacy__prohibition_reading).
narrative_ontology:affects_constraint(substance_control_legitimacy__legalization_reading, substance_control_legitimacy__harm_reduction_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the substance_control_legitimacy kernel is decomposed into three readings, each with its own epsilon, victim set, and claimed type. This legalization reading treats adult use as outside state coercion and limits authority to third-party harm; the prohibition reading treats use as inherently harmful and criminalization as a moral duty; the harm-reduction reading treats use as a health matter and keeps authority to minimize harm without criminalization. Because they answer the same kernel question with different structures, each is a separate constraint and all three are linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
