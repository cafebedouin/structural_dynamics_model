% ============================================================================
% CONSTRAINT STORY: performance_legitimacy__qualitative_development_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_performance_legitimacy__qualitative_development_reading, []).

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
 *   constraint_id: performance_legitimacy__qualitative_development_reading
 *   human_readable: Performance Legitimacy via 'High-Quality Development' (qualitative upgrading reading)
 *   domain: political_economy/development_planning/state_capitalism
 *
 * SUMMARY:
 *   The performance-legitimacy arrangement of the Chinese party-state is a
 *   single commitment read differently by different parties: that the
 *   regime's right to rule rests on delivered results. This story
 *   instantiates the qualitative_development_reading, which holds that
 *   legitimacy now rests on structural transformation toward 'high-quality
 *   development' â innovation, sustainability, and efficiency gains rather
 *   than raw growth. Under this reading the binding constraints are
 *   industrial upgrading, technological capability, energy intensity, and the
 *   green transition; a lower growth rate is tolerable if the composition of
 *   growth improves. Operationally the reading redirects bank credit, land,
 *   tax expenditure, and official promotion away from property and low-margin
 *   manufacturing toward strategic sectors and the state innovation funds
 *   that hold them. The beneficiaries are the state-backed innovation
 *   ecosystem, strategic manufacturers, and the capital-market intermediaries
 *   that service them; the cost bearers are traditional manufacturing
 *   workers, property-dependent local governments, and private firms outside
 *   the priority list. This is one constraint with one epsilon; the sibling
 *   readings are separate constraints, not perspectives folded into this one.
 *
 * KEY AGENTS:
 *   - central_policy_authority: doctrinal setter (institutional/arbitrage) â defines the quality criterion and collects the legitimacy it generates
 *   - state_innovation_funds: primary allocative beneficiary (institutional/mobile) â holds the equity and controls the directed capital
 *   - high_tech_manufacturers: designated beneficiary (powerful/constrained) â receives subsidized credit, land, and procurement
 *   - venture_capital_and_ma_intermediaries: service beneficiary (organized/mobile) â earns on the exit and listing activity the policy creates
 *   - traditional_manufacturing_workers: primary target (powerless/trapped) â bears consolidation with no independent voice
 *   - property_dependent_local_governments: secondary target (organized/constrained) â loses land revenue while being evaluated on new criteria
 *   - unsubsidized_private_firms: lateral target (moderate/constrained) â pays regulatory and credit costs without priority-sector support
 *   - worker_representative_organizations: excluded seat (moderate/trapped) â would object but cannot organize independently
 *   - macroeconomic_policy_analysts: analytical observer (analytical/analytical) â measures productivity and allocation without setting criteria
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(performance_legitimacy__qualitative_development_reading, 0.58).
domain_priors:suppression_score(performance_legitimacy__qualitative_development_reading, 0.6).
domain_priors:theater_ratio(performance_legitimacy__qualitative_development_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(performance_legitimacy__qualitative_development_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(performance_legitimacy__qualitative_development_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(performance_legitimacy__qualitative_development_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(performance_legitimacy__qualitative_development_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(performance_legitimacy__qualitative_development_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(performance_legitimacy__qualitative_development_reading, tangled_rope).
narrative_ontology:human_readable(performance_legitimacy__qualitative_development_reading, "Performance Legitimacy via 'High-Quality Development' (qualitative upgrading reading)").
narrative_ontology:topic_domain(performance_legitimacy__qualitative_development_reading, "political_economy/development_planning/state_capitalism").

domain_priors:requires_active_enforcement(performance_legitimacy__qualitative_development_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(performance_legitimacy__qualitative_development_reading, '0c3dc389-804a-4541-b715-00d771ab3b42').
narrative_ontology:cs_kernel_codification('0c3dc389-804a-4541-b715-00d771ab3b42', distributed).
narrative_ontology:cs_authority_grounding('0c3dc389-804a-4541-b715-00d771ab3b42', practice).
narrative_ontology:cs_interpretation_layer_present('0c3dc389-804a-4541-b715-00d771ab3b42').
narrative_ontology:cs_reading_relation('0c3dc389-804a-4541-b715-00d771ab3b42', performance_legitimacy__quantitative_growth_reading, coexists_with).
narrative_ontology:cs_reading_relation('0c3dc389-804a-4541-b715-00d771ab3b42', performance_legitimacy__techno_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('0c3dc389-804a-4541-b715-00d771ab3b42', performance_legitimacy__livelihood_security_reading, influences).
narrative_ontology:cs_axiom('0c3dc389-804a-4541-b715-00d771ab3b42', foundational, growth_quality_over_growth_rate).
narrative_ontology:cs_axiom_status(growth_quality_over_growth_rate, holdable).
narrative_ontology:cs_axiom_grounding('0c3dc389-804a-4541-b715-00d771ab3b42', growth_quality_over_growth_rate, empirically_contingent).
narrative_ontology:cs_axiom('0c3dc389-804a-4541-b715-00d771ab3b42', secondary, directed_upgrading_requires_industrial_policy).
narrative_ontology:cs_axiom_status(directed_upgrading_requires_industrial_policy, holdable).
narrative_ontology:cs_axiom_grounding('0c3dc389-804a-4541-b715-00d771ab3b42', directed_upgrading_requires_industrial_policy, instrumental).
narrative_ontology:cs_reference_frame('0c3dc389-804a-4541-b715-00d771ab3b42', qualitative_upgrading_framework).
narrative_ontology:cs_drift_state('0c3dc389-804a-4541-b715-00d771ab3b42', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0c3dc389-804a-4541-b715-00d771ab3b42', '').
narrative_ontology:cs_kernel_id(performance_legitimacy__qualitative_development_reading, performance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(performance_legitimacy__qualitative_development_reading, central_policy_authority).
narrative_ontology:constraint_beneficiary(performance_legitimacy__qualitative_development_reading, state_innovation_funds).
narrative_ontology:constraint_beneficiary(performance_legitimacy__qualitative_development_reading, high_tech_manufacturers).
narrative_ontology:constraint_beneficiary(performance_legitimacy__qualitative_development_reading, venture_capital_and_ma_intermediaries).
narrative_ontology:constraint_victim(performance_legitimacy__qualitative_development_reading, traditional_manufacturing_workers).
narrative_ontology:constraint_victim(performance_legitimacy__qualitative_development_reading, property_dependent_local_governments).
narrative_ontology:constraint_victim(performance_legitimacy__qualitative_development_reading, unsubsidized_private_firms).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the doctrinal standard for what counts as successful development through party documents and five-year plans, defines 'high-quality development', and controls the promotion criteria of local officials. It can re-weight the criteria among growth, innovation, security, and livelihood delivery without leaving the arrangement, and it collects the legitimacy that the performance record is supposed to generate.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, central_policy_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Government guidance funds and their managers receive capital commitments from banks, local governments, and state firms, hold equity in priority-sector companies, and capture management economics, priority deal flow, and control rights. They are the vehicle that converts directed credit and subsidies into holdings, and they can shift allocation across sectors far more freely than the firms or workers who depend on them.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, state_innovation_funds, beneficiary,
    institutional, generational, mobile, national).

% Semiconductor, electric vehicle, battery, and advanced equipment firms receive tax breaks, below-market land, directed credit, and procurement preference because they are designated strategic. They sell into domestic and export markets and are the visible output of the upgrading program, but their access to state support is discretionary and revocable, so they remain aligned with policy priorities.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, high_tech_manufacturers, beneficiary,
    powerful, biographical, constrained, global).

% Venture funds, brokers, and corporate advisors earn fees from the listing, merger, and exit activity that the policy promotes. Their gains depend on the state keeping capital-market channels open for priority sectors, and they can move to other markets or sectors if the policy emphasis shifts.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, venture_capital_and_ma_intermediaries, beneficiary,
    organized, biographical, mobile, national).

% Workers in low-margin export manufacturing, textiles, and legacy heavy industry face consolidation, relocation, and capacity cuts justified as clearing backward capacity. They lose jobs and wage growth while the credit and land that sustained their employers are redirected. Relocation requires household registration changes, retraining, and leaving family networks, and independent representation is not permitted.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, traditional_manufacturing_workers, payer,
    powerless, biographical, trapped, regional).

% Local governments that financed themselves through land sales and property-linked fees face shrinking revenue as the property sector is constrained and debt limits tighten. They carry existing infrastructure debt, are now evaluated on innovation and green indicators rather than GDP alone, and must compete for central transfers and policy designations. They can adapt by building industrial parks, but they cannot exit the fiscal structure that makes them pay.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, property_dependent_local_governments, payer,
    organized, generational, constrained, regional).

% Private firms outside priority sectors, including platform companies, education providers, and consumer services, face tighter regulation, scarcer credit, and political pressure to align with state priorities. They generate employment and tax revenue but do not receive the subsidies and land reserved for strategic sectors. Their options are to conform, shrink, or move capital abroad under restrictions.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, unsubsidized_private_firms, payer,
    moderate, biographical, constrained, national).

% Independent unions, labor NGOs, and worker advocacy groups would represent the workers who bear the consolidation costs, but independent organizing is not permitted and they are not in the room where upgrading priorities are set. The official union federation sits inside the policy apparatus rather than speaking independently for affected workers.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, worker_representative_organizations, excluded,
    moderate, biographical, trapped, national).

% Economists in universities, international institutions, and research institutes measure total factor productivity, credit allocation, and the returns to industrial policy. They dispute whether the upgrading program raises productivity or mainly reallocates rents, and while they can publish outside the domestic policy apparatus, they do not set the doctrinal criteria.
narrative_ontology:constraint_stakeholder(performance_legitimacy__qualitative_development_reading, macroeconomic_policy_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(performance_legitimacy__qualitative_development_reading, state_innovation_funds).
narrative_ontology:fixing_cost_class(performance_legitimacy__qualitative_development_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates industrial upgrading under sectoral uncertainty: it funds long-horizon research, standards, and capital equipment that no single firm would finance alone, redirects credit away from a property bubble, internalizes pollution and energy externalities, and gives officials a shared criterion for what to build next.
% TRANSFER_FUNCTION: Moves bank credit, land, tax expenditure, subsidies, and promotion prospects from households, property-dependent local governments, and traditional or non-priority firms toward strategic-sector manufacturers and the state innovation funds that hold them. It also moves risk from the firms to the fiscal and banking system.
% ABSENT_VOICES: Independent worker organizations, homeowners exposed to unfinished housing, migrant workers who cannot follow the subsidized jobs, and citizens who would trade upgrading for immediate consumption or cleaner air now. They are excluded from doctrinal setting; the official union and consultative bodies sit inside the policy apparatus.
% DISAPPEARANCE_RATIONALE: If the qualitative criterion and its credit direction vanished overnight, bank credit would reprice, local governments would lose their remaining revenue rationale, strategic-sector firms would lose capital and procurement, and the legitimacy claim would fall back on growth rate or livelihood delivery. The industrial structure would reorganize around market-determined returns rather than policy priorities.
% FOUNDING_PROBLEM: The post-2008 growth model relied on property, infrastructure debt, and low-margin export manufacturing: returns were falling, indebtedness was rising, pollution was severe, and key technologies were imported. The arrangement was built to shift the economy from factor accumulation to innovation-driven, sustainable growth without political liberalization.
% FOUNDING_PROBLEM_CORROBORATION: The central authority attests that the problem is live and being solved, citing patent counts, electric-vehicle and battery exports, and renewable capacity. Independent economists outside the beneficiary set corroborate that technological upgrading occurred but dispute that productivity growth followed, pointing to weak total factor productivity and rising debt. Laid-off workers and fiscally stressed local governments attest that the transition's costs are live while the promised benefits arrive later. No independent worker organization corroborates the claim that the transition serves those who bear its costs.
narrative_ontology:disappearance_verdict(performance_legitimacy__qualitative_development_reading, world_rearranges).
narrative_ontology:founding_problem_status(performance_legitimacy__qualitative_development_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(performance_legitimacy__qualitative_development_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(performance_legitimacy__qualitative_development_reading, 'none', 1).
narrative_ontology:epsilon_provenance(performance_legitimacy__qualitative_development_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(performance_legitimacy__qualitative_development_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(performance_legitimacy__qualitative_development_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(performance_legitimacy__qualitative_development_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 rather than at a purer-extraction level because the arrangement does deliver a coordination function: it financed renewable capacity, electric-vehicle and battery supply chains, and semiconductor capacity that markets alone would have underprovided under capital controls. It is authored well above a coordination-cost floor because the transfer is not priced by the people who pay it: credit is administered, land is allocated below market, and the workers who lose jobs in consolidated sectors are not party to the decision. Suppression is 0.60: independent worker organizing and public contestation of the development criterion are not permitted, though local governments and private firms retain bargaining channels. Theater is 0.40: the 'high-quality' criterion is real in evaluation rubrics but coexists with continued GDP targets, repeated relabeling of ordinary investment as new quality productive forces, and a gap between announced green goals and continued coal permitting. Accessibility collapse is 0.55: alternatives exist (private capital movement, local adaptation, consumption-led proposals) but are politically foreclosed rather than physically absent. Resistance is 0.45: local governments still dependent on land revenue, workers facing consolidation, and private firms outside the priority list all push back, but without organized voice. The measurement grid is shared across metrics so every metric is authored at every examined time point; the interval indexes 2013 (t=0) to 2025 (t=12).
 *
 * PERSPECTIVAL GAP:
 *   From the central authority's seat the arrangement reads as successful coordination: a doctrine that named the property-and-export model's limits before they became a crisis and redirected investment toward productive capability. From the workers' seat it reads as a cost transfer with no voice, since their employers are consolidated in the name of quality while the credit that sustained them moves to sectors they cannot enter. From the local-government seat it reads as a fiscal squeeze combined with an evaluation criterion they cannot control. From the innovation funds' seat it reads as an allocation mechanism they administer and profit from. The engine computes these divergences from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats sit near the beneficiary end of d: the central authority sets the criterion and collects legitimacy; the innovation funds receive capital commitments, control rights, and management economics; strategic manufacturers receive subsidized credit, land, and procurement; venture and M&A intermediaries earn fees from the exit activity the policy creates. Victim seats sit near the target end: traditional manufacturing workers are trapped by household registration, age, and the absence of independent representation, making them closest to unmitigated exposure; private firms outside the priority list are constrained rather than trapped because capital and talent can still move; property-dependent local governments are constrained by debt and the fiscal system but retain bargaining channels. Worker representatives are excluded from the conversation that sets priorities, which is why the excluded seat is the representative organization rather than the workers themselves.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is marked contested rather than dead. The problem the arrangement was built to solve (diminishing returns to property and infrastructure investment, technology dependence, pollution) is not gone, and independent evidence attests real capability gains. But the arrangement also shows the mandatrophy signature: a criterion increasingly invoked to justify continued administrative allocation of capital, with a rising theater ratio and a beneficiary set concentrated among the seats that administer the allocation. The claim/metric split is deliberate: tangled_rope is claimed while the authored theater and extractiveness may push the engine toward a more extractive classification for some seats. If the worker seat computes as a full target while the authority seat computes as a beneficiary, that divergence is the measurement the corpus exists to take, not an error to reconcile.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the contest among the performance-legitimacy readings sit: in who benefits, in how much the arrangement extracts, or in what counts as evidence?',
    'Author the sibling readings (quantitative_growth_reading, techno_nationalist_reading, livelihood_security_reading) as separate epsilon-invariant stories and compare their beneficiary/victim sets and extractiveness. If beneficiary sets differ while epsilon is stable, the kernel contest is distributive; if epsilon moves, the readings disagree about how extractive the same referent is.',
    'If the readings differ mainly in beneficiary structure, the classification of any single reading is a claim about distribution rather than about the kernel''s overall extractiveness. If epsilon differs across readings of the same referent, the corpus records a genuine disagreement about the arrangement rather than a measurement artifact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of the performance_legitimacy kernel (qualitative_development_reading); siblings would relocate legitimacy to growth rate, technological self-sufficiency, or livelihood delivery.').

omega_variable(
    quality_measurement_observable,
    'Is ''high-quality development'' measured by productivity and environmental indicators, or by the political credit that officials and firms receive for being designated high-quality?',
    'Compare provincial evaluation rubrics and promotion outcomes against independent total factor productivity and emissions data. Divergence between the two establishes which observable actually governs.',
    'If political credit dominates, the theater ratio is higher than authored and the coordination function is thinner; if indicator-based evaluation dominates, the coordination function is genuine and extractiveness is better attributed to industrial-policy risk-taking.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(quality_measurement_observable, empirical, 'Whether the qualitative criterion operates as a real performance test or as a relabeling of directed allocation.').

omega_variable(
    subsidy_capture_vs_public_good,
    'How much of the directed credit, land, and tax expenditure funds genuine public-good innovation rather than rent capture by the funds and their portfolio firms?',
    'Audit-level data on guidance-fund returns, failure rates among subsidized firms, and the social return of financed research versus the returns to fund managers and connected investors.',
    'High capture would move the reading''s classification toward pure extraction and support the victim seats'' account; high public-good return would move it toward coordination and support the authority''s account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(subsidy_capture_vs_public_good, empirical, 'Whether the upgrading transfer finances innovation or rents.').

omega_variable(
    legitimacy_belief_vs_coercion,
    'Does acceptance of the qualitative development criterion come from belief that it delivers welfare, or from the coercive capacity that forecloses public dissent?',
    'Survey experiments plus the post-relaxation trajectory: if criticism of the criterion rises quickly when enforcement weakens, the suppression term carries the compliance; if it persists, the belief is genuine.',
    'If coercion dominates, suppression is the load-bearing property and the reading''s legitimacy claim is thinner than it appears; if belief dominates, the trade-off between upgrading and livelihood delivery is the real contest.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legitimacy_belief_vs_coercion, conceptual, 'Whether the reading''s legitimacy is believed or enforced.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(performance_legitimacy__qualitative_development_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perf_tr_t0, performance_legitimacy__qualitative_development_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(perf_tr_t2, performance_legitimacy__qualitative_development_reading, theater_ratio, 2, 0.25).
narrative_ontology:measurement(perf_tr_t4, performance_legitimacy__qualitative_development_reading, theater_ratio, 4, 0.28).
narrative_ontology:measurement(perf_tr_t6, performance_legitimacy__qualitative_development_reading, theater_ratio, 6, 0.31).
narrative_ontology:measurement(perf_tr_t8, performance_legitimacy__qualitative_development_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(perf_tr_t10, performance_legitimacy__qualitative_development_reading, theater_ratio, 10, 0.37).
narrative_ontology:measurement(perf_tr_t12, performance_legitimacy__qualitative_development_reading, theater_ratio, 12, 0.4).

% Extraction over time
narrative_ontology:measurement(perf_be_t0, performance_legitimacy__qualitative_development_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(perf_be_t2, performance_legitimacy__qualitative_development_reading, base_extractiveness, 2, 0.46).
narrative_ontology:measurement(perf_be_t4, performance_legitimacy__qualitative_development_reading, base_extractiveness, 4, 0.49).
narrative_ontology:measurement(perf_be_t6, performance_legitimacy__qualitative_development_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(perf_be_t8, performance_legitimacy__qualitative_development_reading, base_extractiveness, 8, 0.54).
narrative_ontology:measurement(perf_be_t10, performance_legitimacy__qualitative_development_reading, base_extractiveness, 10, 0.56).
narrative_ontology:measurement(perf_be_t12, performance_legitimacy__qualitative_development_reading, base_extractiveness, 12, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(perf_su_t0, performance_legitimacy__qualitative_development_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(perf_su_t2, performance_legitimacy__qualitative_development_reading, suppression_requirement, 2, 0.38).
narrative_ontology:measurement(perf_su_t4, performance_legitimacy__qualitative_development_reading, suppression_requirement, 4, 0.43).
narrative_ontology:measurement(perf_su_t6, performance_legitimacy__qualitative_development_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(perf_su_t8, performance_legitimacy__qualitative_development_reading, suppression_requirement, 8, 0.53).
narrative_ontology:measurement(perf_su_t10, performance_legitimacy__qualitative_development_reading, suppression_requirement, 10, 0.57).
narrative_ontology:measurement(perf_su_t12, performance_legitimacy__qualitative_development_reading, suppression_requirement, 12, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(performance_legitimacy__qualitative_development_reading, resource_allocation).
narrative_ontology:affects_constraint(performance_legitimacy__qualitative_development_reading, quantitative_growth_reading).
narrative_ontology:affects_constraint(performance_legitimacy__qualitative_development_reading, techno_nationalist_reading).
narrative_ontology:affects_constraint(performance_legitimacy__qualitative_development_reading, livelihood_security_reading).

% DUAL FORMULATION NOTE:
% Constraint family: performance_legitimacy. This story is the qualitative_development_reading; the siblings read the same commitment as legitimation by growth rate (quantitative_growth_reading), technological self-sufficiency (techno_nationalist_reading), and livelihood delivery (livelihood_security_reading). The readings share a referent but not an epsilon: this one relocates the beneficiary set toward the innovation ecosystem and the victim set toward traditional manufacturing and property-dependent local governments.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
