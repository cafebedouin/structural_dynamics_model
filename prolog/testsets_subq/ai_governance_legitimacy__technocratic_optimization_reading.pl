% ============================================================================
% CONSTRAINT STORY: ai_governance_legitimacy__technocratic_optimization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_governance_legitimacy__technocratic_optimization_reading, []).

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
 *   constraint_id: ai_governance_legitimacy__technocratic_optimization_reading
 *   human_readable: Technocratic Optimization Legitimacy Frame for AI Governance
 *   domain: theological ethics / technology governance / political theology
 *
 * SUMMARY:
 *   This constraint is the technocratic_optimization_reading of the
 *   ai_governance_legitimacy kernel: the claim that AI governance is
 *   legitimate insofar as it maximizes aggregate welfare, efficiency, and
 *   innovation; that ethical constraints are secondary optimization
 *   parameters; that authority belongs to technical expertise and
 *   demonstrated performance; and that the encyclical's principles are
 *   aspirational values to be balanced against feasibility and growth. The
 *   reading is not a strawman: it coordinates real work (benchmarks, safety
 *   evaluation, investment decisions) and its beneficiaries include ordinary
 *   users. But the arrangement it legitimates also concentrates returns in
 *   firms and investors, externalizes costs onto displaced workers, digitally
 *   underserved communities, and algorithmically profiled populations, and
 *   depends on active enforcement through market power, regulatory capture,
 *   and expert gatekeeping. The manifest's expected delta proposes rope with
 *   moderate epsilon; authored independently, the beneficiary/victim
 *   asymmetry plus active enforcement is the tangled_rope signature, and that
 *   is the claim authored here. Metrics are authored descriptively and are
 *   not tuned to the claim: epsilon 0.38, suppression 0.55, theater 0.45 at
 *   the interval end.
 *
 * KEY AGENTS:
 *   - ai_tech_firms: primary beneficiary (institutional / arbitrage) - collects the returns and shapes the standards
 *   - technical_expert_bodies: agenda setter (organized / identity_locked) - certifies performance and defines the welfare metrics
 *   - frontier_ai_regulators: agenda setter with beneficiary entanglement (institutional / constrained) - administers oversight while depending on the regulated
 *   - displaced_workers: primary target (powerless / constrained) - bears the labor-market costs
 *   - digitally_underserved_communities: target (powerless / trapped) - excluded from benefits, exposed to costs
 *   - algorithmically_profiled_populations: target (powerless / constrained) - sorted by systems they cannot inspect
 *   - magisterial_teaching_authority: excluded voice (institutional / constrained) - admitted only as aspirational values
 *   - theological_ethicists: analytical observer (analytical / analytical) - sees the full legitimacy structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_governance_legitimacy__technocratic_optimization_reading, 0.38).
domain_priors:suppression_score(ai_governance_legitimacy__technocratic_optimization_reading, 0.55).
domain_priors:theater_ratio(ai_governance_legitimacy__technocratic_optimization_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__technocratic_optimization_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__technocratic_optimization_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_governance_legitimacy__technocratic_optimization_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_governance_legitimacy__technocratic_optimization_reading, tangled_rope).
narrative_ontology:human_readable(ai_governance_legitimacy__technocratic_optimization_reading, "Technocratic Optimization Legitimacy Frame for AI Governance").
narrative_ontology:topic_domain(ai_governance_legitimacy__technocratic_optimization_reading, "theological ethics / technology governance / political theology").

domain_priors:requires_active_enforcement(ai_governance_legitimacy__technocratic_optimization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_governance_legitimacy__technocratic_optimization_reading, '5a3c816f-ae24-475e-8797-cfd6abf08549').
narrative_ontology:cs_kernel_codification('5a3c816f-ae24-475e-8797-cfd6abf08549', formalized).
narrative_ontology:cs_authority_grounding('5a3c816f-ae24-475e-8797-cfd6abf08549', expertise).
narrative_ontology:cs_interpretation_layer_present('5a3c816f-ae24-475e-8797-cfd6abf08549').
narrative_ontology:cs_reading_relation('5a3c816f-ae24-475e-8797-cfd6abf08549', ai_governance_legitimacy__magisterial_subsidiarity_reading, influences).
narrative_ontology:cs_reading_relation('5a3c816f-ae24-475e-8797-cfd6abf08549', ai_governance_legitimacy__democratic_pluralist_reading, coexists_with).
narrative_ontology:cs_reading_relation('5a3c816f-ae24-475e-8797-cfd6abf08549', ai_governance_legitimacy__market_libertarian_reading, coexists_with).
narrative_ontology:cs_axiom('5a3c816f-ae24-475e-8797-cfd6abf08549', foundational, aggregate_welfare_is_legitimacy_criterion).
narrative_ontology:cs_axiom_status(aggregate_welfare_is_legitimacy_criterion, holdable).
narrative_ontology:cs_axiom_grounding('5a3c816f-ae24-475e-8797-cfd6abf08549', aggregate_welfare_is_legitimacy_criterion, instrumental).
narrative_ontology:cs_axiom('5a3c816f-ae24-475e-8797-cfd6abf08549', foundational, technical_expertise_holds_interpretive_authority).
narrative_ontology:cs_axiom_status(technical_expertise_holds_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('5a3c816f-ae24-475e-8797-cfd6abf08549', technical_expertise_holds_interpretive_authority, conventional).
narrative_ontology:cs_axiom('5a3c816f-ae24-475e-8797-cfd6abf08549', secondary, ethical_constraints_are_secondary_parameters).
narrative_ontology:cs_axiom_status(ethical_constraints_are_secondary_parameters, holdable).
narrative_ontology:cs_axiom_grounding('5a3c816f-ae24-475e-8797-cfd6abf08549', ethical_constraints_are_secondary_parameters, instrumental).
narrative_ontology:cs_reference_frame('5a3c816f-ae24-475e-8797-cfd6abf08549', welfare_optimization_legitimacy).
narrative_ontology:cs_drift_state('5a3c816f-ae24-475e-8797-cfd6abf08549', contemporary_generative_ai_concentration, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('5a3c816f-ae24-475e-8797-cfd6abf08549', '').
narrative_ontology:cs_kernel_id(ai_governance_legitimacy__technocratic_optimization_reading, ai_governance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__technocratic_optimization_reading, ai_tech_firms).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__technocratic_optimization_reading, ai_investors).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__technocratic_optimization_reading, high_skill_ai_workers).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__technocratic_optimization_reading, early_adopters).
narrative_ontology:constraint_victim(ai_governance_legitimacy__technocratic_optimization_reading, displaced_workers).
narrative_ontology:constraint_victim(ai_governance_legitimacy__technocratic_optimization_reading, digitally_underserved_communities).
narrative_ontology:constraint_victim(ai_governance_legitimacy__technocratic_optimization_reading, algorithmically_profiled_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__technocratic_optimization_reading, frontier_ai_regulators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% They design the benchmarks, evaluation suites, and performance certifications that define what counts as a good AI system, and they staff the standards committees and expert panels that regulators and firms both defer to. Their standing rests on demonstrated competence, and that competence is defined inside the optimization frame: an expert who argued that welfare maximization is the wrong criterion would be speaking against the basis of their own seat. Leaving would mean abandoning the professional identity through which they hold authority.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, technical_expert_bodies, agenda_setter,
    organized, generational, identity_locked, global).

% They build and deploy the systems, shape the technical standards, and collect the returns that the welfare framing legitimates. They can relocate, forum-shop, and litigate across jurisdictions, so no single regulator fully governs them. Their public justification is that they deliver aggregate welfare through innovation; their critics note that they participate in choosing the metrics by which that claim is tested.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, ai_tech_firms, beneficiary,
    institutional, generational, arbitrage, global).

% They supply capital expecting returns from AI deployment and press for governance that treats growth as the primary objective. Capital moves across sectors and borders faster than any regulator can follow. Their support for the arrangement is conditional on measured returns, which gives them leverage over firms and, indirectly, over the agencies that depend on a favorable investment climate.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, ai_investors, beneficiary,
    powerful, biographical, arbitrage, global).

% Researchers and engineers command wage premiums and professional standing because their skills are scarce and certified by the same expert bodies that set the standards. They benefit from the arrangement and are also exposed to it: the automation they build can displace their own tasks. Many of them hold ethical reservations that the frame treats as secondary parameters, and their mobility depends on a market that keeps valuing their credentials.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, high_skill_ai_workers, beneficiary,
    moderate, biographical, mobile, global).

% Consumers and organizations adopt AI tools early and receive real, diffuse benefits: cheaper services, faster analysis, new capabilities. They are not organized as a class, they have limited visibility into how the systems work, and their main recourse is switching to a competing product. Their welfare is the stated justification for the arrangement, but they set none of its terms.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, early_adopters, beneficiary,
    moderate, biographical, mobile, global).

% They administer oversight with far less technical capacity and information than the firms they oversee, depend on industry-provided evaluations, and work inside career structures that reward cooperation with the regulated. They can impose conditions and fines in principle, but enforcement depends on the cooperation and expertise of the parties whose conduct they are supposed to constrain.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, frontier_ai_regulators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(ai_governance_legitimacy__technocratic_optimization_reading, frontier_ai_regulators, beneficiary).

% People whose tasks are automated, or whose employers reorganize around AI systems, bear costs that are counted at the aggregate level as offsetting entries. Retraining programs and unemployment insurance exist but are slow, partial, and often require mobility they do not have. They did not consent to the arrangement and have almost no voice in setting the welfare function that is said to justify it.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, displaced_workers, payer,
    powerless, biographical, constrained, national).

% Communities without reliable connectivity, hardware, or electricity are excluded from the benefits the aggregate welfare story counts, while the data economy built on AI systems reaches them first as surveillance or as opaque pricing. They have no representation in the expert bodies, and the metrics that legitimize the arrangement do not measure what they lack. Aggregate measures can rise while their lived conditions stagnate.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, digitally_underserved_communities, payer,
    powerless, generational, trapped, regional).

% People sorted by automated systems in credit, hiring, policing, housing, and benefits face decisions they cannot inspect and can contest only through slow, resource-intensive processes. The optimization frame treats model accuracy as the relevant question, while the people affected experience the classifications as constraints on their lives. Their data is the raw material of the systems, and they receive none of the returns.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, algorithmically_profiled_populations, payer,
    powerless, biographical, constrained, national).

% The Church's teaching authority, whose principles the reading admits only as aspirational values to be balanced against feasibility, is institutionally present but not admitted as an authority over AI governance. It can speak, publish, and persuade, but the arrangement's decision procedures do not include it, and its claims must be translated into cost-benefit language before they can be heard. It cannot abandon its mission, and it cannot compel the institutions that ignore it.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, magisterial_teaching_authority, excluded,
    institutional, generational, constrained, global).

% Labor organizations, digital rights groups, and community advocates press for participation, distributional accounting, and precautionary limits. They are admitted to consultation processes but not to decision-making, and their technical capacity is small relative to the firms and expert bodies. Their exclusion is not a formal ban; it follows structurally from a frame in which legitimacy is measured by aggregate outcomes whose measurement they do not control.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, civil_society_advocates, excluded,
    organized, biographical, constrained, national).

% Scholars who analyze the legitimacy structure from outside the optimization apparatus, comparing its implicit anthropology and its distribution of authority with the traditions it demotes. They neither collect the returns nor bear the costs directly, but they can see the whole arrangement: the welfare function, the expert gatekeeping, the excluded voices, and the way ethical constraints are converted into parameters. Their judgments are advisory at best.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__technocratic_optimization_reading, theological_ethicists, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_governance_legitimacy__technocratic_optimization_reading, ai_tech_firms).
narrative_ontology:fixing_cost_class(ai_governance_legitimacy__technocratic_optimization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared decision criterion (aggregate welfare, efficiency, innovation) plus a certification apparatus (benchmarks, expert review, performance evidence) that lets firms, investors, regulators, and the public make and justify AI development decisions without case-by-case political contestation, and coordinates safety practice through standardized evaluation.
% TRANSFER_FUNCTION: Moves economic returns from diffuse users, workers, and affected communities to AI firms and their investors; moves interpretive authority from democratic bodies and religious teaching to technical experts; and moves risk from the developers who profit from systems to the people exposed to them.
% ABSENT_VOICES: The people who would object are largely outside the room: communities without digital infrastructure, people subject to opaque algorithmic decisions, labor organizations, the Magisterium (admitted only as aspirational values), and future generations. They would argue that the welfare function's inputs are selected by the parties who benefit from its outputs, and that dignity is not a parameter to be balanced.
% DISAPPEARANCE_RATIONALE: If the optimization-legitimacy frame vanished overnight, the benchmarks, performance certifications, regulatory justifications, and investment theses that coordinate AI development would lose their common yardstick. Governance would reorganize around competing authority claims (deliberative, magisterial, market), and deployment decisions would need a different vocabulary of justification. The technical coordination would not disappear, but it would have to be rebuilt on another basis.
% FOUNDING_PROBLEM: How to govern a powerful, fast-moving, general-purpose technology under deep uncertainty without either paralyzing beneficial innovation or granting unaccountable control to whoever holds the relevant expertise.
% FOUNDING_PROBLEM_CORROBORATION: AI firms and expert bodies attest that the innovation-enabling problem is still live and that optimization is the only workable criterion. Outside the beneficiary set, labor economists and competition authorities document that distributional concentration, not innovation capacity, has become the binding problem, and the Magisterium attests a distinct founding problem (dignity and the common good) that the optimization frame never addressed. No party outside the beneficiaries attests that the original problem remains the binding one.
narrative_ontology:disappearance_verdict(ai_governance_legitimacy__technocratic_optimization_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_governance_legitimacy__technocratic_optimization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_governance_legitimacy__technocratic_optimization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_governance_legitimacy__technocratic_optimization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_governance_legitimacy__technocratic_optimization_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_governance_legitimacy__technocratic_optimization_reading_tests).
:- end_tests(ai_governance_legitimacy__technocratic_optimization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.38 at interval end) rather than high because the optimization frame delivers genuine broad benefits (cheap capabilities, scientific and medical gains, coordination of safety work) while concentrating returns and externalizing costs; the extraction is real but not total. Suppression (0.55) is not coercion in the ordinary sense: it operates through expert consensus, information asymmetry, and the dependence of regulators on the regulated, which close alternatives without banning them. Theater (0.45, rising from 0.20) tracks the growth of ethics review, safety commitments, and impact statements whose function becomes increasingly legitimatory rather than constraining. Accessibility collapse (0.45) is partial because the sibling readings remain articulated alternatives. Resistance (0.55) is real but fragmented: labor, civil society, and religious authority resist without a shared alternative. The interval (0-30) indexes the consolidation period, from the voluntary-principles era to the contemporary formal-compliance era; all three metrics are authored on one shared grid (0, 6, 12, 18, 24, 30) and suppression_requirement is tracked because the interval covers a genuine change in enforcement capacity.
 *
 * PERSPECTIVAL GAP:
 *   From the firm and expert seats the arrangement is coordination: shared metrics, safety evaluation, and a common yardstick for deployment. From the displaced worker or the profiled person's seat the same arrangement is an apparatus that decides their fate using measures they do not control and cannot contest. From the magisterial seat it is a demotion of authority to advisory status. The engine computes per-seat classifications from the structural data; the divergence is the point, not a defect.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries have low d: firms and investors collect returns and hold arbitrage-grade exit; high-skill workers and early adopters benefit with mobile exit. Targets have high d: displaced workers, underserved communities, and profiled populations bear costs with constrained or trapped exit, and the trapped community sits nearest the full-target end. The expert bodies are a mixed seat: they benefit from the frame's authority but are identity-locked to it, so their d is low yet their exit is not free. Excluded seats (the Magisterium, civil society) are not targets in the beneficiary/victim sense; their cost is loss of interpretive standing, which the exclusion role records rather than the arrays.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the welfare mandate still does the coordinating work it claims or has atrophied into legitimation. It has not atrophied completely: benchmarks and safety evaluation are real functions, which rules out piton. Nor is the coordination story pure cover: the shared metric genuinely coordinates, which rules out snare. The structure is tangled: the same metric that coordinates also licenses the externalization of costs and the concentration of returns. The mandatrophy risk is directional: if the coordination function continues to shrink relative to the legitimatory function (theater rising, epsilon rising), the constraint drifts toward snare; if enforcement capacity decays while the rhetoric remains, toward piton. The measurement series documents the first drift.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of ai_governance_legitimacy holds authority, and what would a sibling reading change structurally?',
    'Cross-reading comparison: each sibling constraint authors its own epsilon over the same referent; the contest is resolved institutionally (which body''s interpretation is accepted), not by measurement.',
    'If the magisterial or democratic reading were adopted, the locus of interpretive authority would move, the excluded seats would become agenda setters, and the directionality of the expert bodies would invert.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer-structure uncertainty: this is one reading of a contested kernel with three sibling readings.').

omega_variable(
    welfare_metric_distribution_neutrality,
    'Does aggregate welfare maximization distribute gains and harms neutrally, or does it systematically weight measurable gains over diffuse harms?',
    'Distributional accounting under alternative aggregation rules (prioritarian or capability-weighted), comparing AI-era gains to firms, investors, workers, and consumers with harms to displaced workers, underserved communities, and profiled populations.',
    'If non-neutral, the legitimacy claim covertly selects its beneficiaries and the constraint is more extractive than the authored epsilon; if neutral, the coordination reading is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_metric_distribution_neutrality, empirical, 'Whether the welfare criterion is distribution-neutral.').

omega_variable(
    expertise_versus_capture,
    'Is the authority of technical expert bodies genuine epistemic authority, or regulatory capture in epistemic dress?',
    'Revolving-door data, funding composition, and comparison of expert recommendations against independent assessments of the same questions.',
    'If capture dominates, suppression is understated and the expert seat shifts from agenda setter toward beneficiary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(expertise_versus_capture, empirical, 'Whether expert authority is epistemic or captured.').

omega_variable(
    dignity_constraint_stability,
    'Can dignity survive as a side constraint on optimization, or does the optimization dynamic erode side constraints over time?',
    'Track whether dignity constraints actually bind when they conflict with measurable welfare gains, across cases where the cost of binding is high.',
    'If side constraints erode, the reading collapses into pure optimization and its ethical reserve is theater; if they bind, the reading is a genuine hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dignity_constraint_stability, conceptual, 'Stability of dignity as a constraint rather than a target.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_governance_legitimacy__technocratic_optimization_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_g_tr_t0, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ai_g_tr_t6, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(ai_g_tr_t12, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(ai_g_tr_t18, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(ai_g_tr_t24, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(ai_g_tr_t30, ai_governance_legitimacy__technocratic_optimization_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_g_be_t0, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(ai_g_be_t6, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 6, 0.26).
narrative_ontology:measurement(ai_g_be_t12, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 12, 0.3).
narrative_ontology:measurement(ai_g_be_t18, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 18, 0.33).
narrative_ontology:measurement(ai_g_be_t24, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 24, 0.36).
narrative_ontology:measurement(ai_g_be_t30, ai_governance_legitimacy__technocratic_optimization_reading, base_extractiveness, 30, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(ai_g_su_t0, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(ai_g_su_t6, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(ai_g_su_t12, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 12, 0.43).
narrative_ontology:measurement(ai_g_su_t18, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(ai_g_su_t24, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(ai_g_su_t30, ai_governance_legitimacy__technocratic_optimization_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_governance_legitimacy__technocratic_optimization_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_governance_legitimacy__technocratic_optimization_reading, ai_governance_legitimacy__magisterial_subsidiarity_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__technocratic_optimization_reading, ai_governance_legitimacy__democratic_pluralist_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__technocratic_optimization_reading, ai_governance_legitimacy__market_libertarian_reading).

% DUAL FORMULATION NOTE:
% Constraint family ai_governance_legitimacy: four readings of one kernel (technocratic_optimization, magisterial_subsidiarity, democratic_pluralist, market_libertarian). Each reading is a separate constraint with its own epsilon over the same referent; they are linked, not merged. This reading is the operative default against which the others define themselves, so it is authored upstream of the family: its legitimacy conditions shape the rhetorical environment in which the sibling readings must argue.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
