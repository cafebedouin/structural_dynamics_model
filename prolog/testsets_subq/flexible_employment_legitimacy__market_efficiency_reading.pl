% ============================================================================
% CONSTRAINT STORY: flexible_employment_legitimacy__market_efficiency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_flexible_employment_legitimacy__market_efficiency_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: flexible_employment_legitimacy__market_efficiency_reading
 *   human_readable: Flexible Employment as Legitimate Market-Clearing
 *   domain: economic/social/labor
 *
 * SUMMARY:
 *   This constraint is one reading of the flexible_employment_legitimacy
 *   kernel: the market-efficiency reading. It holds that flexible employment
 *   (gig, on-demand, temporary, and contingent work) is a legitimate
 *   market-clearing mechanism matching heterogeneous labor supply to variable
 *   demand. Under this reading, platform dispatch is neutral coordination,
 *   blue-collar wage convergence is a scarcity signal, and schedule choice
 *   reveals worker autonomy. The referent is the standing flexible-employment
 *   arrangement; extractiveness is assessed here by this reading's own lights
 *   (competitive clearing with search frictions), not averaged with the
 *   sibling readings. The siblings are separate constraints in the same
 *   family: the precarity-extraction reading (the same arrangement as
 *   structural extraction) and the developmental-state reading (the
 *   arrangement as a transitional form requiring state management toward
 *   formalization). The metrics are modest but nonzero: the reading itself
 *   acknowledges search costs, thin-market volatility, and platform
 *   concentration, which is why this is authored as a coordination constraint
 *   with residual cost-bearers rather than as a frictionless ideal.
 *
 * KEY AGENTS:
 *   - platform_operators: matching intermediary and fee collector; sets dispatch and classification rules (institutional / arbitrage)
 *   - flexible_workers_preferring_autonomy: primary intended beneficiary; schedule choice is the autonomy claim (moderate / mobile)
 *   - firms_with_variable_demand: demand-side beneficiary; offloads staffing risk (organized / mobile)
 *   - consumers_of_ondemand_services: service beneficiary; gains availability and price competition (organized / mobile)
 *   - workers_in_thin_markets: residual risk bearer; volatility without bargaining power (powerless / constrained)
 *   - labor_unions_and_worker_centers: organized counter-voice largely outside platform rule-setting (organized / constrained)
 *   - employment_regulators_and_courts: classification authority; can reclassify or mandate standards (institutional / analytical)
 *   - labor_economists_research_community: analytical observers; produce the evidence all sides cite (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(flexible_employment_legitimacy__market_efficiency_reading, 0.28).
domain_priors:suppression_score(flexible_employment_legitimacy__market_efficiency_reading, 0.18).
domain_priors:theater_ratio(flexible_employment_legitimacy__market_efficiency_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__market_efficiency_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__market_efficiency_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__market_efficiency_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__market_efficiency_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(flexible_employment_legitimacy__market_efficiency_reading, rope).
narrative_ontology:human_readable(flexible_employment_legitimacy__market_efficiency_reading, "Flexible Employment as Legitimate Market-Clearing").
narrative_ontology:topic_domain(flexible_employment_legitimacy__market_efficiency_reading, "economic/social/labor").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(flexible_employment_legitimacy__market_efficiency_reading, 'ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56').
narrative_ontology:cs_kernel_codification('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', distributed).
narrative_ontology:cs_authority_grounding('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', expertise).
narrative_ontology:cs_interpretation_layer_present('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56').
narrative_ontology:cs_reading_relation('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', flexible_employment_legitimacy__precarity_extraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', flexible_employment_legitimacy__developmental_state_reading, influences).
narrative_ontology:cs_axiom('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', foundational, mutually_beneficial_matching_clears_labor_markets).
narrative_ontology:cs_axiom_status(mutually_beneficial_matching_clears_labor_markets, holdable).
narrative_ontology:cs_axiom_grounding('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', mutually_beneficial_matching_clears_labor_markets, empirically_contingent).
narrative_ontology:cs_axiom('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', secondary, worker_autonomy_is_revealed_by_schedule_choice).
narrative_ontology:cs_axiom_status(worker_autonomy_is_revealed_by_schedule_choice, holdable).
narrative_ontology:cs_axiom_grounding('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', worker_autonomy_is_revealed_by_schedule_choice, empirically_contingent).
narrative_ontology:cs_reference_frame('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', competitive_matching_equilibrium).
narrative_ontology:cs_drift_state('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', post_platform_consolidation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ef6f98e2-12c9-48c7-b9d1-abc7a0d93e56', '').
narrative_ontology:cs_kernel_id(flexible_employment_legitimacy__market_efficiency_reading, flexible_employment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__market_efficiency_reading, platform_operators).
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__market_efficiency_reading, flexible_workers_preferring_autonomy).
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__market_efficiency_reading, firms_with_variable_demand).
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__market_efficiency_reading, consumers_of_ondemand_services).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__market_efficiency_reading, workers_in_thin_markets).
narrative_ontology:constraint_vindicates(flexible_employment_legitimacy__market_efficiency_reading, competitive_market_clearing_as_allocation_mechanism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the matching system: sets dispatch rules, pay formulas, ratings, and the terms that classify workers as independent contractors. Earns a fee or margin on each match, justified as payment for search, screening, payment handling, and dispute resolution. Can shift operations across jurisdictions and defends its classification choices in court.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(flexible_employment_legitimacy__market_efficiency_reading, platform_operators, beneficiary).

% Uses flexibility to fit paid work around caregiving, study, retirement, or a second income. Chooses when and how much to work, multi-homes across apps or sectors, and values access without a fixed schedule. Forgoes benefits tied to formal employment but keeps the option to stop.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, flexible_workers_preferring_autonomy, beneficiary,
    moderate, biographical, mobile, national).

% Staffs to seasonal or weekly demand without long fixed commitments. Offloads scheduling risk and benefit costs to the intermediary or the worker, and can scale down without layoffs. Can switch between staffing models, platforms, and direct hiring.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, firms_with_variable_demand, beneficiary,
    organized, biographical, mobile, national).

% Gets availability at odd hours and price competition among providers. Bears few direct costs, though service quality and safety depend on the platform's screening. Can switch providers easily.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, consumers_of_ondemand_services, beneficiary,
    organized, biographical, mobile, national).

% Works in places or segments with few alternative employers or platforms. Faces volatile earnings, unpaid waiting time, sudden deactivation, and no bargaining over the pay formula. Exit is constrained by childcare, geography, immigration status, or benefit loss rather than legally barred.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, workers_in_thin_markets, payer,
    powerless, biographical, constrained, national).

% Argue that flexible classification removes bargaining rights, wage floors, and injury coverage. Represent some of these workers in regulatory proceedings and litigation, but sit outside the design of platform terms and have limited formal standing over contractors.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, labor_unions_and_worker_centers, excluded,
    organized, generational, constrained, national).

% Apply classification tests and can reclassify workers, mandate standards, or leave the arrangement intact. Act episodically, jurisdiction by jurisdiction, and depend on complaints and evidence supplied by the other seats. Hold analytical distance from daily operations.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, employment_regulators_and_courts, observer,
    institutional, generational, analytical, national).

% Produces the wage, elasticity, and matching evidence that all seats cite. Holds no direct stake in the outcome but splits into competing schools over monopsony, search frictions, and how to interpret voluntary sorting into flexible work.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__market_efficiency_reading, labor_economists_research_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(flexible_employment_legitimacy__market_efficiency_reading, diffuse).
narrative_ontology:fixing_cost_class(flexible_employment_legitimacy__market_efficiency_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Matches heterogeneous labor supply to variable demand at low transaction cost: workers choose when to work, businesses staff to demand without long fixed commitments, and consumers get timely service. Search, screening, scheduling, and payment are handled by the platform or staffing intermediary.
% TRANSFER_FUNCTION: Moves wages from firms and consumers to workers, matching fees from workers and consumers to the intermediary, and demand risk from firms to workers. It also moves insurance risk: benefits tied to formal employment (health, pension, credit access) are not carried by the intermediary.
% ABSENT_VOICES: Workers in thin markets with no alternative employer, workers who would prefer standard employment but cannot obtain it, and the worker centers representing them are not present where classification rules and pay formulas are set. Unions appear in regulatory proceedings but not in the design of platform terms.
% DISAPPEARANCE_RATIONALE: If flexible employment vanished overnight through mandated reclassification or prohibition, staffing would reorganize: some on-demand services would disappear or become scheduled shifts, consumer prices would rise, firms would hire fixed headcount or automate, and workers who chose flexibility would lose access on their own terms while others would gain employment protections and benefit coverage.
% FOUNDING_PROBLEM: How to match labor supply to fluctuating demand without the fixed-cost, long-duration employment contract that prices out episodic workers and discourages firms from staffing to actual need.
% FOUNDING_PROBLEM_CORROBORATION: Attested by independent labor-market surveys showing substantial heterogeneity in worker preferences for flexible schedules and by matching-friction research from the labor-economics community, which sits outside the benefiting parties. Contested by labor unions and worker centers, which attest that the problem is solved for firms while risk is shifted to workers, and by misclassification findings from regulators and courts. No single source resolves the dispute.
narrative_ontology:disappearance_verdict(flexible_employment_legitimacy__market_efficiency_reading, world_rearranges).
narrative_ontology:founding_problem_status(flexible_employment_legitimacy__market_efficiency_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(flexible_employment_legitimacy__market_efficiency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(flexible_employment_legitimacy__market_efficiency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(flexible_employment_legitimacy__market_efficiency_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(flexible_employment_legitimacy__market_efficiency_reading_tests).
:- end_tests(flexible_employment_legitimacy__market_efficiency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.28 rather than near zero because the reading itself concedes three frictions: matching fees that are not obviously competed to cost in concentrated segments, information asymmetry over effective hourly earnings, and risk transfer (demand volatility and benefit non-portability) from firms to workers. It is not authored higher because the reading's core evidence is real: workers sort into flexible arrangements voluntarily in surveys, entry and exit are frequent, and earnings in thin segments respond to demand. Suppression is 0.18: there is no legal coercion to accept flexible work, multi-homing and employer switching are available, and the main constraint on exit is benefit linkage (health insurance, credit, housing) rather than force. Theater is 0.22 and rising: 'be your own boss' branding coexists with algorithmic direction of when, where, and how fast to work, so part of the flexibility claim is performative even on this reading's account. Accessibility collapse is 0.30: alternatives exist but are bounded by platform concentration in a few segments and by the cost of losing benefits. Resistance is 0.42: unions, worker centers, misclassification litigation, and some regulators actively contest the arrangement. On the receipt surface, this reading holds the surplus is dispersed to workers, consumers, and firms with platform fees competed toward cost, so gain_flow is authored 'diffuse'; the alternative attribution to platform_operators is recorded in the receipt_attribution omega. Fixing cost is authored 'cheap' in the sense that the reading's own remedy is reform (portable benefits, pay transparency, thin-market wage floors, antitrust in matching), not abolition; abolition would be prohibitive and is not what this reading recommends.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. Platform operators sit at the agenda-setting seat and experience themselves as coordinating search and payment; thin-market workers sit at the paying seat and experience the same dispatch as wage volatility and unilateral schedule allocation. Unions are structurally excluded from terms-of-service design but present in regulatory proceedings. Regulators hold classification authority yet act episodically and reactively. Economists hold no stake and can read the same wage series as scarcity or as segmentation. The engine computes these divergences from power and exit data; this reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the seats the reading says gain: workers who choose flexibility, firms that offload staffing risk, consumers who get availability and price competition, and platforms that earn matching fees. Victims are declared for thin-market workers, who bear volatility without bargaining power. Under the derivation, beneficiaries get low directionality (the arrangement subsidizes them), thin-market workers get high directionality (the arrangement extracts from them), and platform operators sit on the beneficiary side as agenda setters with arbitrage-grade exit. No explicit overrides are authored: the structural declarations already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the 'flexibility' mandate still serves the matching function it was built for or has decayed into a justification for cost transfer. This reading claims the function is live: wage convergence, high entry, and revealed worker preference are the evidence. The opposite reading claims the mandate is dead and only the performance remains. The classification separates these by data, not assertion: theater_ratio measurements track the gap between the flexibility claim and algorithmic control, base_extractiveness tracks whether the surplus concentrates, and the receipt fields record where gains land. If theater rises above 0.5 while extraction concentrates on platform operators, the drift detection will move this story toward the inert/atrophied region regardless of the authored claim; the omegas keep the alternative attribution visible rather than forcing it into the reading.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the flexible_employment_legitimacy readings actually sit: in valuation of the same structure, or in structural facts (who bears risk, who captures surplus, whether dispatch is management)?',
    'Compare the three readings'' structural data over the same referent: beneficiary and victim sets, exit options, and receipt attribution. Any component whose extractiveness changes when the reading changes is either reading-indexed valuation or a signal that the kernel must decompose into separate constraints.',
    'If the readings differ only in valuation, they are coexisting readings of one kernel. If they differ on structural facts (whether workers can exit, whether platforms capture the surplus), the kernel decomposes into distinct constraints and the readings stop being alternative descriptions of one arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement across the three readings.').

omega_variable(
    wage_convergence_causal_status,
    'Does blue-collar wage convergence reflect genuine labor scarcity (the market signal this reading relies on), or compositional change, wage compression, and monopsonistic markdowns in concentrated local labor markets?',
    'Panel wage data with task controls; separation of composition from within-job wage growth; estimates of labor supply elasticity and markdowns across concentrated versus competitive local markets.',
    'If convergence is scarcity-driven, the reading''s central claim that flexible matching clears markets is corroborated and extractiveness stays low. If markdowns explain the pattern, extraction is higher and the story moves toward the hybrid region for the seats bearing the markdown.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(wage_convergence_causal_status, empirical, 'Whether wage convergence is a scarcity signal or a market-power artifact.').

omega_variable(
    algorithmic_dispatch_neutrality,
    'Is algorithmic dispatch neutral coordination of supply and demand, or managerial control that unilaterally sets effort, speed, schedule, and pay?',
    'Code and experiment audits of dispatch and wage-setting; comparison of worker outcomes under algorithmic versus human scheduling; legal tests of control indicators.',
    'If dispatch is managerial, the autonomy premise weakens and suppression rises (workers are employees in substance), pulling the platform seats toward the target end. If neutral, the autonomy and market-clearing premises hold.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(algorithmic_dispatch_neutrality, empirical, 'Whether platforms coordinate neutrally or manage unilaterally.').

omega_variable(
    receipt_attribution,
    'Do platform matching fees accrue as competitive compensation for coordination, or as captured rent concentrated in platform operators?',
    'Compare take rates to the marginal cost of matching, screening, and payment processing across competitive and concentrated segments; examine entry and multi-homing on both sides of the market.',
    'If fees are rent, gain_flow should be attributed to platform_operators and the story reads as captured extraction; if fees are competed to cost, the diffuse attribution stands. The receipt is independent of the beneficiary role either way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(receipt_attribution, empirical, 'Whether platform fees are competitive coordination cost or captured rent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(flexible_employment_legitimacy__market_efficiency_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(flex_tr_t0, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(flex_tr_t5, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 5, 0.1).
narrative_ontology:measurement(flex_tr_t10, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 10, 0.12).
narrative_ontology:measurement(flex_tr_t15, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 15, 0.15).
narrative_ontology:measurement(flex_tr_t20, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(flex_tr_t25, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 25, 0.2).
narrative_ontology:measurement(flex_tr_t30, flexible_employment_legitimacy__market_efficiency_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(flex_be_t0, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(flex_be_t5, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 5, 0.2).
narrative_ontology:measurement(flex_be_t10, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(flex_be_t15, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 15, 0.24).
narrative_ontology:measurement(flex_be_t20, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 20, 0.25).
narrative_ontology:measurement(flex_be_t25, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 25, 0.27).
narrative_ontology:measurement(flex_be_t30, flexible_employment_legitimacy__market_efficiency_reading, base_extractiveness, 30, 0.28).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(flexible_employment_legitimacy__market_efficiency_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(flexible_employment_legitimacy__market_efficiency_reading, resource_allocation).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__market_efficiency_reading, flexible_employment_legitimacy__precarity_extraction_reading).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__market_efficiency_reading, flexible_employment_legitimacy__developmental_state_reading).

% DUAL FORMULATION NOTE:
% This story is one of three readings of the flexible_employment_legitimacy kernel (market_efficiency, precarity_extraction, developmental_state). The readings share a referent but not an extractiveness value: this one is authored from the competitive-clearing account, so its extraction is low and its beneficiaries broad; the precarity reading of the same arrangement authors high extraction and a concentrated beneficiary set. They are linked so contamination and comparison propagate across the family rather than being averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
