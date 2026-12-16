% ============================================================================
% CONSTRAINT STORY: catastrophe_avoidance_retention__catastrophe_as_necessary_selector
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_avoidance_retention__catastrophe_as_necessary_selector, []).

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
 *   constraint_id: catastrophe_avoidance_retention__catastrophe_as_necessary_selector
 *   human_readable: Catastrophe-Driven Competence Retention in High-Hazard Industry
 *   domain: safety engineering / organizational learning / high-reliability systems
 *
 * SUMMARY:
 *   High-hazard industry maintains the competence to avoid catastrophe
 *   through the catastrophes it survives. Accidents are investigated, causes
 *   assigned, standards revised, liability allocated, insurers repriced, and
 *   the resulting practice diffuses across the sector. Between events the
 *   apparatus continues: drills, assurance audits, safety cases, training.
 *   This reading holds that the peacetime apparatus does not maintain
 *   competence but the appearance of it, and that the actual selection
 *   pressure keeping the industry competent is the chaos, mortality salience,
 *   and organizational trauma of real loss. On this account long
 *   accident-free periods are not evidence of competence but of accumulating
 *   decay, and the sector is structurally vulnerable to the re-emergence of a
 *   hazard class it has stopped remembering.
 *
 * KEY AGENTS:
 *   - incumbent_hazard_operators: agenda-setter and deferral beneficiary (institutional/constrained) - runs the hazard and keeps the savings of running until forced
 *   - post_accident_regulatory_authorities: agenda-setter and mandate beneficiary (institutional/constrained) - authority renews on the events that harm others
 *   - simulation_and_drill_vendors: beneficiary (organized/mobile) - sells the demonstration that peacetime competence is intact
 *   - frontline_hazard_workers: primary target (moderate/constrained) - bears the mortality risk and the least authority to stop
 *   - host_communities: target (powerless/trapped) - absorbs the event and cannot leave
 *   - exposed_public: target (powerless/trapped) - downstream tail risk
 *   - accident_investigators: analytical observer (analytical/analytical) - reconstructs cause from outside the cost flow
 *   - near_miss_learning_researchers: excluded voice (moderate/mobile) - argues competence can be maintained without catastrophe and is not seated at the table
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 0.72).
domain_priors:suppression_score(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 0.62).
domain_priors:theater_ratio(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 0.64).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, extractiveness, 0.72).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 0.64).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, tangled_rope).
narrative_ontology:human_readable(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, "Catastrophe-Driven Competence Retention in High-Hazard Industry").
narrative_ontology:topic_domain(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, "safety engineering / organizational learning / high-reliability systems").

domain_priors:requires_active_enforcement(catastrophe_avoidance_retention__catastrophe_as_necessary_selector).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, '8584ecd1-abd1-409a-bdf6-0138d056c5a6').
narrative_ontology:cs_kernel_codification('8584ecd1-abd1-409a-bdf6-0138d056c5a6', distributed).
narrative_ontology:cs_authority_grounding('8584ecd1-abd1-409a-bdf6-0138d056c5a6', practice).
narrative_ontology:cs_interpretation_layer_present('8584ecd1-abd1-409a-bdf6-0138d056c5a6').
narrative_ontology:cs_reading_relation('8584ecd1-abd1-409a-bdf6-0138d056c5a6', catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, forecloses).
narrative_ontology:cs_reading_relation('8584ecd1-abd1-409a-bdf6-0138d056c5a6', catastrophe_avoidance_retention__hybrid_near_miss_learning, influences).
narrative_ontology:cs_axiom('8584ecd1-abd1-409a-bdf6-0138d056c5a6', foundational, catastrophe_selection_is_non_substitutable).
narrative_ontology:cs_axiom_status(catastrophe_selection_is_non_substitutable, holdable).
narrative_ontology:cs_axiom_grounding('8584ecd1-abd1-409a-bdf6-0138d056c5a6', catastrophe_selection_is_non_substitutable, empirically_contingent).
narrative_ontology:cs_axiom('8584ecd1-abd1-409a-bdf6-0138d056c5a6', foundational, organizational_attention_requires_mortality_salience).
narrative_ontology:cs_axiom_status(organizational_attention_requires_mortality_salience, holdable).
narrative_ontology:cs_axiom_grounding('8584ecd1-abd1-409a-bdf6-0138d056c5a6', organizational_attention_requires_mortality_salience, empirically_contingent).
narrative_ontology:cs_reference_frame('8584ecd1-abd1-409a-bdf6-0138d056c5a6', catastrophe_driven_selection_as_competence_source).
narrative_ontology:cs_drift_state('8584ecd1-abd1-409a-bdf6-0138d056c5a6', contemporary_assurance_based_safety_regulation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8584ecd1-abd1-409a-bdf6-0138d056c5a6', '').
narrative_ontology:cs_kernel_id(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, catastrophe_avoidance_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, incumbent_hazard_operators).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, post_accident_regulatory_authorities).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, simulation_and_drill_vendors).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, frontline_hazard_workers).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, host_communities).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, exposed_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the hazardous facilities and writes the safety case that regulators accept. Justifies the pace of investment by the absence of accidents and by the cost of unproven prevention, and keeps the savings of deferral until an event forces spending, at which point liability, investigation, and remediation land on the firm. Cannot exit the hazard: the assets are long-lived and the workforce is trained to them.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, incumbent_hazard_operators, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, incumbent_hazard_operators, beneficiary).

% Administers the rules governing the industry. Its authority, budget, and standing expand after a catastrophe and contract across long accident-free periods, so the events that harm others are the events that renew its mandate. Is bound to the industry it oversees, and bears public blame when the next event happens on its watch.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, post_accident_regulatory_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, post_accident_regulatory_authorities, beneficiary).

% Sells simulators, drill programs, training curricula, and assurance software that demonstrate peacetime competence. Revenue rises with the industry's need to show that competence is being maintained without accidents. Can move to another regulated sector if this one stops buying.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, simulation_and_drill_vendors, beneficiary,
    organized, biographical, mobile, global).

% Operates and maintains the equipment closest to the hazard. Holds the least authority to stop production, takes the largest mortality risk, and is the first to notice the weak signals that get discounted upstream. Can quit, but the skills are industry-specific and the next employer carries the same hazard.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, frontline_hazard_workers, payer,
    moderate, biographical, constrained, local).

% Lives near the facility and absorbs the consequences of a release: displacement, contamination, bereavement, and a generation of compensation disputes. Has no exit from the geography or the exposure and little voice in operating decisions. The catastrophe is not an event they can hedge.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, host_communities, payer,
    powerless, generational, trapped, local).

% Is downstream of the hazard by accident of location or travel. Gets no share of the production, carries the tail risk, and learns of it after the fact. Exit is possible in principle and meaningless in the short run.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, exposed_public, payer,
    powerless, immediate, trapped, regional).

% Reconstructs what happened, assigns causes, and recommends changes. Reads the system from outside the cost flow: they neither operate the hazard nor absorb it. Their recommendations enter the standards process unevenly and are frequently narrowed before adoption.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, accident_investigators, observer,
    analytical, generational, analytical, national).

% Study weak signals, precursor events, and resilience practices, and argue that competence can be maintained without a catastrophe to teach it. Funded below the level of drill and assurance programs and rarely seated where the safety case is accepted. Their alternative is live in the literature and absent from the agenda.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, near_miss_learning_researchers, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, incumbent_hazard_operators).
narrative_ontology:fixing_cost_class(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Converts rare, expensive failures into shared industry knowledge and enforces the result: investigation establishes cause, regulators encode it into standards, insurers price it, and operators across the sector adopt the practice. The same machinery allocates liability and the authority to demand changes.
% TRANSFER_FUNCTION: Moves catastrophic loss from the parties present when hazard materializes (frontline workers, host communities, the exposed public) into industry practice and into the mandates, budgets, and premiums of the institutions that process accidents. The deferral savings move the other way, to operators who do not invest until forced.
% ABSENT_VOICES: Near-miss and resilience researchers, and the workers' representatives who press for pre-event controls, would say the selector is not the catastrophe but the interpretation of weak signals, and that reliance on catastrophe is a choice rather than a necessity. They are excluded from the table where the safety case is accepted, and funded below the drill and assurance programs that occupy it.
% DISAPPEARANCE_RATIONALE: If the selector vanished overnight, the institutional scaffolding built around it would immediately reorganize: mandatory investigation, liability allocation, insurance pricing, standards revision, and the assurance industry have no other agreed source of safety knowledge and no other agreed basis for regulation. That the world would reorganize does not mean it would become more dangerous; that is precisely what the readings dispute.
% FOUNDING_PROBLEM: Complex hazardous systems fail rarely but catastrophically; before the arrangement, a single failure's lessons died with the operator, and each industry paid the full price to rediscover the same hazard.
% FOUNDING_PROBLEM_CORROBORATION: Operators and post-accident regulators attest the problem is still live and cite each catastrophe as proof. External corroboration is mixed and does not come from the beneficiary set: independent safety scientists document long accident-free periods in aviation and parts of process industry after reporting systems were built, which is evidence against necessity, while investigations repeatedly find that known precursors were not acted on, which is evidence for it. No party outside the beneficiary set attests that catastrophe is necessary.
narrative_ontology:disappearance_verdict(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_avoidance_retention__catastrophe_as_necessary_selector_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_avoidance_retention__catastrophe_as_necessary_selector_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the arrangement, independent of the claimed type. Extractiveness is high (0.72): the arrangement's costs are catastrophic and land on parties who do not set the operating pace, while the savings from deferral accrue to the operators until an event forces spending. Suppression is 0.62: persistence depends on active maintenance (liability regimes, acceptance of assurance-based safety cases, funding asymmetry against weak-signal research, production pace) rather than on participant preference. Theater is 0.64: under this reading most peacetime safety activity demonstrates that competence is intact rather than testing it. Accessibility collapse is moderate (0.55): alternatives such as near-miss programs and high-realism simulation exist and are not institutionally reachable at scale. Resistance is 0.48: safety science actively disputes the necessity claim and workers' representatives press for pre-event controls. The measurement series spans two accident cycles on one shared nine-point grid (0, 5, 10, 15, 20, 25, 30, 35, 40). At t=20 the catastrophe itself is measured: extractiveness spikes (0.82), theater collapses (0.28) as functional response displaces demonstration, and suppression collapses (0.38) as discounted signals surface. The post-event reform window (t=25) shows lower extractiveness and theater; peacetime then rebuilds all three toward the interval end (0.72 / 0.64 / 0.62, matching the base properties). The oscillation is not noise: it is the extraction mechanism itself, since reform is purchased with lives and decays with memory.
 *
 * PERSPECTIVAL GAP:
 *   From the operator's seat this is a working learning system with an expensive but real discipline: the industry does change after events, and no one has demonstrated a cheaper way to make it change. From the community's seat the same arrangement is a license to accumulate hazard until someone else pays for it. The regulator's seat sees necessity where the worker's seat sees neglect. The engine computes each seat's classification from the structural data above; the divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   The operator seat runs the arrangement and keeps the deferral savings, so its directionality sits near the beneficiary end even though it sets the agenda. The post-accident regulator also collects: its authority, budget, and standing expand on the events that harm others, which puts it on the beneficiary side with a constrained exit it cannot use. The simulation and drill vendors collect revenue from the demonstration that peacetime competence is being maintained: full beneficiary. Workers, host communities, and the exposed public bear the mortality and the loss with the least say: full target. Investigators read the structure from outside the cost flow (analytical). Near-miss researchers would contest the necessity claim but are not seated where the safety case is accepted: excluded, not coordinated.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was converting a rare, expensive event into durable shared competence. Whether that problem is dead is the contested point: modern reporting systems, near-miss programs, and simulation have produced long accident-free runs in aviation and parts of process industry, which suggests the problem is solved and the catastrophe-driven arrangement persists on inertia and rent. Under this reading it is not dead: peacetime competence is decay in disguise and the accident-free run is hazard accumulating. The classification prevents mislabeling in both directions: scoring the arrangement as pure coordination would hide that its cost is paid by parties who do not consent and cannot exit, while scoring it as pure extraction would hide the genuine knowledge-diffusion function that investigation and standards perform. The mandate question is left open in the omega set rather than settled by the metrics. The cost of fixing is authored prohibitive: what would have to be bought is a substitute for the selection pressure, and on this reading no expenditure buys it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the catastrophe_avoidance_retention kernel. Would a sibling reading change the constraint''s structure?',
    'Compare with the sibling constraints catastrophe_avoidance_retention__simulation_as_proxy_catastrophe and catastrophe_avoidance_retention__hybrid_near_miss_learning: the disagreement is located at the substitutability of the selection pressure, not at the existence of the learning machinery.',
    'If simulation transfers the selector, the loss attributed to catastrophe-driven retention collapses toward the cost of the drills; if learning is distributed across near-misses and foreign incidents, the necessity claim fails and reliance on catastrophe is a choice sustained by the parties who collect the deferral savings.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'One reading of a contested kernel; the disputed element is whether catastrophe is substitutable as a selector.').

omega_variable(
    selector_naturality,
    'Is catastrophe-driven selection an irreducible feature of learning under uncertainty, or a constructed arrangement maintained by the parties who collect the deferral savings?',
    'Comparative case evidence: sectors that sustained competence across long accident-free periods after building independent reporting systems (commercial aviation, anesthesia) against sectors that changed mainly after disasters (offshore drilling after Macondo, chemical after Bhopal), with the confound that both kinds of sector also had disasters.',
    'If irreducible, the arrangement is natural and the extraction is the price of knowledge; if constructed, its persistence is capture and the extraction is rent. The classification of the arrangement moves accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selector_naturality, conceptual, 'Natural selector versus constructed reliance on catastrophe.').

omega_variable(
    simulation_transfer,
    'Do high-fidelity drills and simulators transfer the competence that this reading says only catastrophes can provide?',
    'Transfer studies: simulator performance against performance in novel real events, skill-decay measurement across peacetime intervals, and comparison of industries with heavy simulation investment against their accident rates.',
    'If transfer is real, this reading''s core claim fails and the drill regime is the load-bearing one; if transfer is illusory, the peacetime decay claim is supported and the theater reading of the assurance industry is correct.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(simulation_transfer, empirical, 'Whether simulation transfers the selector.').

omega_variable(
    accident_record_selection_effects,
    'Does the accident record show that catastrophe is necessary, or only that catastrophes are what gets recorded?',
    'Base-rate analysis of precursor and near-miss events preceding failures, process-safety indicator studies, and examination of industries whose weak-signal systems caught hazards before they materialized.',
    'If the record is selected on the visible, the necessity claim is an artifact of memory and the arrangement''s justification weakens; if precursors were genuinely unactionable without the event, the claim is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(accident_record_selection_effects, empirical, 'Selection effects in the evidence for the selector.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 0, 0.24).
narrative_ontology:measurement(cata_tr_t5, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 5, 0.34).
narrative_ontology:measurement(cata_tr_t10, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 10, 0.46).
narrative_ontology:measurement(cata_tr_t15, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 15, 0.58).
narrative_ontology:measurement(cata_tr_t20, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 20, 0.28).
narrative_ontology:measurement(cata_tr_t25, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 25, 0.36).
narrative_ontology:measurement(cata_tr_t30, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 30, 0.48).
narrative_ontology:measurement(cata_tr_t35, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 35, 0.58).
narrative_ontology:measurement(cata_tr_t40, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, theater_ratio, 40, 0.64).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(cata_be_t5, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 5, 0.52).
narrative_ontology:measurement(cata_be_t10, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 10, 0.6).
narrative_ontology:measurement(cata_be_t15, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 15, 0.68).
narrative_ontology:measurement(cata_be_t20, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 20, 0.82).
narrative_ontology:measurement(cata_be_t25, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 25, 0.48).
narrative_ontology:measurement(cata_be_t30, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 30, 0.58).
narrative_ontology:measurement(cata_be_t35, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 35, 0.66).
narrative_ontology:measurement(cata_be_t40, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, base_extractiveness, 40, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(cata_su_t5, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 5, 0.46).
narrative_ontology:measurement(cata_su_t10, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 10, 0.53).
narrative_ontology:measurement(cata_su_t15, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(cata_su_t20, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(cata_su_t25, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 25, 0.44).
narrative_ontology:measurement(cata_su_t30, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 30, 0.51).
narrative_ontology:measurement(cata_su_t35, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 35, 0.57).
narrative_ontology:measurement(cata_su_t40, catastrophe_avoidance_retention__catastrophe_as_necessary_selector, suppression_requirement, 40, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, enforcement_mechanism).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__catastrophe_as_necessary_selector, catastrophe_avoidance_retention__hybrid_near_miss_learning).

% DUAL FORMULATION NOTE:
% Constraint family for the catastrophe_avoidance_retention kernel: catastrophe_as_necessary_selector (this story), simulation_as_proxy_catastrophe, hybrid_near_miss_learning. The readings share a referent (the safety-learning arrangement) and differ in their loss because they locate competence in different sources: this reading assigns nearly all of it to real events, the simulation reading assigns it to drills, and the hybrid distributes it across near-misses, foreign incidents, and high-realism drills.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
