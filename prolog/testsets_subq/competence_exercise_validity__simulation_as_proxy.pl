% ============================================================================
% CONSTRAINT STORY: competence_exercise_validity__simulation_as_proxy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_validity__simulation_as_proxy, []).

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
 *   constraint_id: competence_exercise_validity__simulation_as_proxy
 *   human_readable: Simulation-as-Proxy Competence Exercise Regime
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   A safety-critical organization uses simulation drills as the standing
 *   proxy for catastrophe experience. Passing scenarios, maintaining a clean
 *   safety record, and satisfying regulators are treated as evidence that
 *   competence is retained. The arrangement genuinely standardizes emergency
 *   roles and creates an auditable record; it also channels workers' time and
 *   tacit knowledge into compliance artifacts while distributing residual
 *   risk to people who never sit at the drill table. Metrics are authored
 *   independently of the claimed type: the claim is that this is a hybrid
 *   coordination and extraction structure, while the scores describe how much
 *   assurance performance has displaced learning.
 *
 * KEY AGENTS:
 *   - Safety regulators: agenda setters (institutional/constrained) who define and audit valid exercise.
 *   - Facility operators: primary beneficiaries (organized/arbitrage) who receive assurance and liability protection.
 *   - Simulation training vendors: beneficiaries (organized/mobile) whose products define passed exercises.
 *   - Frontline operators: primary targets (moderate/constrained) whose time and skill are scored.
 *   - Maintenance technicians: targets (moderate/constrained) whose tacit failure knowledge is weakly represented.
 *   - Public bystanders: residual-risk targets (powerless/trapped) who bear consequences without voice.
 *   - Independent incident investigators: excluded analytical voice (organized/analytical) who see transfer failures after the fact.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_validity__simulation_as_proxy, 0.58).
domain_priors:suppression_score(competence_exercise_validity__simulation_as_proxy, 0.66).
domain_priors:theater_ratio(competence_exercise_validity__simulation_as_proxy, 0.57).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_validity__simulation_as_proxy, extractiveness, 0.58).
narrative_ontology:constraint_metric(competence_exercise_validity__simulation_as_proxy, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(competence_exercise_validity__simulation_as_proxy, theater_ratio, 0.57).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_validity__simulation_as_proxy, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(competence_exercise_validity__simulation_as_proxy, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_validity__simulation_as_proxy, tangled_rope).
narrative_ontology:human_readable(competence_exercise_validity__simulation_as_proxy, "Simulation-as-Proxy Competence Exercise Regime").
narrative_ontology:topic_domain(competence_exercise_validity__simulation_as_proxy, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(competence_exercise_validity__simulation_as_proxy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_validity__simulation_as_proxy, '6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d').
narrative_ontology:cs_kernel_codification('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', formalized).
narrative_ontology:cs_authority_grounding('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', expertise).
narrative_ontology:cs_interpretation_layer_present('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d').
narrative_ontology:cs_reading_relation('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', competence_exercise_validity__real_catastrophe_only, forecloses).
narrative_ontology:cs_reading_relation('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', competence_exercise_validity__continuous_refresh_hybrid, influences).
narrative_ontology:cs_axiom('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', foundational, simulation_metrics_are_valid_competence_evidence).
narrative_ontology:cs_axiom_status(simulation_metrics_are_valid_competence_evidence, holdable).
narrative_ontology:cs_axiom_grounding('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', simulation_metrics_are_valid_competence_evidence, empirically_contingent).
narrative_ontology:cs_axiom('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', secondary, regulatory_compliance_satisfies_exercise_obligation).
narrative_ontology:cs_axiom_status(regulatory_compliance_satisfies_exercise_obligation, holdable).
narrative_ontology:cs_axiom_grounding('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', regulatory_compliance_satisfies_exercise_obligation, conventional).
narrative_ontology:cs_reference_frame('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', simulation_metrics_as_competence_reference).
narrative_ontology:cs_drift_state('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', contemporary_safety_learning_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('6fb45fb7-a6cc-4629-b6a2-ffc4cb68a61d', '').
narrative_ontology:cs_kernel_id(competence_exercise_validity__simulation_as_proxy, competence_exercise_validity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_validity__simulation_as_proxy, facility_operators).
narrative_ontology:constraint_beneficiary(competence_exercise_validity__simulation_as_proxy, simulation_training_vendors).
narrative_ontology:constraint_victim(competence_exercise_validity__simulation_as_proxy, frontline_operators).
narrative_ontology:constraint_victim(competence_exercise_validity__simulation_as_proxy, maintenance_technicians).
narrative_ontology:constraint_victim(competence_exercise_validity__simulation_as_proxy, public_bystanders).
narrative_ontology:constraint_vindicates(competence_exercise_validity__simulation_as_proxy, regulatory_compliance_adequacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and audit the drill requirements that define a passed exercise. They review records, approve scenarios, and can cite facilities for noncompliance. Because real catastrophes are rare, they mostly see simulation reports; their authority rests on the program appearing to prevent events they cannot directly observe.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, safety_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Own and run the facilities whose drill programs are certified. They receive the continuity, insurance, and liability advantages of a documented safety record, and they choose vendors and scenario designs within regulator approval. They can shift investment across sites or jurisdictions more easily than the people who staff the drills.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, facility_operators, beneficiary,
    organized, biographical, arbitrage, national).

% Build drill packages, scoring software, and certification materials. Their products define what counts as a completed exercise, and they sell to both operators and regulators. Their market position depends on metrics that can be audited and compared across sites.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, simulation_training_vendors, beneficiary,
    organized, biographical, mobile, global).

% Staff control rooms and take part in repeated drills, where response times, checklists, and communication are scored. They lose work time to exercises and can be blamed after an incident if they departed from the script. Leaving means giving up a career they have trained for; their skills do not transfer easily to unrelated work.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, frontline_operators, payer,
    moderate, biographical, constrained, local).

% Maintain equipment and often know failure modes that standardized scenarios leave out. They serve as drill role-players or repair targets, and their tacit knowledge is hard to capture in simulation metrics. Raising concerns about unrealistic scenarios can mark them as uncooperative.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, maintenance_technicians, payer,
    moderate, biographical, constrained, local).

% Live or work near the facilities and bear the residual risk if a drill-trained response fails in a real event. They do not sit at the drill table and have little access to scenario choices or safety records. Moving away is costly or impossible for many.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, public_bystanders, payer,
    powerless, generational, trapped, regional).

% Examine real incidents and near misses after the fact, comparing what drills trained against what actually failed. They are outside the drill-design loop, and their findings enter future scenarios slowly. They would raise questions about transfer from simulation to catastrophe if they were seated in the design process.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__simulation_as_proxy, independent_incident_investigators, excluded,
    organized, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_validity__simulation_as_proxy, facility_operators).
narrative_ontology:fixing_cost_class(competence_exercise_validity__simulation_as_proxy, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a shared, repeatable way to practice rare emergency roles, test interfaces, and preserve procedural memory without exposing people to actual catastrophe.
% TRANSFER_FUNCTION: Moves labor time, attention, and tacit operational knowledge from frontline staff into standardized drill records, certification metrics, and institutional assurance. It distributes safety procedures and protected practice in return, and it shifts residual risk toward workers and nearby publics when simulation performance is treated as proof of real competence.
% ABSENT_VOICES: Workers who find scenarios unrealistic, maintenance staff whose failure knowledge is omitted, and residents exposed to residual risk. They are absent from scenario design and from the committees that decide what counts as a passed exercise; investigators speak for them only after incidents.
% DISAPPEARANCE_RATIONALE: Drill schedules, certification requirements, vendor contracts, regulatory audits, and liability practices are built around simulation. If the arrangement vanished, training would have to be rebuilt from apprenticeship, incident review, and live exercises, and assurance records would lose their currency.
% FOUNDING_PROBLEM: Rare catastrophic events cannot be practiced safely or often, yet people need to retain skills for them.
% FOUNDING_PROBLEM_CORROBORATION: Safety researchers, incident investigators, and frontline workers outside the benefiting parties attest that the need for safe practice remains; many also attest that current simulation metrics do not prove transfer to real catastrophe. Facility operators, vendors, and regulators are the main parties attesting that compliance records are adequate.
narrative_ontology:disappearance_verdict(competence_exercise_validity__simulation_as_proxy, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_validity__simulation_as_proxy, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_validity__simulation_as_proxy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_validity__simulation_as_proxy, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_validity__simulation_as_proxy, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_validity__simulation_as_proxy_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_exercise_validity__simulation_as_proxy, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_exercise_validity__simulation_as_proxy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high rather than maximal because drills do produce real procedural coordination, yet a substantial share of the benefit flows to operators and vendors as documented assurance. Suppression is higher than extractiveness because participation is mandatory, records are audited, and dissent about scenario realism carries career risk. Theater rises across the interval as metrics become the object of management: scenario difficulty, scoring, and paperwork increasingly optimize for an auditable pass rather than for surprise or failure discovery. Accessibility collapse is moderate because apprenticeship, incident review, and live exercises remain partial alternatives. Resistance is moderate because workers and investigators can question realism, but they rarely control the standard. All three tracked metrics share one time grid so no series injects an endpoint value into an earlier time.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator and operator seats, the regime is a legitimate assurance system: it makes rare-event readiness visible, comparable, and enforceable. From the frontline and maintenance seats, the same regime is a scored obligation that consumes time and can convert tacit knowledge into blame when it does not fit the script. From the public seat, it is a risk allocation they did not choose. The engine should compute this divergence from power, exit, and beneficiary/victim data rather than from the authored label.
 *
 * DIRECTIONALITY LOGIC:
 *   Facility operators and training vendors are declared beneficiaries: they collect assurance, revenue, or liability protection, and their exit options are relatively strong, so directionality toward the constraint should sit near the beneficiary end. Frontline operators and maintenance technicians are declared victims: they bear mandatory time, scoring, and career risk with constrained exit, so they sit toward the target end. Public bystanders are trapped and powerless, so they sit nearest the full-target end. Safety regulators are agenda setters rather than declared beneficiaries or victims; their directionality depends on institutional position and the legitimacy they draw from the program.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is not dead: rare catastrophic events still cannot be practiced safely at will. The risk is mandatrophy in the assurance layer, where drill completion and compliance records become self-justifying even after they stop tracking competence. The classification should preserve the genuine coordination function while exposing the asymmetric assurance benefits and the suppressed challenge from workers, technicians, and exposed publics. If the record-keeping function were shown to be mostly performative, the structure would move toward a more purely extractive classification; if simulation transfer were strongly validated and contestation open, it would move toward coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame,
    'How would this constraint classify under a different reading of the competence_exercise_validity kernel?',
    'Generate the sibling readings as separate constraints and compare engine-computed seat types.',
    'Under real_catastrophe_only, simulation-based assurance may register as largely theatrical and more extractive; under continuous_refresh_hybrid, frequent feedback-rich drills may lower effective extraction where they actually update competence.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_frame, conceptual, 'Committer-frame uncertainty: this story is one reading of a contested kernel.').

omega_variable(
    simulation_to_catastrophe_transfer,
    'Does performance in drills predict performance in real catastrophic events?',
    'Compare drill scores with incident and near-miss outcomes, ideally with blinded scenario variation and independent review.',
    'If transfer is weak, the arrangement''s coordination function is smaller and its assurance/theater component larger; if transfer is strong, the measured suppression is mostly the cost of genuine standardization.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(simulation_to_catastrophe_transfer, empirical, 'Whether simulation competence transfers to catastrophe response.').

omega_variable(
    suppression_internalization,
    'Is the pressure to accept drill metrics structural or internalized by the people scored?',
    'Track whether compliance pressure and professional identity investment persist after a worker leaves the drill regime.',
    'If internalized, effective suppression is higher than the structural measure and exit options are less real than they appear.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized suppression in the drill regime.').

omega_variable(
    theater_or_learning_ambiguity,
    'Are the drill metrics measuring learning, or measuring the performance of assurance?',
    'Audit whether scenario difficulty adapts to observed failure modes or to what can be documented as a pass.',
    'If mostly assurance performance, theater_ratio should be read near the high end and the claimed coordination function is weakened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(theater_or_learning_ambiguity, conceptual, 'Whether drill metrics track competence or compliance performance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_validity__simulation_as_proxy, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_exercise_validity__simulation_as_proxy, theater_ratio, 0, 0.32).
narrative_ontology:measurement(comp_tr_t6, competence_exercise_validity__simulation_as_proxy, theater_ratio, 6, 0.37).
narrative_ontology:measurement(comp_tr_t12, competence_exercise_validity__simulation_as_proxy, theater_ratio, 12, 0.43).
narrative_ontology:measurement(comp_tr_t18, competence_exercise_validity__simulation_as_proxy, theater_ratio, 18, 0.48).
narrative_ontology:measurement(comp_tr_t24, competence_exercise_validity__simulation_as_proxy, theater_ratio, 24, 0.53).
narrative_ontology:measurement(comp_tr_t30, competence_exercise_validity__simulation_as_proxy, theater_ratio, 30, 0.57).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(comp_be_t6, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(comp_be_t12, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(comp_be_t18, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(comp_be_t24, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(comp_be_t30, competence_exercise_validity__simulation_as_proxy, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(comp_su_t6, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(comp_su_t12, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 12, 0.56).
narrative_ontology:measurement(comp_su_t18, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 18, 0.6).
narrative_ontology:measurement(comp_su_t24, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 24, 0.63).
narrative_ontology:measurement(comp_su_t30, competence_exercise_validity__simulation_as_proxy, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_validity__simulation_as_proxy, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
