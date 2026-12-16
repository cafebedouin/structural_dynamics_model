% ============================================================================
% CONSTRAINT STORY: competence_retention_exercise__simulation_as_sufficient
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_retention_exercise__simulation_as_sufficient, []).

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
 *   constraint_id: competence_retention_exercise__simulation_as_sufficient
 *   human_readable: High-Fidelity Simulation as Sufficient Competence Maintenance
 *   domain: safety_engineering/organizational_learning/high_reliability_organizations
 *
 * SUMMARY:
 *   High-consequence industries maintain catastrophe-avoidance competence
 *   through high-fidelity simulation: full-scope control-room replicas,
 *   level-D flight simulators, scenario-driven team drills, and scored
 *   performance. This story is the simulation_as_sufficient reading of the
 *   competence_retention_exercise kernel: the claim that the cognitive and
 *   procedural demands of high-fidelity simulation are structurally
 *   equivalent to real events, so that competence can be measured by
 *   simulator metrics and catastrophes prevented rather than experienced. The
 *   reading is institutionally dominant: licensing standards count simulator
 *   hours as competence, and the training infrastructure has become the
 *   primary competence-maintenance mechanism. The standing arrangement under
 *   contest is that training-and-certification regime; assessed from the
 *   authoring seat it is claimed tangled_rope: it genuinely coordinates (rare
 *   scenarios practiced without risk, a shared benchmark across sites,
 *   debriefable failure) while also sustaining extraction (mandated hours,
 *   fidelity escalation, credential dependency) whose costs concentrate on
 *   trainees and, residually, on communities with no seat at the table. Per
 *   epsilon-invariance the three readings of this kernel are separate
 *   constraints sharing one referent; this file authors only the
 *   simulation_as_sufficient reading and links to its siblings through
 *   network.affects_constraints.
 *
 * KEY AGENTS:
 *   - licensing_and_regulatory_bodies: agenda setter (institutional/constrained) â mandates simulator hours and fidelity levels; defines what counts as competence
 *   - training_providers: agenda setter and beneficiary (institutional/constrained) â designs scenarios, delivers exercises, scores performance, collects fees
 *   - simulator_manufacturers: beneficiary (organized/mobile) â sells fidelity; gains from every escalation of the fidelity standard
 *   - trainee_operators: payer (moderate/constrained) â bears mandated hours and career-dependent scoring
 *   - exposed_communities: payer and excluded voice (powerless/trapped) â bears residual risk, holds no seat in standards
 *   - human_factors_researchers: analytical observer (analytical/analytical) â measures transfer of training and publishes both support and challenge
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_retention_exercise__simulation_as_sufficient, 0.55).
domain_priors:suppression_score(competence_retention_exercise__simulation_as_sufficient, 0.55).
domain_priors:theater_ratio(competence_retention_exercise__simulation_as_sufficient, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_retention_exercise__simulation_as_sufficient, extractiveness, 0.55).
narrative_ontology:constraint_metric(competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(competence_retention_exercise__simulation_as_sufficient, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_retention_exercise__simulation_as_sufficient, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(competence_retention_exercise__simulation_as_sufficient, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_retention_exercise__simulation_as_sufficient, tangled_rope).
narrative_ontology:human_readable(competence_retention_exercise__simulation_as_sufficient, "High-Fidelity Simulation as Sufficient Competence Maintenance").
narrative_ontology:topic_domain(competence_retention_exercise__simulation_as_sufficient, "safety_engineering/organizational_learning/high_reliability_organizations").

domain_priors:requires_active_enforcement(competence_retention_exercise__simulation_as_sufficient).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_retention_exercise__simulation_as_sufficient, 'f5cca0ef-aa39-4ec8-bd55-637446935d77').
narrative_ontology:cs_kernel_codification('f5cca0ef-aa39-4ec8-bd55-637446935d77', formalized).
narrative_ontology:cs_authority_grounding('f5cca0ef-aa39-4ec8-bd55-637446935d77', expertise).
narrative_ontology:cs_interpretation_layer_present('f5cca0ef-aa39-4ec8-bd55-637446935d77').
narrative_ontology:cs_reading_relation('f5cca0ef-aa39-4ec8-bd55-637446935d77', competence_retention_exercise__catastrophe_as_necessary, forecloses).
narrative_ontology:cs_reading_relation('f5cca0ef-aa39-4ec8-bd55-637446935d77', competence_retention_exercise__near_miss_as_bridge, influences).
narrative_ontology:cs_axiom('f5cca0ef-aa39-4ec8-bd55-637446935d77', foundational, simulation_demands_structurally_equivalent).
narrative_ontology:cs_axiom_status(simulation_demands_structurally_equivalent, holdable).
narrative_ontology:cs_axiom_grounding('f5cca0ef-aa39-4ec8-bd55-637446935d77', simulation_demands_structurally_equivalent, empirically_contingent).
narrative_ontology:cs_axiom('f5cca0ef-aa39-4ec8-bd55-637446935d77', secondary, simulator_performance_indexes_operational_competence).
narrative_ontology:cs_axiom_status(simulator_performance_indexes_operational_competence, holdable).
narrative_ontology:cs_axiom_grounding('f5cca0ef-aa39-4ec8-bd55-637446935d77', simulator_performance_indexes_operational_competence, instrumental).
narrative_ontology:cs_reference_frame('f5cca0ef-aa39-4ec8-bd55-637446935d77', simulator_centered_competence_framework).
narrative_ontology:cs_drift_state('f5cca0ef-aa39-4ec8-bd55-637446935d77', contemporary_fidelity_expansion, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('f5cca0ef-aa39-4ec8-bd55-637446935d77', '').
narrative_ontology:cs_kernel_id(competence_retention_exercise__simulation_as_sufficient, competence_retention_exercise).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_retention_exercise__simulation_as_sufficient, training_providers).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__simulation_as_sufficient, simulator_manufacturers).
narrative_ontology:constraint_victim(competence_retention_exercise__simulation_as_sufficient, trainee_operators).
narrative_ontology:constraint_victim(competence_retention_exercise__simulation_as_sufficient, exposed_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the standard that defines competence as a number of simulator hours at a given fidelity level, approves the providers who deliver them, and audits the record. It depends on the training industry for the technical expertise that informs the standard, and on operators for incident data it rarely receives in usable form, so its authority is real but its independence is bounded.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, licensing_and_regulatory_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Designs and delivers the mandated simulation curriculum: scenario libraries, instructor teams, and performance scoring. Revenue comes from operator organizations and from regulatory approval of its courses, and its product is the credential that lets an operator work. It experiences the exercises as teaching and as a business at the same time, and it cannot easily exit a market it helped define.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, training_providers, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_retention_exercise__simulation_as_sufficient, training_providers, beneficiary).

% Builds and sells high-fidelity simulators, motion platforms, and scenario software. Every increase in required fidelity or mandated hours expands its market. It sells across sectors and countries, so it is not tied to any single regulator or operating organization.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, simulator_manufacturers, beneficiary,
    organized, biographical, mobile, global).

% Must complete mandated hours and pass scored evaluations to hold a license. The scores follow them through their career and a failed check can end it. They can leave the profession, but not cheaply, and the scenarios they face are written by the people whose product is their certification.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, trainee_operators, payer,
    moderate, biographical, constrained, national).

% Live near the facilities whose operators are certified this way. They carry the residual risk of any gap between simulator performance and real-event performance, hold no seat in the standards process, and cannot exit the exposure.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, exposed_communities, payer,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_secondary_role(competence_retention_exercise__simulation_as_sufficient, exposed_communities, excluded).

% Study skill decay, transfer of training, and stress effects, and publish results that both support and challenge the equivalence claim. They have access to the data and to publication but no authority over the standard, and their findings enter the standards process slowly if at all.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__simulation_as_sufficient, human_factors_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_retention_exercise__simulation_as_sufficient, training_providers).
narrative_ontology:fixing_cost_class(competence_retention_exercise__simulation_as_sufficient, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a repeatable way to practice rare high-consequence scenarios without risk to people or equipment, a shared competence benchmark across sites and shifts, and a venue for team coordination and instructor feedback that live operations cannot offer on demand.
% TRANSFER_FUNCTION: Moves money and staff time from operating organizations and trainees to training providers and simulator manufacturers; moves certification authority from regulators through providers into individual licenses; moves a claim of protection from the operating industry to the public.
% ABSENT_VOICES: Residents of communities near hazardous facilities, and frontline workers whose near-misses never reach the scenario library, are not seated when fidelity standards are written; the readings that deny simulation sufficiency are minority positions in those committees.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would remove a licensing pathway: operator certification would have to run through live operations, apprenticeship, or other regimes; the training industry would collapse into other forms; and the shared benchmark by which one site's competence is comparable to another's would vanish. The underlying skills would not vanish, but the standardized way of measuring and crediting them would.
% FOUNDING_PROBLEM: High-consequence operations need rarely-used catastrophe-avoidance skills maintained between events, without waiting for catastrophes to teach them and without exposing trainees or the public to real danger.
% FOUNDING_PROBLEM_CORROBORATION: Training providers and regulators attest the problem is live. Independent corroboration comes from human-factors research on skill decay and transfer of training, and from accident investigations that record both successes of simulator-trained crews and failures the simulator did not model. No party outside the training apparatus attests that simulation alone closes the problem; the sibling readings attest it does not.
narrative_ontology:disappearance_verdict(competence_retention_exercise__simulation_as_sufficient, world_rearranges).
narrative_ontology:founding_problem_status(competence_retention_exercise__simulation_as_sufficient, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_retention_exercise__simulation_as_sufficient, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_retention_exercise__simulation_as_sufficient, 'none', 1).
narrative_ontology:epsilon_provenance(competence_retention_exercise__simulation_as_sufficient, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_retention_exercise__simulation_as_sufficient_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_retention_exercise__simulation_as_sufficient, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_retention_exercise__simulation_as_sufficient_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: the arrangement's extractive component is substantial but not dominant. The simulator regime delivers real competence (rare scenarios can be repeated, debriefed, and standardized in ways live operations cannot), so this is not a snare; but mandated hour counts and fidelity escalation are decoupled from demonstrated transfer, and the credential gate makes the training industry a necessary intermediary, so it is not a rope either. Suppression 0.55: alternatives to simulator certification (apprenticeship, mentored live work, near-miss-driven learning) are subordinated by licensing rules rather than by force, so the suppression is regulatory. Theater 0.42 at the end of the interval: scenario design increasingly targets passable scenarios and compliance hours, though the core exercise remains functional. Accessibility collapse 0.55: once the licensing structure is understood, a trainee's alternatives narrow sharply, while industry-level alternatives remain imaginable. Resistance 0.45: the sibling readings represent real dissent in human-factors and HRO communities, and trainees resist at the margin. The measurement series runs on one shared grid (0, 6, 12, 18, 24, 30) so no metric is silently backfilled: extraction and mandated suppression both rise as fidelity standards and required hours expand, and theater rises more slowly as scoring becomes a target. Claim and metrics are authored independently: tangled_rope is what I take to be structurally true; the metrics are what I take to be descriptively true; the engine may compute something else, and that divergence is the measurement the corpus exists to take.
 *
 * PERSPECTIVAL GAP:
 *   From the training provider's seat the arrangement is coordination: scenarios are engineered to teach, failures are debriefed, competence is real. From the trainee's seat the same exercises are a gate: hours are mandatory, scores determine employability, and the scenarios are curated by people whose product is the credential. From the exposed community's seat the exercise regime is a promise the industry makes about risk that the community cannot verify and did not negotiate. From the regulator's seat it is a standard that must be defended against both under- and over-training. The engine computes these divergences from role, power, and exit; the reading's equivalence claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: training providers and simulator manufacturers collect fees and authority from mandated exercise, with mobile exit (manufacturers) or a constrained but profitable position (providers), so they sit near the beneficiary end. Victims: trainee operators bear mandatory hours, career risk, and proxy evaluation with constrained exit, so they sit near the target end; exposed communities are powerless and trapped with no exit from residual risk, so they sit at the target end. Regulators set the agenda but are constrained by statute and by the expertise the training industry supplies, which is why their position is not the full-beneficiary end their formal authority would suggest. No overrides are authored: the beneficiary/victim declarations plus exits already carry the structural relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (maintaining rarely-exercised catastrophe-avoidance skill) is live, so this is not a mandatrophy case, and the tangled_rope classification prevents two opposite mislabels. Treating it as rope would accept the equivalence claim as coordination and miss that the training apparatus reproduces itself through mandated hours whose marginal competence value is unmeasured. Treating it as snare would dismiss the genuine, demonstrated value of simulation as mere cover. The theater ratio rising from 0.18 to 0.42 tracks the drift from training-for-competence toward training-for-certification; if it keeps rising while extraction grows, the computed type should drift toward piton or snare territory, which is the lifecycle signal to record rather than pre-judge.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the competence_retention_exercise kernel located structurally?',
    'Compare the sibling readings'' declared victim sets, epsilon values, and exit structures: if they share the standing arrangement as referent but assign different directionality to the same seats, the disagreement is located in the transfer-of-training premise rather than in the arrangement itself.',
    'If the disagreement is located in the transfer premise, this reading''s classification shifts toward snare as transfer evidence weakens; if it is located in visceral stakes, the disagreement is orthogonal to procedural competence and this reading''s classification is stable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega: this constraint is one reading (simulation_as_sufficient) of the competence_retention_exercise kernel; sibling readings are catastrophe_as_necessary and near_miss_as_bridge.').

omega_variable(
    transfer_of_training_validity,
    'Do simulator-acquired cognitive and procedural skills transfer with structural equivalence to real high-stakes events?',
    'Prospective transfer studies comparing simulator-trained and experience-trained cohorts on real-event performance; incident data stratified by training pathway; physiological stress measures in simulator versus real events.',
    'Weak transfer would establish the equivalence claim as cover for the training apparatus''s extraction (snare side); strong transfer would move the classification toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transfer_of_training_validity, empirical, 'Whether simulation demands are structurally equivalent to real events.').

omega_variable(
    proxy_metric_goodhart,
    'Does simulator performance scoring measure operational competence or the ability to pass designed scenarios?',
    'Compare scenario pass rates against independent assessments and real-event outcomes; audit scenario libraries for teaching-to-the-test and for omitted failure modes.',
    'If scores are decoupled from competence, the theater ratio is understated and the credentialing apparatus is extractive independent of the training''s genuine value.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proxy_metric_goodhart, empirical, 'Whether simulator metrics index competence or scenario-passing skill.').

omega_variable(
    cs_framing_under_determination,
    'Is this commitment system better framed as the fidelity standard (expertise-grounded) or as the licensing mandate (extraction-grounded)?',
    'Examine who actually adjudicates disputes over required hours and fidelity levels: technical standards bodies versus regulators whose committees are staffed by the training industry.',
    'Under the licensing-mandate framing authority_grounding is extraction and the arrangement reads more extractive; under the fidelity-standard framing it is expertise and the interpretation layer absorbs the drift.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_under_determination, conceptual, 'Framing under-determination for cs_structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_retention_exercise__simulation_as_sufficient, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 0, 0.18).
narrative_ontology:measurement(comp_tr_t6, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 6, 0.22).
narrative_ontology:measurement(comp_tr_t12, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 12, 0.27).
narrative_ontology:measurement(comp_tr_t18, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 18, 0.32).
narrative_ontology:measurement(comp_tr_t24, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 24, 0.37).
narrative_ontology:measurement(comp_tr_t30, competence_retention_exercise__simulation_as_sufficient, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(comp_be_t6, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(comp_be_t12, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(comp_be_t18, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(comp_be_t24, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(comp_be_t30, competence_retention_exercise__simulation_as_sufficient, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(comp_su_t6, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(comp_su_t12, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(comp_su_t18, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(comp_su_t24, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(comp_su_t30, competence_retention_exercise__simulation_as_sufficient, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_retention_exercise__simulation_as_sufficient, identity_coordination).
narrative_ontology:affects_constraint(competence_retention_exercise__simulation_as_sufficient, competence_retention_exercise__catastrophe_as_necessary).
narrative_ontology:affects_constraint(competence_retention_exercise__simulation_as_sufficient, competence_retention_exercise__near_miss_as_bridge).

% DUAL FORMULATION NOTE:
% The competence_retention_exercise kernel decomposes into three readings that share the standing arrangement (how high-consequence organizations maintain catastrophe-avoidance competence) as epsilon referent but differ on what maintains it: catastrophe_as_necessary (real events), near_miss_as_bridge (real-world feedback validates simulation), and simulation_as_sufficient (this story: simulation is structurally equivalent). They are separate constraints because their epsilon values, victim sets, and beneficiary structures differ; they are linked because each is cited as evidence in disputes over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
