% ============================================================================
% CONSTRAINT STORY: competence_retention_exercise__catastrophe_as_necessary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_retention_exercise__catastrophe_as_necessary, []).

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
 *   constraint_id: competence_retention_exercise__catastrophe_as_necessary
 *   human_readable: Catastrophe-Gated Competence Retention (only real loss teaches)
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   This constraint is the arrangement in which an organization's competence
 *   is validated and renewed by catastrophic loss rather than by deliberate
 *   exercise. In high-hazard operation the only experience treated as
 *   authoritative evidence of what the organization can and cannot handle is
 *   the accident: investigators reconstruct the failure, regulators impose
 *   requirements, insurers reprice, and the operator rebuilds procedure,
 *   hardware, and training around the finding. Between accidents the
 *   organization runs drills, audits, and safety cases, but these are treated
 *   as rehearsal, because they cannot reproduce the stakes. The arrangement
 *   is self-confirming: incident-free periods are read as evidence of
 *   competence rather than as evidence of untested margin, and the training
 *   that might test the margin is funded at the level the record demands. The
 *   people who bear the consequence of the deferred investment are not the
 *   people who decide it. The interval is read as forty years of an
 *   operator's safety record.
 *
 * KEY AGENTS:
 *   - operating_leadership: agenda setter and net collector of the deferral (institutional / arbitrage) â controls safety capital, exits before the consequence lands
 *   - frontline_crews: primary bearer (moderate / constrained) â hold the margin, absorb the reform burden, carry the physical risk
 *   - exposed_communities: primary bearer (powerless / trapped) â no vote on the risk, generational exposure, immobile
 *   - safety_regulator: agenda setter (institutional / constrained) â mandate rises and falls with the accident record
 *   - accident_investigation_board: analytical seat (institutional / analytical) â converts loss into finding, neither collects nor pays
 *   - simulation_and_human_factors_specialists: excluded seat (moderate / constrained) â hold the rival evidence, not seated at the budget table
 *   - liability_insurers: collector (institutional / mobile) â premium through the deferral, reprice after the loss
 *   - bereaved_and_survivor_advocates: bearer turned agenda setter (organized / constrained) â convert grief into requirement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_retention_exercise__catastrophe_as_necessary, 0.72).
domain_priors:suppression_score(competence_retention_exercise__catastrophe_as_necessary, 0.66).
domain_priors:theater_ratio(competence_retention_exercise__catastrophe_as_necessary, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_retention_exercise__catastrophe_as_necessary, extractiveness, 0.72).
narrative_ontology:constraint_metric(competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_retention_exercise__catastrophe_as_necessary, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(competence_retention_exercise__catastrophe_as_necessary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_retention_exercise__catastrophe_as_necessary, tangled_rope).
narrative_ontology:human_readable(competence_retention_exercise__catastrophe_as_necessary, "Catastrophe-Gated Competence Retention (only real loss teaches)").
narrative_ontology:topic_domain(competence_retention_exercise__catastrophe_as_necessary, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(competence_retention_exercise__catastrophe_as_necessary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_retention_exercise__catastrophe_as_necessary, 'b6b713a4-fed5-431e-912f-e3021b65c9cd').
narrative_ontology:cs_kernel_codification('b6b713a4-fed5-431e-912f-e3021b65c9cd', distributed).
narrative_ontology:cs_authority_grounding('b6b713a4-fed5-431e-912f-e3021b65c9cd', practice).
narrative_ontology:cs_interpretation_layer_present('b6b713a4-fed5-431e-912f-e3021b65c9cd').
narrative_ontology:cs_reading_relation('b6b713a4-fed5-431e-912f-e3021b65c9cd', competence_retention_exercise__simulation_as_sufficient, forecloses).
narrative_ontology:cs_reading_relation('b6b713a4-fed5-431e-912f-e3021b65c9cd', competence_retention_exercise__near_miss_as_bridge, influences).
narrative_ontology:cs_axiom('b6b713a4-fed5-431e-912f-e3021b65c9cd', foundational, catastrophe_required_for_genuine_competence).
narrative_ontology:cs_axiom_status(catastrophe_required_for_genuine_competence, holdable).
narrative_ontology:cs_axiom_grounding('b6b713a4-fed5-431e-912f-e3021b65c9cd', catastrophe_required_for_genuine_competence, empirically_contingent).
narrative_ontology:cs_axiom('b6b713a4-fed5-431e-912f-e3021b65c9cd', secondary, simulator_confidence_is_false_confidence).
narrative_ontology:cs_axiom_status(simulator_confidence_is_false_confidence, holdable).
narrative_ontology:cs_axiom_grounding('b6b713a4-fed5-431e-912f-e3021b65c9cd', simulator_confidence_is_false_confidence, empirically_contingent).
narrative_ontology:cs_reference_frame('b6b713a4-fed5-431e-912f-e3021b65c9cd', catastrophe_validated_competence).
narrative_ontology:cs_drift_state('b6b713a4-fed5-431e-912f-e3021b65c9cd', post_simulation_evidence_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('b6b713a4-fed5-431e-912f-e3021b65c9cd', '').
narrative_ontology:cs_kernel_id(competence_retention_exercise__catastrophe_as_necessary, competence_retention_exercise).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_retention_exercise__catastrophe_as_necessary, operating_leadership).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__catastrophe_as_necessary, liability_insurers).
narrative_ontology:constraint_victim(competence_retention_exercise__catastrophe_as_necessary, frontline_crews).
narrative_ontology:constraint_victim(competence_retention_exercise__catastrophe_as_necessary, exposed_communities).
narrative_ontology:constraint_victim(competence_retention_exercise__catastrophe_as_necessary, bereaved_and_survivor_advocates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the capital allocation and recurrent-training budget. Defers safety investment by pointing to a thin and disputed evidence base for simulator transfer and to competitive exposure, and is compensated on operating performance during the deferral period. Most leaders rotate to other firms or retire before a deferred investment is realized; the organization carries the liability after they leave.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, operating_leadership, agenda_setter,
    institutional, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(competence_retention_exercise__catastrophe_as_necessary, operating_leadership, beneficiary).

% Operate and maintain the equipment that holds the margin. They absorb the procedural burden of each post-accident reform and carry the physical risk when the margin is drawn down. Reporting a near-miss can end a career; leaving means losing pension and seniority, and relocating is often impossible for family reasons.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, frontline_crews, payer,
    moderate, biographical, constrained, local).

% Live near the installation or fly on the aircraft. They have no vote on the risk they carry; warning sirens and evacuation plans are their only formal standing. They cannot move without losing property, work, and kin ties, and the contamination or the settlement outlasts the people who made the decision.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, exposed_communities, payer,
    powerless, generational, trapped, regional).

% Sets and enforces competence and training requirements. Its budget and political mandate move with the accident record: after a loss it can impose requirements it could not impose before, and in quiet periods it is pressed to justify the burden it places on operators. Staff frequently move between the regulator and the industry it oversees.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, safety_regulator, agenda_setter,
    institutional, generational, constrained, national).

% Reconstructs what happened after a loss, names causes, and issues recommendations that carry moral rather than legal force. It reads wreckage, maintenance records, and the near-miss archives that were not acted on. It neither collects from nor pays for the arrangement, but its reports are the currency in which reform is argued.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, accident_investigation_board, observer,
    institutional, generational, analytical, national).

% Design training scenarios, measure transfer from simulator to line operations, and argue that decision demands can be exercised without real stakes. They are not seated where capital and training budgets are decided, and their evidence is treated as interesting but not dispositive when it competes with the accident record.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, simulation_and_human_factors_specialists, excluded,
    moderate, biographical, constrained, national).

% Price the risk and pay the claims. They require safety documentation, collect premium through the deferral period, and reprice after each loss. They do not decide the capital investment, but their underwriting terms shape what the operator is permitted to defer.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, liability_insurers, beneficiary,
    institutional, generational, mobile, continental).

% Became the most effective advocates for reform after losing family members or surviving the loss themselves. They convert grief into testimony, testimony into investigation, and investigation into requirement. They bear the loss and also shape what happens next, so their position cannot be read off a single role.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__catastrophe_as_necessary, bereaved_and_survivor_advocates, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_retention_exercise__catastrophe_as_necessary, bereaved_and_survivor_advocates, agenda_setter).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_retention_exercise__catastrophe_as_necessary, operating_leadership).
narrative_ontology:fixing_cost_class(competence_retention_exercise__catastrophe_as_necessary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared, evidence-based account of what an organization can handle. Investigation, standards, and recurrent training keep competence claims tied to demonstrated performance, and scarce safety investment goes where consequences are known rather than guessed.
% TRANSFER_FUNCTION: Moves the cost of safety investment off the operating organization and onto the people exposed to the hazard, who pay in injury, death, and displacement. After the loss it moves the resulting reform, liability, and regulatory authority back through the industry: bereaved testimony becomes investigation, investigation becomes requirement, requirement becomes budget.
% ABSENT_VOICES: Simulation and human-factors specialists, who hold evidence that competence can be exercised without loss, are not seated where capital and training budgets are set. Crews who report near-misses are frequently sidelined. Exposed communities have no vote on the risk they carry. The absent seat would argue that a validated simulator can present the same decision demands with the stakes simulated rather than real, and that an organization which can only learn from loss is choosing an expensive teacher.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, operators would have to justify competence by demonstrated exercise rather than by loss record: recurrent-training budgets would be argued on transfer evidence, insurers and regulators would lose the accident as the trigger for re-rating, the investigation apparatus would lose its regulatory force, and the crews and communities who internalize the risk would gain standing to demand prevention before the fact. The physical hazards would remain, but who pays for them would reorganize.
% FOUNDING_PROBLEM: High-hazard operation fails rarely and catastrophically, and its failure modes are invisible in ordinary feedback: an organization can run for years on a margin it cannot see, and no internal signal distinguishes a real margin from a normalized one. Early safety practice had no way to know which procedures were load-bearing. The accident was the only signal that could not be argued with.
% FOUNDING_PROBLEM_CORROBORATION: Investigation boards and the bereaved attest that post-accident learning is real, and that the finding is usually already present in unheeded near-miss reports. Operating leadership attests the problem is still live and points to security of supply and to the thinness of transfer evidence. Simulation specialists, human-factors researchers, and the civil aviation safety record attest that the founding problem has been partly solved by other means, so the arrangement now persists past the problem it was built for. The necessity claim itself is corroborated only by the parties that benefit from catastrophe-gated investment.
narrative_ontology:disappearance_verdict(competence_retention_exercise__catastrophe_as_necessary, world_rearranges).
narrative_ontology:founding_problem_status(competence_retention_exercise__catastrophe_as_necessary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_retention_exercise__catastrophe_as_necessary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_retention_exercise__catastrophe_as_necessary, 'none', 1).
narrative_ontology:epsilon_provenance(competence_retention_exercise__catastrophe_as_necessary, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_retention_exercise__catastrophe_as_necessary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_retention_exercise__catastrophe_as_necessary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_retention_exercise__catastrophe_as_necessary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored at the end of the interval (t=40), in the decay phase that follows a reform period: extractiveness 0.72, suppression 0.66, theater 0.55, accessibility collapse 0.45, resistance 0.62. Extraction is high because the cost is not a transaction fee but realized harm plus the compliance burden that follows it. Suppression is high because the exits from the arrangement â refusing the work, contesting the risk, moving away, reporting the near-miss without cost â are structurally blocked for the seats that bear it. Accessibility collapse is moderate rather than high: exercise-based competence assurance demonstrably exists in aviation and medicine, so the arrangement persists by institutional weighting rather than by the impossibility of alternatives. Theater is moderate-high and cyclical. The series traces the normalization cycle: rising extraction and rising theater to t=15 (the catastrophe), a reform trough at t=20-25 where real changes are made and theater is at its lowest, then decay back toward the pre-accident profile by t=40. The oscillation is not noise; it is the extraction mechanism. Each cycle converts a quantum of reform, earned with lives, into a stock of procedures that decay until the next loss. The suppression series tracks the enforcement ratchet: post-accident regulatory intensity peaks at t=20 and decays as attention moves on, while internal pressure to keep operating and not report rises through the drift phase.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat this looks like prudence under uncertainty: safety capital is scarce, the transfer evidence is disputed, and the accident record is the only defensible basis for spending. From the crew seat it looks like being asked to hold a margin they do not control. From the community seat it looks like bearing a risk priced by people who will not be present when it is realized. From the excluded specialist seat it looks like an expensive way to learn something a simulator could have taught. The engine computes these as different seat types from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Operating leadership sets the allocation rule and collects the deferral while exiting before the consequence: near the beneficiary end. Insurers collect premium against a risk they reprice after each loss: also beneficiary-side, though they carry loss volatility. Frontline crews and exposed communities are targets: they carry exposure with constrained or trapped exit, so the derivation pushes them toward the target end, with the trapped communities nearest full-target because their exposure is neither chosen nor movable. The bereaved advocates are a mixed seat: high on cost borne, but organized enough that their post-accident agenda power pulls them back from the pure target end. The investigation board is analytical, neither collecting nor paying. The simulation specialists are excluded rather than coordinated: their evidence is not admitted where budgets are set.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (invisible failure margins) is live, but the mechanism's mandate is contested: the arrangement's justification is that catastrophe is the only teacher, and that is exactly what the sibling readings dispute. This story does not assert mandatrophy resolution. With status contested and a world_rearranges disappearance verdict, the mismatch consumer sees no zombie flag. The classification distinguishes coordination from extraction by keeping both in view: the post-accident learning function is real and produces real reform, which is why the arrangement is not classified as pure extraction. What makes it asymmetric is that the same structure that produces the learning also produces the deferral, and the parties who decide the deferral are not the parties who fund the learning.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the catastrophe_as_necessary reading of the competence_retention_exercise kernel. Where exactly does the disagreement with the sibling readings sit, and what would change structurally if a sibling were adopted?',
    'Cross-domain comparison of competence outcomes under catastrophe-gated versus exercise-gated regimes (the commercial aviation hull-loss record through the simulator and crew-resource-management era, set against industries that reform only after accidents), plus transfer studies measuring whether simulator-trained crews make equivalent decisions in novel failure sequences.',
    'If simulation exercises the same decision demands, the foundational axiom fails and the arrangement''s extraction is not the price of competence but a distributional choice: the constraint would compute as capture at the collector seats and the deferred investment would be pure rent. If the reading holds, part of the measured extraction is the unavoidable cost of the only learning mechanism that works.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Locates the kernel disagreement: whether real stakes are a necessary component of competence or a feature of one particular training regime.').

omega_variable(
    visceral_stakes_construct_validity,
    'Is ''visceral stakes'' an irreducible component of competence, or a construct that decomposes into salience, accountability, and consequence-knowledge, each of which might be engineered without loss?',
    'Dismantling studies separating arousal from consequence-knowledge in transfer tasks, plus evidence from domains where high-stakes decisions are made under simulated accountability (incident command exercises, surgical crisis simulation, line-oriented flight training).',
    'If the component decomposes, ''only catastrophe'' is overclaimed: a substantial subset of the stakes could be designed in, and the arrangement would rest on a construct that does not survive analysis.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(visceral_stakes_construct_validity, conceptual, 'Whether the stakes component of competence is irreducible or decomposable.').

omega_variable(
    prevented_catastrophe_unobservability,
    'How much catastrophe has this arrangement actually prevented, and how would anyone know? The evidence for the reading is drawn from catastrophes that happened; the counterfactual leaves no record.',
    'Counterfactual base rates from comparable operations under different regimes, plus an audit of near-miss archives for failures that were dismissed and later recurred.',
    'If prevented loss is largely unrecognizable, the reading is unfalsifiable from the record, and its persistence has to be explained by interest rather than by evidence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(prevented_catastrophe_unobservability, empirical, 'Survivorship structure of the evidence: prevented loss leaves no record, so the doctrine can only accumulate confirming cases.').

omega_variable(
    gain_incidence_ambiguity,
    'Do the deferred safety costs accrue to operating leadership, to owners, to customers, or to the insurance pool?',
    'Compensation and capital-expenditure disclosure across the deferral period, compared against post-accident liability allocation and the timing of executive departures.',
    'If the gains diffuse to customers and owners, the capture reading at the leadership seat weakens. If leadership collects them and exits before the liability lands, the capture reading is confirmed and the receipt is concentrated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_incidence_ambiguity, empirical, 'Where the deferred-investment gains actually land.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_retention_exercise__catastrophe_as_necessary, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cre_catastrophe_tr_t0, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 0, 0.55).
narrative_ontology:measurement(cre_catastrophe_tr_t5, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 5, 0.62).
narrative_ontology:measurement(cre_catastrophe_tr_t10, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 10, 0.7).
narrative_ontology:measurement(cre_catastrophe_tr_t15, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 15, 0.8).
narrative_ontology:measurement(cre_catastrophe_tr_t20, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 20, 0.36).
narrative_ontology:measurement(cre_catastrophe_tr_t25, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 25, 0.28).
narrative_ontology:measurement(cre_catastrophe_tr_t30, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 30, 0.4).
narrative_ontology:measurement(cre_catastrophe_tr_t35, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 35, 0.48).
narrative_ontology:measurement(cre_catastrophe_tr_t40, competence_retention_exercise__catastrophe_as_necessary, theater_ratio, 40, 0.55).

% Extraction over time
narrative_ontology:measurement(cre_catastrophe_be_t0, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(cre_catastrophe_be_t5, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 5, 0.68).
narrative_ontology:measurement(cre_catastrophe_be_t10, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 10, 0.75).
narrative_ontology:measurement(cre_catastrophe_be_t15, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 15, 0.86).
narrative_ontology:measurement(cre_catastrophe_be_t20, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(cre_catastrophe_be_t25, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 25, 0.5).
narrative_ontology:measurement(cre_catastrophe_be_t30, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 30, 0.58).
narrative_ontology:measurement(cre_catastrophe_be_t35, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 35, 0.66).
narrative_ontology:measurement(cre_catastrophe_be_t40, competence_retention_exercise__catastrophe_as_necessary, base_extractiveness, 40, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(cre_catastrophe_su_t0, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(cre_catastrophe_su_t5, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 5, 0.56).
narrative_ontology:measurement(cre_catastrophe_su_t10, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 10, 0.62).
narrative_ontology:measurement(cre_catastrophe_su_t15, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 15, 0.7).
narrative_ontology:measurement(cre_catastrophe_su_t20, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 20, 0.8).
narrative_ontology:measurement(cre_catastrophe_su_t25, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 25, 0.72).
narrative_ontology:measurement(cre_catastrophe_su_t30, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 30, 0.62).
narrative_ontology:measurement(cre_catastrophe_su_t35, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 35, 0.58).
narrative_ontology:measurement(cre_catastrophe_su_t40, competence_retention_exercise__catastrophe_as_necessary, suppression_requirement, 40, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_retention_exercise__catastrophe_as_necessary, enforcement_mechanism).
narrative_ontology:affects_constraint(competence_retention_exercise__catastrophe_as_necessary, competence_retention_exercise__simulation_as_sufficient).
narrative_ontology:affects_constraint(competence_retention_exercise__catastrophe_as_necessary, competence_retention_exercise__near_miss_as_bridge).

% DUAL FORMULATION NOTE:
% Constraint family for the competence_retention_exercise kernel. This story is the catastrophe_as_necessary reading; the other two members are simulation_as_sufficient and near_miss_as_bridge. The epsilon values differ across the family because each reading instantiates a different constraint over a differently characterized arrangement, assessed by its own lights: this reading assesses catastrophe-gated assurance as costly but necessary, while the simulation reading assesses exercise-gated assurance and will locate the extraction elsewhere. Evidence for this reading (the accident that was foreseen and not acted on) is routinely cited as justification by the other two, and evidence against it (the aviation record) is routinely cited against it, which is why the edges run in both directions across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
