% ============================================================================
% CONSTRAINT STORY: supermajority_threshold__adaptive_gradient_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_supermajority_threshold__adaptive_gradient_reading, []).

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
 *   constraint_id: supermajority_threshold__adaptive_gradient_reading
 *   human_readable: Supermajority Amendment Threshold (Performance-Calibration Reading)
 *   domain: constitutional_theory/institutional_design
 *
 * SUMMARY:
 *   The standing arrangement is a constitutional supermajority amendment
 *   threshold: the fundamental rules change only on more than a bare
 *   majority, typically two-thirds of the proposing legislature and
 *   three-quarters of ratifying units, or a sixty-percent referendum. This
 *   story assesses that arrangement from the adaptive-gradient reading: the
 *   threshold is a functional instrument, not an intrinsically legitimate or
 *   intrinsically suspect form, and its legitimacy depends on calibration to
 *   two measurable quantities, the rate at which durable social consensus
 *   actually forms and the cost of reversing a decision once entrenched. Too
 *   low a threshold buys volatility, since settlements are rewritten each
 *   cycle and losers of one election have no assurance the rules hold until
 *   they can compete again. Too high a threshold buys ossification, since the
 *   formal amendment route closes while demand for change is diverted into
 *   judicial updating, informal amendment, or exit. The arrangement assessed
 *   is the uncalibrated one, a fixed height defended in intrinsic terms; from
 *   this reading's seat it performs genuine coordination and asymmetric
 *   extraction through the same structure, which is why I claim a tangled
 *   rope. Claim and metrics are authored independently: the claim states what
 *   I believe is structurally true, the metrics what the arrangement's
 *   operation shows.
 *
 * KEY AGENTS:
 *   - blocking_minority_coalitions: beneficiary (organized/constrained) with a secondary agenda-setting position: a bloc large enough to deny the threshold, collecting the option value of the veto and any concessions traded for consent.
 *   - status_quo_policy_incumbents: beneficiary (powerful/mobile): actors whose preferred rules or privileges are locked in without their having to act, and who have alternative venues if the threshold fails them.
 *   - reform_majorities: payer (organized/constrained): coalitions that can win a majority and often a plurality but not the threshold, bearing mobilization costs, failed campaigns, and foregone reform.
 *   - future_generations: payer (powerless/trapped): inherit rules they cannot revise at ordinary cost, cannot appear in the process, and cannot exit the jurisdiction of the constitution.
 *   - amendment_process_administrators: agenda setter (institutional/constrained): legislative officers and courts that certify votes, count ratifications, and rule on the justiciability of procedure.
 *   - comparative_institutional_scholars: analytical observer (analytical): measure amendment rates, consensus trajectories, and reversal costs across jurisdictions, supplying the standard the calibration reading demands.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(supermajority_threshold__adaptive_gradient_reading, 0.62).
domain_priors:suppression_score(supermajority_threshold__adaptive_gradient_reading, 0.55).
domain_priors:theater_ratio(supermajority_threshold__adaptive_gradient_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(supermajority_threshold__adaptive_gradient_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(supermajority_threshold__adaptive_gradient_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(supermajority_threshold__adaptive_gradient_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(supermajority_threshold__adaptive_gradient_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(supermajority_threshold__adaptive_gradient_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(supermajority_threshold__adaptive_gradient_reading, tangled_rope).
narrative_ontology:human_readable(supermajority_threshold__adaptive_gradient_reading, "Supermajority Amendment Threshold (Performance-Calibration Reading)").
narrative_ontology:topic_domain(supermajority_threshold__adaptive_gradient_reading, "constitutional_theory/institutional_design").

domain_priors:requires_active_enforcement(supermajority_threshold__adaptive_gradient_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(supermajority_threshold__adaptive_gradient_reading, '6a3c63d9-8fb8-4c74-bc35-b99934ddfee6').
narrative_ontology:cs_kernel_codification('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', formalized).
narrative_ontology:cs_authority_grounding('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', lineage).
narrative_ontology:cs_interpretation_layer_present('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6').
narrative_ontology:cs_reading_relation('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', supermajority_threshold__consensus_safeguard_reading, influences).
narrative_ontology:cs_reading_relation('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', supermajority_threshold__minoritarian_veto_reading, coexists_with).
narrative_ontology:cs_axiom('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', foundational, threshold_legitimacy_is_performance_calibrated).
narrative_ontology:cs_axiom_status(threshold_legitimacy_is_performance_calibrated, holdable).
narrative_ontology:cs_axiom_grounding('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', threshold_legitimacy_is_performance_calibrated, empirically_contingent).
narrative_ontology:cs_axiom('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', foundational, threshold_height_is_context_dependent).
narrative_ontology:cs_axiom_status(threshold_height_is_context_dependent, holdable).
narrative_ontology:cs_axiom_grounding('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', threshold_height_is_context_dependent, instrumental).
narrative_ontology:cs_reference_frame('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', calibrated_performance_legitimacy).
narrative_ontology:cs_drift_state('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', contemporary_uncalibrated_threshold_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6a3c63d9-8fb8-4c74-bc35-b99934ddfee6', '').
narrative_ontology:cs_kernel_id(supermajority_threshold__adaptive_gradient_reading, supermajority_threshold).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(supermajority_threshold__adaptive_gradient_reading, blocking_minority_coalitions).
narrative_ontology:constraint_beneficiary(supermajority_threshold__adaptive_gradient_reading, status_quo_policy_incumbents).
narrative_ontology:constraint_victim(supermajority_threshold__adaptive_gradient_reading, reform_majorities).
narrative_ontology:constraint_victim(supermajority_threshold__adaptive_gradient_reading, future_generations).
narrative_ontology:constraint_vindicates(supermajority_threshold__adaptive_gradient_reading, constitutional_settlement_stability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Certify amendment votes, count ratifications, set deadlines, and rule on whether procedure disputes are justiciable. They administer a height they did not choose, and their standing depends on the process keeping its legitimacy. What flows to them is authority and deference; what flows from them is the certification that makes a change official. Exit is resignation or retirement, not release from the arrangement.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, amendment_process_administrators, agenda_setter,
    institutional, generational, constrained, national).

% A bloc of legislators, parties, or subnational units large enough to deny the threshold. It need not act: inaction is the veto. It collects the option value of the existing rules and can trade consent for concessions. Exit means giving up the pivotal position, which organized blocs rarely do while the height stands.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, blocking_minority_coalitions, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(supermajority_threshold__adaptive_gradient_reading, blocking_minority_coalitions, agenda_setter).

% Actors whose preferred policy or institutional privilege is locked in by the height. They need do nothing while it holds, and they have other venues (ordinary legislation, judicial updating, subnational variation) if it fails. What flows to them is retention of rules they already operate under; exit is cheap for them because the threshold is a windfall, not their only defense.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, status_quo_policy_incumbents, beneficiary,
    powerful, generational, mobile, national).

% Coalitions that can win a bare majority, often a large plurality, but not the threshold. They pay mobilization costs, run ratification campaigns that fail, and forgo changes they supported. Exit looks like diverting to weaker instruments, waiting for generational turnover, or abandoning the project; the gap between majority and threshold is what they pay.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, reform_majorities, payer,
    organized, biographical, constrained, national).

% People who will live under rules set before they existed and cannot be revised at ordinary cost. They cannot appear in the process, negotiate, or leave the constitution's jurisdiction. Their only route to change is the same tall gate plus demographic turnover. Everything flows from them: they inherit the bill for settlement stability bought in the past.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, future_generations, payer,
    powerless, generational, trapped, universal).

% Measure amendment rates, opinion trajectories, and reversal costs across jurisdictions, and publish comparisons the other seats cite. They neither collect from the height nor bear its costs; what flows from them is the evidence that can move the calibration question. Exit is analytical: they can take another subject.
narrative_ontology:constraint_stakeholder(supermajority_threshold__adaptive_gradient_reading, comparative_institutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(supermajority_threshold__adaptive_gradient_reading, blocking_minority_coalitions).
narrative_ontology:fixing_cost_class(supermajority_threshold__adaptive_gradient_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the credibility problem of constitutional bargaining: a one-shot majority cannot credibly commit not to rewrite the rules, so defeated coalitions discount every settlement. A threshold gives the losers a veto floor, lowers the stakes of ordinary politics, and forces coalition-building and deliberation before entrenching change.
% TRANSFER_FUNCTION: Moves decision rights from contemporaneous majorities to blocking minorities and status quo incumbents: veto power, agenda control, and the option value of existing rules flow to those who can block, while mobilization effort, foregone reform, and inherited unamendability are borne by reform majorities and future generations.
% ABSENT_VOICES: Future generations, who bear the ossification cost but cannot appear in ratification; newly mobilized constituencies without institutional standing in the process; and the empirical record itself, which is never called to testify when the threshold's height is defended in intrinsic terms. The first two are why the consensus-provenance check matters: unanimity among the present seats is uninformative when the dissenting seats were never in the room.
% DISAPPEARANCE_RATIONALE: Remove the threshold and ordinary legislation becomes the amendment route: the amendment rate jumps, settlements swing with each majority, and the expected durability of constitutional bargains falls. That is not automatically worse from this reading's seat, because the reading holds that the right threshold is calibrated: zero is simply one end of the gradient, defensible where reversibility is cheap and consensus forms fast. What would rearrange is the whole set of expectations about rule durability, the value of the veto to blocking minorities, and the freedom of future generations from dead-hand constraints.
% FOUNDING_PROBLEM: Constitutional settlements must survive electoral cycles: losers of one election need assurance that the rules will not be rewritten before they can compete again, or they have no reason to accept the outcome, and winners need a durable framework for their own policies. A supermajority threshold is the device for buying that durability.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set by comparative constitutional scholarship and by the amendment-rate record itself: the U.S. Article V procedure has produced 27 amendments in 235 years and none since 1992, while state constitutions under lower thresholds amend far more often, and the literature spans both the stability case (Buchanan and Tullock on supermajority rules, Elster on constitutions) and the reform case (Dahl, Levinson, on the dead hand). The administrators attest the durability problem as live; reformers attest that the current height is not calibrated to it. No beneficiary's own testimony is needed for the problem's existence, only for the claim that this height is the right solution.
narrative_ontology:disappearance_verdict(supermajority_threshold__adaptive_gradient_reading, world_rearranges).
narrative_ontology:founding_problem_status(supermajority_threshold__adaptive_gradient_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(supermajority_threshold__adaptive_gradient_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(supermajority_threshold__adaptive_gradient_reading, 'none', 1).
narrative_ontology:epsilon_provenance(supermajority_threshold__adaptive_gradient_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(supermajority_threshold__adaptive_gradient_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(supermajority_threshold__adaptive_gradient_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(supermajority_threshold__adaptive_gradient_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are descriptive, not tuned to the claim. Extractiveness 0.62: at the standing threshold the amendment rate falls far below the rate of durable majority-supported reforms, so a substantial share of the constraint's operation is denial of change rather than stabilization of it. Suppression 0.55: the mechanism is procedural rather than coercive; the threshold blocks outcomes, not speech or assembly, and is backed by ratification officials, courts, and the norm of constitutional compliance. Theater ratio 0.42: the consensus-safeguard justification does real work, but an increasing share of the rhetoric of deep consensus defends a height set by historical settlement and never revisited. Accessibility collapse 0.45: alternatives persist (ordinary legislation, judicial updating, informal amendment, subnational variation, exit), so the threshold narrows rather than closes the option set. Resistance 0.55: reform movements, convention campaigns, and scholarly critique actively contest it. The temporal series runs on one shared grid (T = 0, 6, 12, 18, 24, 30) for both tracked metrics: extractiveness rises from 0.40 to 0.62 as the amendment rate decays relative to demand, and the theater ratio rises from 0.18 to 0.42 as the intrinsic justification outlives its performance. Suppression is treated as static (this interval traces no enforcement-capacity change) and is deliberately not given a series. Structural delta for this reading: the threshold's sign is context-dependent, protective below the consensus formation rate and extractive above it, so the constraint must be modeled as holding both functions at once, not as one function with noise.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently from the same structure. From the blocking minority's seat the threshold is protective coordination: it guarantees that a durable minority is not overrun between elections, and its effective extraction is damped toward the beneficiary end. From the reform majority's seat the identical rule is a wall: cost is imposed, exit is constrained rather than trapped (ordinary politics remains), and effective extraction is amplified. From the future-generation seat there is no exit at all; with trapped exit and universal scope the engine's derivation should place it nearest the full-target end, where the arrangement is pure extraction. The administrators sit near symmetric: they sustain the arrangement and bear its legitimacy risk. The scholar is analytical and outside the derivation. The divergence is not noise in the measurement; it is the object the measurement exists to record, and it is what distinguishes this reading from one that would see a single type at every seat.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations carry the coordination claim: blocking minorities and status quo incumbents are unharmed by the threshold and receive its protection, so they derive to low d and damped chi. The victim declarations carry the extraction claim: reform majorities are moderately targeted (constrained exit keeps them short of the trapped end), and future generations are fully targeted (trapped exit, universal scope, no voice). Administrators are neither, so their seat derives from the power atom rather than from beneficiary or victim data. I use no directionality overrides: the structural declarations already distinguish the seats, and an override would substitute my judgment for the derivation the story is supposed to feed.
 *
 * MANDATROPHY ANALYSIS:
 *   The three-way classification is what prevents mislabeling. A safeguard-only reading would see the real coordination function and stop at rope, missing the denial of consensus-supported reform. A veto-only reading would see the extraction and stop at snare, missing that settlements do hold longer and that defeated coalitions do accept outcomes. The calibration reading requires both to be evidenced: if the threshold never binds consensus-supported reform, the extraction component collapses to rope; if the stability benefit is shown to be pure cover, it collapses to snare. The piton misread is the other trap: a very low amendment rate can look like a vestigial institution kept up theatrically, but the founding problem (durability across cycles) is live, gains are concentrated in identifiable seats, and the theater ratio (0.42) is below the halfway mark, so inertia-maintenance is not the primary story. Mandatrophy would be the correct verdict only if the durability problem were dead while the threshold persisted; the evidence does not say that.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading (adaptive_gradient_reading) of the supermajority_threshold kernel. Where is the disagreement between readings located, and what would a sibling reading change structurally?',
    'Compare the readings on the same referent with the same measurement: consensus_safeguard_reading takes the threshold''s depth requirement as intrinsically legitimate (low epsilon, coordination side); minoritarian_veto_reading takes the same structure as entrenchment of privilege (high epsilon, extraction side); this reading takes the sign to be a function of height relative to measured consensus formation and reversibility cost. Calibration data (amendment rates against durable majority support, policy reversal costs) discriminate between them.',
    'If the threshold tracks consensus formation, this reading converges with the safeguard reading; if it systematically exceeds it, this reading converges with the veto reading. The reading is not a compromise between siblings but a measurement program whose outcome decides between them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel contest and how sibling readings differ structurally from this one.').

omega_variable(
    consensus_formation_rate_measurability,
    'Can social consensus formation rates and reversibility costs be measured independently of the threshold they are supposed to calibrate?',
    'Comparative data: amendment frequency across jurisdictions with different thresholds, long-run opinion series on proposed reforms, estimates of policy reversal cost, and natural experiments where thresholds were changed.',
    'If measurable, threshold height can be evidence-based and the current regime is exposed as uncalibrated, raising the extraction estimate. If not measurable in principle, this reading loses its distinguishing claim and collapses toward the intrinsic-justification reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consensus_formation_rate_measurability, empirical, 'Whether the calibration standard this reading demands is empirically available.').

omega_variable(
    threshold_heterogeneity_by_subject,
    'Is one threshold height correct for all subjects, or should thresholds vary by reversibility (rights, procedure, budget, ordinary law)?',
    'Cross-jurisdiction comparison of differentiated threshold schedules (subject-specific referendum requirements, entrenched clauses) against uniform ones, using amendment and reversal outcomes.',
    'If differentiation outperforms uniformity, the constraint is really a schedule and decomposes into several sub-thresholds, each needing its own epsilon; the current uniform threshold would then be a composite that misstates the extraction at every point.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(threshold_heterogeneity_by_subject, empirical, 'Whether the threshold is one constraint or a schedule of them.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(supermajority_threshold__adaptive_gradient_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(supe_tr_t0, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(supe_tr_t6, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(supe_tr_t12, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement(supe_tr_t18, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(supe_tr_t24, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(supe_tr_t30, supermajority_threshold__adaptive_gradient_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(supe_be_t0, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(supe_be_t6, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(supe_be_t12, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(supe_be_t18, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(supe_be_t24, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(supe_be_t30, supermajority_threshold__adaptive_gradient_reading, base_extractiveness, 30, 0.62).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(supermajority_threshold__adaptive_gradient_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(supermajority_threshold__adaptive_gradient_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(supermajority_threshold__adaptive_gradient_reading, supermajority_threshold__consensus_safeguard_reading).
narrative_ontology:affects_constraint(supermajority_threshold__adaptive_gradient_reading, supermajority_threshold__minoritarian_veto_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the supermajority_threshold kernel decomposes into readings sharing one referent (the standing threshold arrangement) but assigning different epsilon by each reading's lights: the consensus-safeguard reading asserts intrinsic legitimacy (low epsilon), the minoritarian-veto reading asserts entrenchment of privilege (high epsilon), and this adaptive-gradient reading asserts context-dependent performance (moderate epsilon that rises with miscalibration). They are linked rather than merged because one story would have to average across incompatible epsilon values, violating epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
