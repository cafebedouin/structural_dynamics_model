% ============================================================================
% CONSTRAINT STORY: supermajority_threshold__consensus_safeguard_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_supermajority_threshold__consensus_safeguard_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: supermajority_threshold__consensus_safeguard_reading
 *   human_readable: Article V Supermajority Amendment Threshold (Consensus Safeguard Reading)
 *   domain: constitutional_theory/institutional_design
 *
 * SUMMARY:
 *   Article V of the US Constitution requires two-thirds of both chambers of
 *   Congress (or a convention called by two-thirds of the states) to propose
 *   an amendment, and ratification by three-fourths of the states. This story
 *   authors the consensus-safeguard reading of that arrangement: the barrier
 *   is a democratic quality filter that ensures constitutional change
 *   reflects deep, persistent, trans-sectional consensus rather than
 *   transient majoritarian passion, so that rights, institutional powers, and
 *   the text itself remain durable across electoral cycles. On this reading
 *   the barrier is coordination: it produces a stable constitutional order
 *   for a diffuse public, protects minority rights against passing
 *   majorities, and forces would-be amenders into broad coalitions.
 *   Change-seekers bear real costs, but this reading holds those costs to be
 *   the price of durability rather than extraction from a victim class. The
 *   claim and the metrics are authored independently: if the engine computes
 *   a more extractive type from the numbers, that divergence is the
 *   measurement the story exists to take.
 *
 * KEY AGENTS:
 *   - constitutional_continuity_public: diffuse polity that receives durable rules (organized/constrained)
 *   - minority_rights_holders: protection-dependent groups (powerless/constrained)
 *   - amendment_seeking_coalitions: change coalitions that bear the barrier's cost (moderate/constrained)
 *   - amendment_proposing_congress: first gate, two-thirds of each chamber (institutional/constrained)
 *   - state_ratification_legislatures: thirty-eight-state ratification gate (institutional/constrained)
 *   - sparsely_populated_states: low-population states whose per-capita weight the ratification rule amplifies (institutional/constrained)
 *   - constitutional_courts: boundary adjudication and the informal-change channel (institutional/analytical)
 *   - future_generations: inheritors with no seat (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(supermajority_threshold__consensus_safeguard_reading, 0.4).
domain_priors:suppression_score(supermajority_threshold__consensus_safeguard_reading, 0.3).
domain_priors:theater_ratio(supermajority_threshold__consensus_safeguard_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(supermajority_threshold__consensus_safeguard_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(supermajority_threshold__consensus_safeguard_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(supermajority_threshold__consensus_safeguard_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(supermajority_threshold__consensus_safeguard_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(supermajority_threshold__consensus_safeguard_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(supermajority_threshold__consensus_safeguard_reading, rope).
narrative_ontology:human_readable(supermajority_threshold__consensus_safeguard_reading, "Article V Supermajority Amendment Threshold (Consensus Safeguard Reading)").
narrative_ontology:topic_domain(supermajority_threshold__consensus_safeguard_reading, "constitutional_theory/institutional_design").

domain_priors:requires_active_enforcement(supermajority_threshold__consensus_safeguard_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(supermajority_threshold__consensus_safeguard_reading, 'cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e').
narrative_ontology:cs_kernel_codification('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', fixed_text).
narrative_ontology:cs_authority_grounding('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', lineage).
narrative_ontology:cs_interpretation_layer_present('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e').
narrative_ontology:cs_reading_relation('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', supermajority_threshold__minoritarian_veto_reading, coexists_with).
narrative_ontology:cs_reading_relation('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', supermajority_threshold__adaptive_gradient_reading, influences).
narrative_ontology:cs_axiom('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', foundational, barrier_filters_transient_majorities).
narrative_ontology:cs_axiom_status(barrier_filters_transient_majorities, holdable).
narrative_ontology:cs_axiom_grounding('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', barrier_filters_transient_majorities, empirically_contingent).
narrative_ontology:cs_axiom('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', foundational, durable_consensus_is_the_legitimacy_condition_for_amendment).
narrative_ontology:cs_axiom_status(durable_consensus_is_the_legitimacy_condition_for_amendment, holdable).
narrative_ontology:cs_axiom_grounding('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', durable_consensus_is_the_legitimacy_condition_for_amendment, deontological).
narrative_ontology:cs_reference_frame('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', durable_consensus_filter).
narrative_ontology:cs_drift_state('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('cb9d26ff-47aa-45fd-9afa-6cb0a27a4f2e', '').
narrative_ontology:cs_kernel_id(supermajority_threshold__consensus_safeguard_reading, supermajority_threshold).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(supermajority_threshold__consensus_safeguard_reading, constitutional_continuity_public).
narrative_ontology:constraint_beneficiary(supermajority_threshold__consensus_safeguard_reading, minority_rights_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(supermajority_threshold__consensus_safeguard_reading, amendment_seeking_coalitions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The diffuse polity that inherits a durable constitutional framework: rights, institutional powers, and expectations stay fixed across shifting electoral majorities. It receives reliability and protection from transient passion, and it also lives under rules it may now oppose, since its only exit runs through the same supermajority that protects it.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, constitutional_continuity_public, beneficiary,
    organized, generational, constrained, national).

% Groups whose constitutional protections are only as durable as the amendment threshold: their rights cannot be repealed by a transient majority. They depend on the same barrier that also protects provisions they oppose, and they have no independent means of defending it or of exiting the constitutional order.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, minority_rights_holders, beneficiary,
    powerless, generational, constrained, national).

% Coalitions that try to assemble two-thirds of both chambers and three-fourths of the states to change the text. They bear the delay, the repeated defeats, and the need to sustain consensus across election cycles; their alternatives are judicial interpretation, ordinary legislation, or state-level action, each of which produces less durable change.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, amendment_seeking_coalitions, payer,
    moderate, biographical, constrained, national).

% Two-thirds of each chamber must propose an amendment (or two-thirds of states must call a convention). Members hold the first gate: proposals can be bottled up indefinitely in committee, and many amendment votes are staged for their symbolic value rather than advanced toward ratification.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, amendment_proposing_congress, agenda_setter,
    institutional, generational, constrained, national).

% Thirty-eight state legislatures (or conventions) must ratify any proposed change, so each one holds a veto over the whole. They administer a procedure they are also subject to, and their individual refusal is sufficient to block. Their leverage is preserved by the threshold itself.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, state_ratification_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% A bloc of low-population states can in combination deny ratification: thirteen states, containing a small share of the national population, can in principle prevent the thirty-eight-state threshold from ever being met. Their per-capita weight is a structural fact of the ratification rule, and that weight is retained whether or not any particular amendment is at stake.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, sparsely_populated_states, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicate the procedure's boundaries (ratification deadlines, rescissions, convention questions) while generally treating the amendment count as a political question. They bear no direct cost from the threshold, but their doctrines determine how much of the burden it actually imposes, because change that Article V blocks can migrate into their own interpretations.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% Inherit the constitutional text and cannot participate in ratification. They have the strongest claim to object to rules they never consented to, but no seat in the procedure; their interests are represented only by arguments made on their behalf by others.
narrative_ontology:constraint_stakeholder(supermajority_threshold__consensus_safeguard_reading, future_generations, excluded,
    powerless, generational, trapped, national).

narrative_ontology:fixing_cost_class(supermajority_threshold__consensus_safeguard_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the intergenerational commitment problem: constitutional rules, rights, and institutional powers stay fixed across shifting electoral majorities so that people can rely on them, and would-be amenders are forced to build trans-sectional consensus instead of riding a transient plurality.
% TRANSFER_FUNCTION: Imposes delay and supermajority cost on change-seeking coalitions, preserving the existing constitutional allocation for whoever benefits from it; the benefit that flows back is durable rules for everyone under them. Agenda power over the constitutional text moves from simple majorities to broad coalitions and to the gatekeeping chambers and states.
% ABSENT_VOICES: Future generations, who inherit the text but cannot ratify, and the constituencies whose rights-protective amendments won large popular majorities and still failed (ERA supporters, residents of federally governed districts). They would argue that the barrier tracks the distribution of veto power rather than the depth of consensus, and they have no seat where that argument could be voted on.
% DISAPPEARANCE_RATIONALE: If the supermajority threshold vanished overnight, constitutional change would track ordinary majorities: rights and institutional arrangements currently insulated would become amendable within single electoral cycles, amendment proposals would multiply, and the line between constitutional and statutory law would erode. The federal structure would reorganize around whichever coalition held power.
% FOUNDING_PROBLEM: Constitutional rules must be durable enough to bind future majorities yet revisable in response to genuine, persistent consensus: a simple-majority amendment rule would make constitutional rights as changeable as statutes, while an impossible rule would make founding errors permanent.
% FOUNDING_PROBLEM_CORROBORATION: No one outside the benefiting structure attests that the current threshold is calibrated to the founding problem. Comparative constitutional scholarship and amendment-reform analysts, who do not collect from the barrier, attest that the durability problem is real while documenting that Article V is among the hardest amendment rules in the world; critics typically propose alternative supermajority designs rather than simple-majority amendment, which corroborates the founding problem while contesting whether the present threshold serves it.
narrative_ontology:disappearance_verdict(supermajority_threshold__consensus_safeguard_reading, world_rearranges).
narrative_ontology:founding_problem_status(supermajority_threshold__consensus_safeguard_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(supermajority_threshold__consensus_safeguard_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(supermajority_threshold__consensus_safeguard_reading, 'none', 1).
narrative_ontology:epsilon_provenance(supermajority_threshold__consensus_safeguard_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(supermajority_threshold__consensus_safeguard_reading_tests).
:- end_tests(supermajority_threshold__consensus_safeguard_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.40) rather than low or high: the barrier demonstrably blocks change (twenty-seven amendments in two and a third centuries, none in the last half-century except the belated twenty-seventh), and every blocked coalition pays a real cost, but no class is persistently targeted, since the same barrier has blocked conservative and progressive proposals in different eras, and the coordination benefit is genuine. Suppression is low (0.30) because there is no coercion and alternatives to Article V (judicial interpretation, ordinary legislation, state action) remain open: the threshold limits one channel, not all of them. Theater is substantial (0.40) because staged amendment votes, ratification campaigns, and convention applications that never reach a vote coexist with a procedure that did function repeatedly in the twentieth century. Accessibility collapse (0.45) and resistance (0.45) are mid-range for the same reason: alternatives persist and reform pressure is real but has not repudiated the procedure. The measurement series run on one shared grid (0, 10, 20, 30, 40, 50, 60, where 0 is 1965 and 60 is 2025): extraction rises as the amendment rate falls from the 1964-1971 wave to the post-1972 drought, and theater rises as symbolic amendment politics expands. The claimed type (rope) is this reading's structural assessment and was authored without tuning to the metrics.
 *
 * PERSPECTIVAL GAP:
 *   The same threshold computes differently by seat. From the continuity public's seat it is protection: durable rights and predictable institutions. From amendment-seeking coalitions it is blocked change: they experience the barrier as extraction because their preferred change fails while the status quo is preserved. From the ratification states it is gatekeeping power: their consent is the currency of the whole procedure. From future generations it is unconsented entrenchment. The engine derives each seat's type from power, exit, and directionality; this reading does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: constitutional_continuity_public and minority_rights_holders are subsidized by the arrangement (durable rules, protected rights) even though both are constrained in exit. Amendment-seeking coalitions sit nearer the target end: they bear delay and defeat with no mobile exit that produces equally durable change. Ratification states are structurally mixed: they hold gatekeeping leverage that the threshold preserves, so their derived directionality should be moderate rather than fully beneficiary or fully target. No overrides are authored because the beneficiary declarations plus exit options already carry this structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The threshold's founding mandate (durable consensus) has not atrophied into pure ceremony: real amendments passed in waves, and the procedure still disciplines amendment proposals. The mandatrophy risk is drift, not decay: if constitutional change continues to migrate into judicial and legislative channels, the formal procedure becomes a ritual wrapper around change that happens elsewhere. This reading keeps coordination credit where the function is real; the omegas record the alternative assessment where it is not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_consensus_safeguard,
    'Is the supermajority barrier a consensus filter, a minoritarian veto, or a calibratable gradient? This story authors only the consensus-safeguard reading.',
    'Compare blocked amendments'' popular support across eras: if blocked proposals lacked durable supermajoritarian support, or were later vindicated as transient, the consensus reading holds; if blocked proposals had persistent popular support and the blocking coalition was structurally distinct (small states, entrenched interests), the veto reading holds.',
    'If the veto reading holds, the same standing arrangement carries a higher epsilon and a specific victim set; this reading''s epsilon would be an underestimate and the constraint would classify nearer tangled_rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_consensus_safeguard, empirical, 'Kernel reading: consensus safeguard vs. minoritarian veto vs. adaptive gradient.').

omega_variable(
    blocking_episode_constraint_identity,
    'Does the threshold''s operation during salient blocking episodes constitute a different constraint than its normal operation?',
    'Measure epsilon separately for quiet periods and for blocking episodes (ERA, district representation, balanced-budget campaigns); if the values diverge by a wide margin, decompose into a normal-operation story and a blocking-episode story linked by network edges.',
    'If decomposed, this story''s no-victim structure survives for normal operation while the blocking-episode story would carry a victim set and a much higher epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(blocking_episode_constraint_identity, conceptual, 'Whether blocking episodes are a structurally distinct constraint.').

omega_variable(
    small_state_ratification_weight,
    'Is the disproportionate ratification weight of sparsely populated states federal consensus or entrenchment?',
    'Compute how many blocked amendments would have passed under population-weighted ratification, and whether the blocking bloc was geographically coherent.',
    'If blocking is systematically driven by a small-state bloc, extraction concentrates on a specific class and the veto reading''s structure applies rather than this one''s diffuse-benefit structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(small_state_ratification_weight, preference, 'Whether small-state weight expresses federal consensus or entrenches a minority.').

omega_variable(
    informal_amendment_displacement,
    'Has constitutional change migrated to judicial and legislative channels, so that the formal threshold no longer filters consensus but only redirects it?',
    'Count durable constitutional changes produced by court doctrine and statutes versus Article V over the same interval, and compare their durability.',
    'If displacement is substantial, the consensus filter operates on the wrong pipeline and the reading''s low-extraction claim is undermined without being refuted: the threshold would then preserve the form of consensus while other institutions do the changing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(informal_amendment_displacement, empirical, 'Informal amendment channels versus Article V.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(supermajority_threshold__consensus_safeguard_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(supe_tr_t0, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(supe_tr_t10, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(supe_tr_t20, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(supe_tr_t30, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 30, 0.23).
narrative_ontology:measurement(supe_tr_t40, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 40, 0.28).
narrative_ontology:measurement(supe_tr_t50, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 50, 0.34).
narrative_ontology:measurement(supe_tr_t60, supermajority_threshold__consensus_safeguard_reading, theater_ratio, 60, 0.4).

% Extraction over time
narrative_ontology:measurement(supe_be_t0, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(supe_be_t10, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(supe_be_t20, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 20, 0.27).
narrative_ontology:measurement(supe_be_t30, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 30, 0.31).
narrative_ontology:measurement(supe_be_t40, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 40, 0.34).
narrative_ontology:measurement(supe_be_t50, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 50, 0.37).
narrative_ontology:measurement(supe_be_t60, supermajority_threshold__consensus_safeguard_reading, base_extractiveness, 60, 0.4).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(supermajority_threshold__consensus_safeguard_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(supermajority_threshold__consensus_safeguard_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(supermajority_threshold__consensus_safeguard_reading, supermajority_threshold__minoritarian_veto_reading).
narrative_ontology:affects_constraint(supermajority_threshold__consensus_safeguard_reading, supermajority_threshold__adaptive_gradient_reading).

% DUAL FORMULATION NOTE:
% Kernel family: supermajority_threshold is read as consensus safeguard (this story), minoritarian veto, and adaptive gradient. The readings share the standing arrangement as referent but author different epsilon and different beneficiary/victim structures; each is a separate constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
