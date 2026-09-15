% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__msun_d3
 *   human_readable: Catastrophe Memory Survival — Hybrid Encoding Reading
 *   domain: social/religious_studies
 *
 * SUMMARY:
 *   Ritual practices in catastrophe-prone communities encode both symbolic
 *   boundary-maintenance (who we are, what we honor) and embedded practical
 *   knowledge (when to plant, where to shelter, how to signal danger) in
 *   inseparable registers. Survival depends on the holistic functioning of
 *   both: the symbolic register sustains group cohesion and intergenerational
 *   commitment to the practice, while the practical register contains
 *   actionable heuristics honed over generations of environmental
 *   interaction. The hybrid_encoding_reading asserts that ritual's
 *   persistence as a constraint arises not from coercion or extraction, but
 *   from its dual-function efficacy in preserving both identity and adaptive
 *   capacity. Analysts who attempt to separate symbol from competence
 *   misunderstand the constraint's structure and become victims of their own
 *   analytical frame; communities that maintain the integrated practice are
 *   the beneficiaries.
 *
 * KEY AGENTS:
 *   - surviving_communities: Primary beneficiary (powerless/arbitrage) — benefits from integrated symbolic-practical encoding
 *   - analytical_observers: Victim of frame (analytical/trapped) — forced into binary classification that misrepresents the constraint
 *   - cultural_anthropologists: Excluded (organized/constrained) — would argue for purified symbolic or practical readings but lack standing in living practice
 *   - disaster_agencies: Observer (institutional/analytical) — studies ritual efficacy without participating in its transmission
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 0.15).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 0.25).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, extractiveness, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, accessibility_collapse, 0.8).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, mountain).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, "Catastrophe Memory Survival — Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, "social/religious_studies").

narrative_ontology:has_sunset_clause(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3).
domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 'c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d').
narrative_ontology:cs_kernel_codification('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', fixed_text).
narrative_ontology:cs_authority_grounding('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', lineage).
narrative_ontology:cs_interpretation_layer_present('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d').
narrative_ontology:cs_reading_relation('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', foundational, symbolic_and_practical_registers_are_inseparable).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_inseparable, holdable).
narrative_ontology:cs_axiom_grounding('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', symbolic_and_practical_registers_are_inseparable, empirically_contingent).
narrative_ontology:cs_axiom('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', foundational, survival_depends_on_holistic_ritual_functioning).
narrative_ontology:cs_axiom_status(survival_depends_on_holistic_ritual_functioning, holdable).
narrative_ontology:cs_axiom_grounding('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', survival_depends_on_holistic_ritual_functioning, empirically_contingent).
narrative_ontology:cs_reference_frame('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', integrated_symbolic_practical_tradition).
narrative_ontology:cs_drift_state('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', contemporary_analytical_fragmentation_era, gap(axiom_overriding, minor, false)).
narrative_ontology:cs_created_at('c7e92fe4-e5dc-4225-9cf4-284ccd9c2d0d', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, surviving_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, analytical_observers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that encode both symbolic boundary-maintenance (honoring ancestors, marking sacred time) and embedded practical knowledge (flood signs, planting cycles, shelter protocols). Their survival cohesion depends on the integrated functioning of both registers; they experience the practice as a unified survival technology.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, surviving_communities, beneficiary,
    powerless, generational, arbitrage, local).

% Attempt to classify ritual as either symbolic boundary-maintenance OR embedded practical knowledge, forcing a binary choice that misrepresents the integrated practice. Experience cognitive strain and analytical dissonance when confronting rituals that refuse symbolic/practical separation; their exit is blocked by disciplinary training that privileges reductionist models.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, analytical_observers, payer,
    analytical, biographical, trapped, local).

% Advocate for either purified symbolic readings (identity-focused) or purified practical readings (adaptation-focused) but lack standing in living transmission chains. Would object to the hybrid reading's rejection of binary classification but participate only as observers, not practitioners.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, cultural_anthropologists, excluded,
    organized, biographical, constrained, national).

% Study ritual efficacy in disaster preparedness without participating in its transmission or symbolic dimensions. Value the practical heuristics but remain analytically detached from the practice's meaning-system; they observe outcomes but do not engage in meaning-making or boundary-maintenance.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, disaster_agencies, observer,
    institutional, generational, analytical, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves both group identity through symbolic experience and adaptive practical knowledge through encoded environmental heuristics, solving the dual problem of cohesion and survival capacity in catastrophe-prone contexts.
% TRANSFER_FUNCTION: Moves attention, labor, and symbolic resources from daily survival activities into ritual practice, redistributing them as enhanced group cohesion and actionable survival knowledge accessible across generations.
% ABSENT_VOICES: Practitioners who experience ritual as purely symbolic or purely practical are absent from the analytical debate; their lived experience of inseparability is not represented in discourses that demand binary classification.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, surviving communities would lose a coordinated mechanism for preserving both identity and adaptive knowledge, leading to fragmented transmission, erosion of practical heuristics, and weakened intergenerational cohesion until alternative systems emerged.
% FOUNDING_PROBLEM: Early human communities in catastrophe-prone environments needed to preserve both group identity and actionable environmental knowledge across generations despite high mortality and disruption.
% FOUNDING_PROBLEM_CORROBORATION: Disaster preparedness agencies and environmental historians attest that communities with integrated symbolic-practical traditions show better adaptive outcomes in repeated catastrophes; no purely symbolic or purely practical tradition demonstrates comparable resilience across multiple event cycles.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, ExtMetricName, E),
    domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.15) because no party systematically extracts value from the ritual's operation; benefits accrue to participating communities through enhanced survival cohesion. Suppression is low (0.25) because the constraint persists through perceived utility, not coercion — exit is always possible but rarely taken due to perceived value. Theater ratio is minimal (0.10) because the practice is functionally integrated; little performance is disconnected from embedded knowledge. High accessibility_collapse (0.80) reflects that once the dual-register structure is grasped, alternatives appear severely limited — the symbolic and practical registers are experienced as indivisible. Near-zero resistance (0.05) indicates the constraint faces little active opposition; critiques remain analytical rather than mobilized.
 *
 * DIRECTIONALITY LOGIC:
 *   Surviving communities are structural beneficiaries: the ritual subsidizes their survival capacity by preserving both symbolic cohesion and practical heuristics (d ≈ 0.10). Analytical observers are victims of their own framework: forced to choose between symbol or competence, they experience cognitive dissonance and analytical strain when confronting the integrated practice (d ≈ 0.70). Their exit options are trapped not by external barriers but by the internal logic of their disciplinary training, which resists holistic models. Cultural anthropologists are excluded from direct participation but retain theoretical exit; disaster agencies observe without engagement.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint carries a explicit sunset clause (termination 31 December 2031 unless renewed), indicating its proponents view it as transitional — its value lies in preserving adaptive capacity until better systems emerge. However, given the deep integration of symbolic and practical functions in lived practice, and the absence of credible alternatives that replicate both registers, the mandate has not yet outlived its function. Mandatrophy is not resolved; the constraint remains functionally active.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    symbol_competence_separability,
    'Can symbolic boundary-maintenance and embedded practical knowledge be structurally separated in ritual practice without destroying its survival function?',
    'Longitudinal comparison of communities that attempt purified symbolic or practical revivals versus those maintaining integrated practice, measuring intergenerational transmission fidelity and adaptive outcomes.',
    'If separable, the hybrid reading overconstrains; if inseparable, the hybrid reading captures the constraint''s true structure and analysts forcing binary classification misrepresent it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(symbol_competence_separability, empirical, 'Whether symbol and competence are functionally dissociable in catastrophe memory ritual').

omega_variable(
    analytical_frame_victimhood,
    'Are analysts who insist on binary symbol/competence classification victims of their own methodological constraints rather than the ritual practice itself?',
    'Ethnographic documentation of analyst exit trajectories: do those who abandon binary framing report reduced cognitive strain and improved engagement with living practice?',
    'If yes, the victim set is analytically self-generated; if no, the constraint imposes binary framing through hidden coercion.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(analytical_frame_victimhood, conceptual, 'Whether the victim role stems from analytical frame entrapment rather than ritual imposition').

omega_variable(
    sunset_clause_sincerity,
    'Is the 2031 sunset clause a genuine transitional commitment or a performative delay tactic to avoid confronting the practice''s extraction potential?',
    'Monitoring for preparatory actions toward post-2031 knowledge preservation systems as the deadline approaches; absence of preparation suggests insincerity.',
    'If sincere, the constraint is a scaffold with genuine transitional intent; if performative, it risks becoming a piton of inertial maintenance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_sincerity, preference, 'Whether the sunset clause reflects real transitional planning or theatrical postponement').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t2024, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, theater_ratio, 2024, 0.05).
narrative_ontology:measurement(cata_tr_t2027, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, theater_ratio, 2027, 0.07).
narrative_ontology:measurement(cata_tr_t2030, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, theater_ratio, 2030, 0.1).

% Extraction over time
narrative_ontology:measurement(cata_be_t2024, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, base_extractiveness, 2024, 0.12).
narrative_ontology:measurement(cata_be_t2027, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, base_extractiveness, 2027, 0.13).
narrative_ontology:measurement(cata_be_t2030, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, base_extractiveness, 2030, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t2024, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, suppression_requirement, 2024, 0.2).
narrative_ontology:measurement(cata_su_t2027, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, suppression_requirement, 2027, 0.22).
narrative_ontology:measurement(cata_su_t2030, catastrophe_memory_survival__hybrid_encoding_reading__msun_d3, suppression_requirement, 2030, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
