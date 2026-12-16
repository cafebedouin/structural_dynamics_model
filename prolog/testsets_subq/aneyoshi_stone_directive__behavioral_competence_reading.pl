% ============================================================================
% CONSTRAINT STORY: aneyoshi_stone_directive__behavioral_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_stone_directive__behavioral_competence_reading, []).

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
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: aneyoshi_stone_directive__behavioral_competence_reading
 *   human_readable: Aneyoshi Tsunami Stone as Binding Land-Use Constraint (Behavioral Competence Reading)
 *   domain: disaster_anthropology/institutional_memory/land_use_governance
 *
 * SUMMARY:
 *   Above the hamlet of Aneyoshi, on the Sanriku coast, a stone erected after
 *   the 1933 Showa tsunami tells descendants not to build below that point.
 *   For seventy-eight years no tsunami tested the directive and no authority
 *   validated it: no agency certified the line, no court enforced it, no
 *   survey fixed it. The hamlet kept it through schooling, ritual attention,
 *   and the ordinary land-use decisions of households who could have taken
 *   the flat ground below. In 2011 the Tohoku tsunami reached the stone's
 *   line and the houses above it stood. This is one reading of the
 *   aneyoshi_stone_directive kernel: the behavioral-competence reading, which
 *   holds that the directive remained binding and that its authority came
 *   from its correspondence to the physical inundation limit rather than from
 *   enforcement. The sibling reading, commemorative_husk_reading, holds that
 *   the stone had become a memorial artifact whose directive lost behavioral
 *   force in the inter-catastrophe period; the two are separate constraints,
 *   not one averaged story.
 *
 * KEY AGENTS:
 *   - aneyoshi_households: custodian and practitioner (moderate/constrained) â keeps the stone and the uphill settlement, applies the line to building decisions
 *   - miyako_city_administration: formal authority (institutional/constrained) â zoning, reconstruction, heritage designation; cannot alter the inundation geometry
 *   - disaster_memory_scholars: analytical observer (analytical/analytical) â comparative research across the Sanriku stones
 *   - descendant_generation: absent addressee (powerless/constrained) â bound by the inscription, not consulted when it is invoked
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_stone_directive__behavioral_competence_reading, 0.05).
domain_priors:suppression_score(aneyoshi_stone_directive__behavioral_competence_reading, 0.1).
domain_priors:theater_ratio(aneyoshi_stone_directive__behavioral_competence_reading, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, extractiveness, 0.05).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, accessibility_collapse, 0.86).
narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, resistance, 0.12).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_stone_directive__behavioral_competence_reading, mountain).
narrative_ontology:human_readable(aneyoshi_stone_directive__behavioral_competence_reading, "Aneyoshi Tsunami Stone as Binding Land-Use Constraint (Behavioral Competence Reading)").
narrative_ontology:topic_domain(aneyoshi_stone_directive__behavioral_competence_reading, "disaster_anthropology/institutional_memory/land_use_governance").

domain_priors:emerges_naturally(aneyoshi_stone_directive__behavioral_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_stone_directive__behavioral_competence_reading, '1d27c265-7595-4680-abfe-ceb491e16862').
narrative_ontology:cs_kernel_codification('1d27c265-7595-4680-abfe-ceb491e16862', fixed_text).
narrative_ontology:cs_authority_grounding('1d27c265-7595-4680-abfe-ceb491e16862', practice).
narrative_ontology:cs_interpretation_layer_present('1d27c265-7595-4680-abfe-ceb491e16862').
narrative_ontology:cs_reading_relation('1d27c265-7595-4680-abfe-ceb491e16862', aneyoshi_stone_directive__commemorative_husk_reading, coexists_with).
narrative_ontology:cs_axiom('1d27c265-7595-4680-abfe-ceb491e16862', foundational, directive_tracks_physical_inundation_limit).
narrative_ontology:cs_axiom_status(directive_tracks_physical_inundation_limit, holdable).
narrative_ontology:cs_axiom_grounding('1d27c265-7595-4680-abfe-ceb491e16862', directive_tracks_physical_inundation_limit, empirically_contingent).
narrative_ontology:cs_axiom('1d27c265-7595-4680-abfe-ceb491e16862', foundational, intergenerational_transmission_sustains_binding_force).
narrative_ontology:cs_axiom_status(intergenerational_transmission_sustains_binding_force, holdable).
narrative_ontology:cs_axiom_grounding('1d27c265-7595-4680-abfe-ceb491e16862', intergenerational_transmission_sustains_binding_force, conventional).
narrative_ontology:cs_reference_frame('1d27c265-7595-4680-abfe-ceb491e16862', binding_customary_land_use_prohibition).
narrative_ontology:cs_drift_state('1d27c265-7595-4680-abfe-ceb491e16862', post_2011_reappraisal, gap(revival_pressure, minor, true)).
narrative_ontology:cs_created_at('1d27c265-7595-4680-abfe-ceb491e16862', '').
narrative_ontology:cs_kernel_id(aneyoshi_stone_directive__behavioral_competence_reading, aneyoshi_stone_directive).

% --- Structural relationships ---
% No enrichment needed. As a Mountain (physical limit), this constraint does
% not have beneficiaries or victims in the structural sense.

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The families whose houses stand on the slope above the stone. They keep the stone clear, teach its line to their children, and measure each building decision against it. The site is steep and far from the harbor, the shops, and the flat land below; nothing flows to them from keeping the rule. They could build below the line or move to the city, and some households have done so, which leaves the rule to be kept by fewer people each generation.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__behavioral_competence_reading, aneyoshi_households, agenda_setter,
    moderate, generational, constrained, local).

% Holds formal land-use and reconstruction authority over the district. After 2011 it promotes relocation to higher ground and administers the rebuilding of coastal communities; it treats the stone as cultural heritage and can zone or permit construction below the line if a household applies. It cannot change the inundation geometry, and its plans must work with or against a customary rule kept by a shrinking hamlet.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__behavioral_competence_reading, miyako_city_administration, agenda_setter,
    institutional, generational, constrained, regional).

% Compare the Sanriku stones across hamlets: some communities kept the line, others treated the markers as monuments and rebuilt below them. They read Aneyoshi as a test case for whether the directive or the terrain did the work, and their accounts are the evidence on which the kernel contest turns.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__behavioral_competence_reading, disaster_memory_scholars, observer,
    analytical, generational, analytical, national).

% The people the stone will bind but does not consult. If they were at the table they might ask for flat land, a harbor, or a school within walking distance; they inherit an uphill site and a rule made by people who saw the water. They are addressed by the inscription and have no seat when it is invoked.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_directive__behavioral_competence_reading, descendant_generation, excluded,
    powerless, generational, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(aneyoshi_stone_directive__behavioral_competence_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps settlement above the inundation line without requiring each generation to have witnessed a tsunami: the stone fixes one shared reference point so that a household's building decision, a school lesson, and a hamlet's consent all point to the same line.
% TRANSFER_FUNCTION: Moves hazard knowledge across time from the witnesses of 1896 and 1933 to descendants who have seen nothing. It moves no money, no labor, and no status between parties; post-2011 visitors and heritage attention are a separate flow that the directive does not carry.
% ABSENT_VOICES: The generation the stone binds but does not consult, which may want flat land, a harbor, or a school within walking distance. Also absent: the households of neighboring hamlets who read their own markers as memorials and rebuilt below them; their experience is the husk reading's evidence and is not present at Aneyoshi's stone.
% DISAPPEARANCE_RATIONALE: The physical limit would be unaffected: if the stone vanished, the sea would still reach the same line, so in that sense nothing rearranges. But the shared reference point that lets each generation find the line without witnessing a flood would be gone, and in hamlets where the markers lost that force, houses appeared below them. The parties dispute whether the stone or the terrain is doing the work, and this reading holds that the stone is competent precisely because it tracks the terrain, which makes the disappearance question split rather than settle.
% FOUNDING_PROBLEM: The 1896 Meiji and 1933 Showa tsunamis destroyed Sanriku hamlets that had grown down toward the bays; survivors needed a way to keep their descendants from rebuilding in the inundation zone across generations that would have no memory of the water.
% FOUNDING_PROBLEM_CORROBORATION: The 2011 inundation corroborates the problem from outside the hamlet: the water reached the line at Aneyoshi while houses below markers elsewhere were destroyed, and coastal hazard science and the city's reconstruction planning attest the same exposure. No party attests it from a beneficiary set, because no one collects from compliance.
narrative_ontology:disappearance_verdict(aneyoshi_stone_directive__behavioral_competence_reading, contested).
narrative_ontology:founding_problem_status(aneyoshi_stone_directive__behavioral_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_stone_directive__behavioral_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_stone_directive__behavioral_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_stone_directive__behavioral_competence_reading, 0.05, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_stone_directive__behavioral_competence_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, ExtMetricName, E),
    domain_priors:suppression_score(aneyoshi_stone_directive__behavioral_competence_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(aneyoshi_stone_directive__behavioral_competence_reading),
    narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(aneyoshi_stone_directive__behavioral_competence_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(aneyoshi_stone_directive__behavioral_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.05 at the interval end) because the directive transfers nothing between parties: it moves no money, labor, or status, and the only cost of compliance is terrain friction (the walk uphill, the steep plots), which the geography imposes whether or not the stone stands. Suppression is likewise low (0.10): no one is coerced, and the alternative of building below is not blocked by force but by the hazard itself, with the hamlet's opinion the only social pressure. Accessibility collapse is high (0.86) because once the inundation is understood the low ground is not a real alternative for a household that wants to survive; it is not 1.0 because flat land remains attractive and people elsewhere did build below markers. Resistance is low (0.12): convenience, consolidation, and the shrinking population press toward the low ground. Theater is low (0.12): school visits and memorial attention transmit the line rather than merely display it, though post-2011 heritage attention raises the performative share. The measurements run on one shared time grid, 0 = 1934 (stone erected), 78 = 2012 (post-2011 reappraisal).
 *
 * PERSPECTIVAL GAP:
 *   From the households' seat the stone is a practical boundary renewed each generation; from the city administration's seat it is heritage that can be zoned around while exposure is handled by engineering and relocation policy; from the scholars' seat it is a test case in a contest between memory and terrain; from the descendant's seat it is an obligation incurred by others. The engine computes these divergences from the structural data; this reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary or victim is declared because the directive transfers nothing: no agent collects from another's compliance and no agent is coerced into it. The households sit near symmetric: they bear the slope and receive the safety that the terrain gives anyone above the line. Their constrained exit pushes them slightly toward the target side because leaving the hamlet is costly. The city administration is symmetric: it holds formal authority but cannot alter the inundation geometry. Scholars sit at the analytical end and descendants at the constrained end. Because the constraint is a mountain, every seat's effective extraction stays near the floor regardless of seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the directive's mandate outlived its function during seventy-eight years without a tsunami. This reading says no: the function is hazard transmission, the hazard never lapsed, and a quiet interval is not evidence of atrophy. The husk reading says yes: without repetition the mandate became commemorative. The classification separates them structurally rather than rhetorically: an atrophied arrangement would show rising theater, diffuse costs with an administrator unable to change it, and no effect on land use; this reading shows low theater, no concentrated beneficiary, and a practice that governed where houses were built. The omega kernel_reading_contest keeps the empirical question open, since the same quiet interval is compatible with both readings.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the stone is structurally true: that the directive retained binding behavioral force for seventy-eight years, or that it decayed into a memorial husk?',
    'Independent evidence of behavioral force: land-use records of refused or approved construction below the line, school curricula and their use, household testimony about when the rule was invoked, compared with hamlets where the markers were treated as memorials.',
    'If the husk reading holds, the constraint''s operative structure shifts from a low-extraction natural-fact arrangement toward an inertial, theatrical one, and the competence claim becomes a cover story for a mandate that outlived its function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, empirical, 'The kernel contest between behavioral competence and commemorative husk.').

omega_variable(
    validation_vs_transmission,
    'Was the directive''s retention maintained by its correspondence to the physical limit, or by communal transmission practices (schooling, ritual, land tenure) that would have held regardless of correspondence?',
    'Comparative cases: hamlets with equally accurate markers that lost observance, versus Aneyoshi; interview data on where the rule was invoked in building decisions.',
    'If transmission alone explains retention, the constraint is a coordination arrangement with real beneficiaries among the households rather than a mountain with none, and the beneficiary structure (not the extraction level) would change.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(validation_vs_transmission, conceptual, 'Whether fidelity to the physical limit or social transmission explains retention.').

omega_variable(
    no_beneficiary_claim,
    'Does anyone collect from the directive''s operation, now or after 2011?',
    'Trace flows: visitor and tourism revenue, heritage-designation funding, land values above and below the line, reconstruction subsidies for upland relocation.',
    'If post-2011 heritage attention creates a beneficiary (tourism, memorial institutions, upland property interests), the mountain reading''s no-beneficiary claim erodes and the story moves toward a false-summit structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(no_beneficiary_claim, empirical, 'Whether heritage attention after 2011 creates a beneficiary of the directive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_stone_directive__behavioral_competence_reading, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(aney_tr_t13, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 13, 0.06).
narrative_ontology:measurement(aney_tr_t26, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 26, 0.08).
narrative_ontology:measurement(aney_tr_t39, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 39, 0.09).
narrative_ontology:measurement(aney_tr_t52, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 52, 0.1).
narrative_ontology:measurement(aney_tr_t65, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 65, 0.11).
narrative_ontology:measurement(aney_tr_t78, aneyoshi_stone_directive__behavioral_competence_reading, theater_ratio, 78, 0.12).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 0, 0.03).
narrative_ontology:measurement(aney_be_t13, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 13, 0.03).
narrative_ontology:measurement(aney_be_t26, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 26, 0.04).
narrative_ontology:measurement(aney_be_t39, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 39, 0.04).
narrative_ontology:measurement(aney_be_t52, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 52, 0.05).
narrative_ontology:measurement(aney_be_t65, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 65, 0.05).
narrative_ontology:measurement(aney_be_t78, aneyoshi_stone_directive__behavioral_competence_reading, base_extractiveness, 78, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(aneyoshi_stone_directive__behavioral_competence_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_stone_directive__behavioral_competence_reading, information_standard).
narrative_ontology:affects_constraint(aneyoshi_stone_directive__behavioral_competence_reading, commemorative_husk_reading).

% DUAL FORMULATION NOTE:
% The Aneyoshi stone decomposes into two readings of one kernel: this behavioral-competence reading (the directive stayed binding and indexes a physical limit, so the constraint is mountain-like with no beneficiary) and the commemorative-husk reading (the stone is a memorial artifact whose directive lost force during the inter-catastrophe period). They share a referent but not an epsilon-structure, so they are linked as family members rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
