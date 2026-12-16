% ============================================================================
% CONSTRAINT STORY: zero_as_number_entry__universal_discovery_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zero_as_number_entry__universal_discovery_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    domain_priors:emerges_naturally/1,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: zero_as_number_entry__universal_discovery_reading
 *   human_readable: Zero as a Number (Universal Discovery Reading)
 *   domain: mathematics/history_of_ideas
 *
 * SUMMARY:
 *   Zero as a number is the additive identity and the empty place-holder of
 *   positional notation: x - x = 0 and 0 * x = 0 follow from the arithmetic
 *   operations themselves once subtraction and place value are admitted. This
 *   reading treats the constraint as a mathematical necessity: the concept
 *   was always available as a consequence of the operations, it was
 *   formalized first in the Indian mathematical tradition, and it reached
 *   Europe later through whatever mix of transmission and independent
 *   rediscovery the record supports. Priority of the holder does not affect
 *   ontological status: a number does not become a number because a
 *   particular tradition names it first. The interval runs from the earliest
 *   formal attestation (0) to contemporary historiography (30). Under this
 *   reading the constraint has no parties: no seat captures a gain from zero
 *   being a number and no seat bears a cost, so no beneficiary or victim set
 *   is declared.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zero_as_number_entry__universal_discovery_reading, 0.05).
domain_priors:suppression_score(zero_as_number_entry__universal_discovery_reading, 0.1).
domain_priors:theater_ratio(zero_as_number_entry__universal_discovery_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, extractiveness, 0.05).
narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zero_as_number_entry__universal_discovery_reading, mountain).
narrative_ontology:human_readable(zero_as_number_entry__universal_discovery_reading, "Zero as a Number (Universal Discovery Reading)").
narrative_ontology:topic_domain(zero_as_number_entry__universal_discovery_reading, "mathematics/history_of_ideas").

domain_priors:emerges_naturally(zero_as_number_entry__universal_discovery_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zero_as_number_entry__universal_discovery_reading, '48bdf9af-b7f6-4442-b7a8-e50219760314').
narrative_ontology:cs_kernel_codification('48bdf9af-b7f6-4442-b7a8-e50219760314', formalized).
narrative_ontology:cs_authority_grounding('48bdf9af-b7f6-4442-b7a8-e50219760314', expertise).
narrative_ontology:cs_reading_relation('48bdf9af-b7f6-4442-b7a8-e50219760314', zero_as_number_entry__contingent_thinkability_reading, influences).
narrative_ontology:cs_reading_relation('48bdf9af-b7f6-4442-b7a8-e50219760314', zero_as_number_entry__hybrid_scaffolding_reading, coexists_with).
narrative_ontology:cs_axiom('48bdf9af-b7f6-4442-b7a8-e50219760314', foundational, zero_timelessly_available_in_positional_arithmetic).
narrative_ontology:cs_axiom_status(zero_timelessly_available_in_positional_arithmetic, holdable).
narrative_ontology:cs_axiom_grounding('48bdf9af-b7f6-4442-b7a8-e50219760314', zero_timelessly_available_in_positional_arithmetic, conventional).
narrative_ontology:cs_axiom('48bdf9af-b7f6-4442-b7a8-e50219760314', secondary, indian_formalization_precedes_european_attestation).
narrative_ontology:cs_axiom_status(indian_formalization_precedes_european_attestation, holdable).
narrative_ontology:cs_axiom_grounding('48bdf9af-b7f6-4442-b7a8-e50219760314', indian_formalization_precedes_european_attestation, empirically_contingent).
narrative_ontology:cs_reference_frame('48bdf9af-b7f6-4442-b7a8-e50219760314', timeless_arithmetic_structure).
narrative_ontology:cs_drift_state('48bdf9af-b7f6-4442-b7a8-e50219760314', contemporary_historiography, gap(stable, minor, true)).
narrative_ontology:cs_created_at('48bdf9af-b7f6-4442-b7a8-e50219760314', '').
narrative_ontology:cs_kernel_id(zero_as_number_entry__universal_discovery_reading, zero_as_number_entry).

% --- Structural relationships ---
% No enrichment needed. As a Mountain (physical limit), this constraint does
% not have beneficiaries or victims in the structural sense.

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes arithmetic total and notation positional: zero is the additive identity, the result of x - x, and the empty place-holder, so subtraction closes and place-value representation works uniformly across accounting, measurement, and computation.
% TRANSFER_FUNCTION: Moves nothing between parties. Zero-as-number gives every arithmetic user the same non-rival capability and costs no one anything; the only transfer in the neighborhood is credit for discovery, which this reading holds does not affect the constraint.
% ABSENT_VOICES: No one is excluded from the arithmetic. In the historical record, Indian mathematicians were long omitted from European priority accounts; that omission concerns credit, and this reading holds it does not alter zero's ontological status. The priority narrative's beneficiaries would be the excluded voice only if the constraint were about credit rather than about the number.
% DISAPPEARANCE_RATIONALE: Zero-as-number is a consequence of arithmetic operations, not an arrangement among parties. If a historical narrative of its entry disappeared, arithmetic would be unchanged; if the arithmetic itself were otherwise, that would be a different mathematical world rather than a rearrangement of this one. No institution holds the constraint in place.
% FOUNDING_PROBLEM: Representing absence and place value inside a positional numeral system while keeping arithmetic closed under subtraction.
% FOUNDING_PROBLEM_CORROBORATION: Mathematical practice attests the problem from outside any benefiting party (there is none): every positional system in recorded use, from Babylonian place notation through Indian decimal notation to modern binary, needs a zero or an equivalent place-holder, and historians of mathematics document both the Indian formalization and the later European reception.
narrative_ontology:disappearance_verdict(zero_as_number_entry__universal_discovery_reading, world_unchanged).
narrative_ontology:founding_problem_status(zero_as_number_entry__universal_discovery_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zero_as_number_entry__universal_discovery_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zero_as_number_entry__universal_discovery_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zero_as_number_entry__universal_discovery_reading, 0.05, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zero_as_number_entry__universal_discovery_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, ExtMetricName, E),
    domain_priors:suppression_score(zero_as_number_entry__universal_discovery_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(zero_as_number_entry__universal_discovery_reading),
    narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(zero_as_number_entry__universal_discovery_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(zero_as_number_entry__universal_discovery_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.05): the constraint gives every user of arithmetic the same capability and takes nothing from anyone. Suppression is low (0.10) because the constraint closes no alternative anyone could otherwise exercise - it is what makes the alternatives expressible. Accessibility collapse is high (0.90): once positional notation and subtraction are in use, the alternative of 'no zero' collapses into inconsistency. Resistance is low (0.15): the historical European resistance was resistance to a notation, not a cost imposed by the constraint. Theater is low (0.15) and declining across the shared measurement grid (0, 10, 20, 30): the performative component is the priority narrative that attributes the discovery to one tradition, and it has shrunk as historiography has acknowledged the Indian formalization. The extractiveness series is flat because a mathematical necessity does not accumulate extraction.
 *
 * PERSPECTIVAL GAP:
 *   There is no extraction seat from which the constraint looks different: every arithmetic user relates to zero symmetrically (d near 0.5), since the constraint neither subsidizes nor extracts. The only perspectival gap is historiographic: a European priority narrative once benefited from treating zero as a Greek or European discovery, and that narrative would see the constraint differently from the Indian tradition that formalized it. The gap concerns credit, not the constraint's operation, and this reading holds that priority does not change ontological status.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary or victim declarations are made, so the engine's structural derivation has no asymmetric data to read: every agent stands at the symmetric midpoint. That is the correct description for a necessity that gives all users the same non-rival capability. The credit arrangement around the discovery is a separate constraint (see the beneficiary_ambiguity and kernel omegas); if it were folded in, the European priority narrative would appear as a beneficiary and Indian mathematicians as payers, which is exactly the false-summit structure this reading denies belongs to zero-as-number.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two mislabels. First, it prevents reading the historical delay in Europe as extraction: delay is a fact about access, not about who pays. Second, it prevents reading the mathematical necessity as a mere convention: if zero were only a notation convention the constraint would be replaceable, but no positional arithmetic with subtraction can express its own operations without an additive identity, so the alternative collapses. If a seat did capture gains from the constraint, the false-summit signature would move the classification toward a hybrid type; the absence of any beneficiary fact is what keeps the mountain classification honest rather than aspirational.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_universal_discovery,
    'Where do the sibling readings of the zero_as_number_entry kernel diverge structurally from this reading?',
    'Compare the readings'' axiom sets and drift states: this reading locates the disagreement in whether cultural transmission is constitutive of thinkability or merely accelerative of access.',
    'If transmission is constitutive, this reading''s extractiveness on the entry process rises and the constraint moves toward a hybrid classification; if transmission is merely accelerative, the mountain classification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_universal_discovery, conceptual, 'This story is the universal_discovery_reading of kernel zero_as_number_entry; the sibling readings disagree on whether transmission is constitutive.').

omega_variable(
    beneficiary_ambiguity,
    'Does any seat capture the gains from zero being a number, or is the benefit universal and non-rival?',
    'Check whether any party''s position improves at another''s expense: if every arithmetic user gains equally and no one loses, no beneficiary seat exists.',
    'If a seat captures gains (for example through a priority-credit economy), the mountain is a false summit and reclassifies toward a hybrid extraction/coordination type; if the benefit is universal, the mountain classification holds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(beneficiary_ambiguity, conceptual, 'Whether zero-as-number has identifiable beneficiaries or only universal non-rival benefit.').

omega_variable(
    transmission_contingency,
    'Was the European reception of zero transmitted through Islamic mathematics, or independently rediscovered?',
    'Philological and manuscript evidence on the transmission of Hindu-Arabic numerals; the historical record already documents Islamic mediation, and this reading accepts either path.',
    'Affects the extractiveness of the historical entry process only, not the ontological status of zero-as-number; even a fully contingent transmission would not make the number less a number.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_contingency, empirical, 'Whether zero reached Europe by transmission or by an independent path.').

omega_variable(
    inevitability_of_independent_discovery,
    'Would zero have been discovered independently in a culture that never received it, given positional notation and closure under subtraction?',
    'Comparative evidence from Mesoamerican vigesimal notation, which used a zero-like place-marker independently, and from Babylonian place notation.',
    'If independent discovery occurs wherever positional notation with subtraction appears, the reading''s inevitability claim is supported and extractiveness stays low; if not, the contingency of the entry rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inevitability_of_independent_discovery, empirical, 'Whether zero is an inevitable consequence of positional arithmetic or a contingent cultural achievement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zero_as_number_entry__universal_discovery_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zero_tr_t0, zero_as_number_entry__universal_discovery_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(zero_tr_t10, zero_as_number_entry__universal_discovery_reading, theater_ratio, 10, 0.19).
narrative_ontology:measurement(zero_tr_t20, zero_as_number_entry__universal_discovery_reading, theater_ratio, 20, 0.16).
narrative_ontology:measurement(zero_tr_t30, zero_as_number_entry__universal_discovery_reading, theater_ratio, 30, 0.15).

% Extraction over time
narrative_ontology:measurement(zero_be_t0, zero_as_number_entry__universal_discovery_reading, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(zero_be_t10, zero_as_number_entry__universal_discovery_reading, base_extractiveness, 10, 0.05).
narrative_ontology:measurement(zero_be_t20, zero_as_number_entry__universal_discovery_reading, base_extractiveness, 20, 0.05).
narrative_ontology:measurement(zero_be_t30, zero_as_number_entry__universal_discovery_reading, base_extractiveness, 30, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(zero_as_number_entry__universal_discovery_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zero_as_number_entry__universal_discovery_reading, information_standard).
narrative_ontology:affects_constraint(zero_as_number_entry__universal_discovery_reading, zero_as_number_entry__contingent_thinkability_reading).
narrative_ontology:affects_constraint(zero_as_number_entry__universal_discovery_reading, zero_as_number_entry__hybrid_scaffolding_reading).

% DUAL FORMULATION NOTE:
% The zero_as_number_entry kernel decomposes into three readings that share a referent (the historical entry of zero as a number) but differ in extractiveness: universal_discovery_reading (lowest), hybrid_scaffolding_reading (intermediate), contingent_thinkability_reading (highest on the entry process). This reading influences the contingent reading by shifting its claim from ontology to psychology, and coexists with the hybrid reading, which already grants the availability premise.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
