% ============================================================================
% CONSTRAINT STORY: zero_mathematical_status__number_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zero_mathematical_status__number_reading, []).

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
 *   constraint_id: zero_mathematical_status__number_reading
 *   human_readable: Zero as an Arithmetic Number (Brahmagupta's Rules)
 *   domain: history_of_mathematics/philosophy_of_mathematics
 *
 * SUMMARY:
 *   This is the number_reading of the kernel zero_mathematical_status: zero
 *   is a number, an element of the number system governed by Brahmagupta's
 *   rules (a + 0 = a, a - 0 = a, a x 0 = 0, a - a = 0). The kernel is one
 *   persisting commitment about zero's standing in numeration, read
 *   differently by different parties: the Parmenidean reading denies that
 *   nothing can be a number, the placeholder reading grants zero a notational
 *   job without numberhood, and this reading grants full membership with
 *   arithmetic. Under this reading zero is the additive identity and the
 *   absorbing element; it makes subtraction total, gives positional notation
 *   its empty-column value, and supplies the reference point for limits. The
 *   reading is the entrenched standard of modern mathematics and its
 *   beneficiary set is every quantitative practitioner. The story is authored
 *   as a single clean reading: the contest with the siblings appears only in
 *   the omegas and in commentary.kernel_context, not in the metrics.
 *
 * KEY AGENTS:
 *   - - mathematical_practitioners: Primary beneficiary and agenda-setter (organized/mobile) - maintain the standard and receive it
 *   - - quantitative_scientists: Beneficiary (organized/mobile) - use zero as origin, identity and limit reference
 *   - - commercial_arithmetic_users: Beneficiary (moderate/mobile) - depend on positional notation and balanced accounts
 *   - - parmenidean_ontologists: Excluded (moderate/constrained) - deny that nothing can be a number
 *   - - placeholder_reading_advocates: Excluded (moderate/constrained) - treat zero as notation rather than number
 *   - - historians_of_mathematics: Analytical observer (analytical/analytical) - keep the record the parties are checked against
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zero_mathematical_status__number_reading, 0.06).
domain_priors:suppression_score(zero_mathematical_status__number_reading, 0.05).
domain_priors:theater_ratio(zero_mathematical_status__number_reading, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zero_mathematical_status__number_reading, extractiveness, 0.06).
narrative_ontology:constraint_metric(zero_mathematical_status__number_reading, suppression_requirement, 0.05).
narrative_ontology:constraint_metric(zero_mathematical_status__number_reading, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zero_mathematical_status__number_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(zero_mathematical_status__number_reading, resistance, 0.18).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zero_mathematical_status__number_reading, rope).
narrative_ontology:human_readable(zero_mathematical_status__number_reading, "Zero as an Arithmetic Number (Brahmagupta's Rules)").
narrative_ontology:topic_domain(zero_mathematical_status__number_reading, "history_of_mathematics/philosophy_of_mathematics").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zero_mathematical_status__number_reading, 'e3fe3291-9c52-4f73-b206-c8c4299d0a36').
narrative_ontology:cs_kernel_codification('e3fe3291-9c52-4f73-b206-c8c4299d0a36', formalized).
narrative_ontology:cs_authority_grounding('e3fe3291-9c52-4f73-b206-c8c4299d0a36', expertise).
narrative_ontology:cs_interpretation_layer_present('e3fe3291-9c52-4f73-b206-c8c4299d0a36').
narrative_ontology:cs_reading_relation('e3fe3291-9c52-4f73-b206-c8c4299d0a36', zero_mathematical_status__parmenidean_rejection, forecloses).
narrative_ontology:cs_reading_relation('e3fe3291-9c52-4f73-b206-c8c4299d0a36', zero_mathematical_status__placeholder_reading, coexists_with).
narrative_ontology:cs_axiom('e3fe3291-9c52-4f73-b206-c8c4299d0a36', foundational, zero_is_a_number_admitting_arithmetic_operations).
narrative_ontology:cs_axiom_status(zero_is_a_number_admitting_arithmetic_operations, holdable).
narrative_ontology:cs_axiom_grounding('e3fe3291-9c52-4f73-b206-c8c4299d0a36', zero_is_a_number_admitting_arithmetic_operations, conventional).
narrative_ontology:cs_axiom('e3fe3291-9c52-4f73-b206-c8c4299d0a36', secondary, algebraic_closure_requires_an_additive_identity).
narrative_ontology:cs_axiom_status(algebraic_closure_requires_an_additive_identity, holdable).
narrative_ontology:cs_axiom_grounding('e3fe3291-9c52-4f73-b206-c8c4299d0a36', algebraic_closure_requires_an_additive_identity, instrumental).
narrative_ontology:cs_reference_frame('e3fe3291-9c52-4f73-b206-c8c4299d0a36', zero_as_arithmetic_identity_element).
narrative_ontology:cs_drift_state('e3fe3291-9c52-4f73-b206-c8c4299d0a36', contemporary_formalized_mathematics, gap(stable, minor, true)).
narrative_ontology:cs_created_at('e3fe3291-9c52-4f73-b206-c8c4299d0a36', '').
narrative_ontology:cs_kernel_id(zero_mathematical_status__number_reading, zero_mathematical_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zero_mathematical_status__number_reading, mathematical_practitioners).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__number_reading, quantitative_scientists).
narrative_ontology:constraint_beneficiary(zero_mathematical_status__number_reading, commercial_arithmetic_users).
narrative_ontology:constraint_vindicates(zero_mathematical_status__number_reading, closure_under_subtraction).
narrative_ontology:constraint_vindicates(zero_mathematical_status__number_reading, existence_of_an_additive_identity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Work with an arithmetic in which zero is an ordinary element: they solve equations by moving terms to zero, define limits against zero, and build coordinate systems around an origin. They also maintain the convention, deciding in textbooks, curricula and journals what counts as a legitimate manipulation. Leaving it would mean giving up algebra and calculus; nothing stops them from also studying the rival accounts of zero as historical or philosophical positions.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, mathematical_practitioners, beneficiary,
    organized, civilizational, mobile, global).
narrative_ontology:stakeholder_secondary_role(zero_mathematical_status__number_reading, mathematical_practitioners, agenda_setter).

% Use zero as the origin of measurement scales, the reference value in error analysis, and the identity in every linear model. Instruments are calibrated against a zero point and equations are solved by setting expressions to zero. They receive this capacity without maintaining the arithmetic themselves.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, quantitative_scientists, beneficiary,
    organized, civilizational, mobile, global).

% Keep accounts in positional notation, where an empty column is written as zero, and balance ledgers in which zero means nothing owed. Merchants and accountants were early users of the place marker and took up the arithmetic that came with it. They can keep books without the full arithmetic of zero, but only clumsily.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, commercial_arithmetic_users, beneficiary,
    moderate, biographical, mobile, global).

% Hold that what does not exist cannot be a subject of predication, so nothing cannot be a number. They are not consulted when the rules are set; their objection survives in philosophy of mathematics but not in the arithmetic classroom, and they bear the cost of having the position treated as a historical curiosity rather than a live claim.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, parmenidean_ontologists, excluded,
    moderate, generational, constrained, global).

% Argue that zero's work is done by the notation: an empty-column marker in a positional system rather than a number with properties of its own. They are absent from the rooms where curricula and axioms are settled; their account survives in histories of notation and in structuralist philosophy of mathematics.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, placeholder_reading_advocates, excluded,
    moderate, generational, constrained, global).

% Reconstruct how the readings changed: the Babylonian place marker, Brahmagupta's rules, transmission through the Islamic world, European resistance to zero and negative roots, and eventual formalization. They neither collect nor pay; they keep the record against which the parties' claims can be checked.
narrative_ontology:constraint_stakeholder(zero_mathematical_status__number_reading, historians_of_mathematics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zero_mathematical_status__number_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes one arithmetic serve everyone: subtraction becomes total, an empty column has a value, equations of the form x + a = a have a solution, and limits have a reference point. Practitioners share a single set of rules for the void instead of each maintaining a private convention.
% TRANSFER_FUNCTION: Moves representational capacity rather than material resource: everyone who computes receives the ability to denote absence, balance and limit, and no seat is a net source of what another receives. Nothing is transferred between parties, which is why the receipt of gain is diffuse.
% ABSENT_VOICES: The Parmenidean objection (nothing cannot be a number) and the notational objection (zero is a placeholder, not a number) are both absent from the settings where the arithmetic is fixed. They remain alive in philosophy and history of mathematics but not in the room; the excluded stakeholders carry these voices.
% DISAPPEARANCE_RATIONALE: If zero's numberhood vanished overnight, subtraction would no longer be total, positional notation would lose its empty-column marker, and polynomial solving, limits, coordinate origins and double-entry bookkeeping would all lose the element they are built around. The rearrangement would be immediate across every quantitative practice.
% FOUNDING_PROBLEM: How to represent absence and balance inside a numeration system: subtraction is not total on the positive numbers, a positional notation needs a marker for an empty column, and x + a = a has no solution without an additive identity.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting set by the historical record and by the critics: Brahmagupta's rules of 628 CE state the operations explicitly; Babylonian and Mesoamerican place markers show the notational problem solved before the arithmetic was; Bhaskara treats zero and the failure of division by zero; and the Parmenidean and notational critics attest, in objecting, that the problem was the status of nothing inside numeration. Historians of mathematics, who neither collect nor pay, maintain the record.
narrative_ontology:disappearance_verdict(zero_mathematical_status__number_reading, world_rearranges).
narrative_ontology:founding_problem_status(zero_mathematical_status__number_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zero_mathematical_status__number_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zero_mathematical_status__number_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zero_mathematical_status__number_reading, 0.06, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zero_mathematical_status__number_reading_tests).
:- end_tests(zero_mathematical_status__number_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.06) because admitting zero to the number system takes nothing from anyone: the arrangement produces a shared arithmetic of absence rather than transferring a resource between seats. Suppression is correspondingly low (0.05): the reading is sustained by proof and pedagogy, and the rival readings remain publishable as history and philosophy. Accessibility collapse (0.35) is moderate because the alternatives stay thinkable once the arithmetic is understood; resistance (0.18) is the surviving philosophical objection rather than a practical contest. One point deserves emphasis: the medieval European resistance to zero and negative roots was pressure ON this reading, not pressure BY it, which is why the extractiveness series never rises even across the contested centuries; that episode is recorded in an omega rather than baked into epsilon. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point; the gentle decline in theater_ratio tracks the shift from elaborate scribal handling of the figura nihili to routine manipulation.
 *
 * PERSPECTIVAL GAP:
 *   From the practitioner's seat this is simply arithmetic, and the question of zero's status does not arise in the middle of a calculation. From the Parmenidean seat the same rules look like an ontological concession smuggled in as notation. From the notational seat the number reading looks like a sign that has been mistaken for an object. The seats diverge because they answer different questions with the same words: how to compute, versus what there is.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared and no victims are. Mathematical practitioners, quantitative scientists and commercial arithmetic users each receive representational capacity at nobody's expense, so each derives toward the beneficiary end. The excluded seats (Parmenidean ontologists, placeholder advocates) are outside the conversation rather than paying into it: they are not listed as victims because nothing is transferred from them, and they are listed as excluded because they would have something to say if admitted. No directionality override is authored, because the derivation from beneficiary declarations and exit options already distinguishes the seats correctly.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, representing absence and balance inside numeration, is still live, so there is no mandate atrophy to resolve: the R5 status is live and the disappearance verdict is world_rearranges, which is the consistent pair (no capture or zombie flag). The mandatrophy risk in this area runs the other way: a story that treated zero as mere notation would flatten a working coordination standard into a convention with no content, and one that treated it as pure natural law would hide the parties who maintain it. The rope classification keeps both in view: a convention, maintained by practitioners, whose consequences are forced once adopted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_location_of_disagreement,
    'This constraint is the number_reading of the kernel zero_mathematical_status. Where is the disagreement with the sibling readings located, and what would a sibling reading change structurally?',
    'Compare this story against parmenidean_rejection and placeholder_reading: all three can compute with the same rules (a + 0 = a, a x 0 = 0); they differ on the ontological status of the zero those rules govern, so the readings should diverge at the beneficiary set and the authority grounding rather than at the arithmetic.',
    'If the disagreement is ontological, Brahmagupta''s rules are invariant across readings and only the parties'' standing changes; if it is arithmetical, the readings are not comparable and the kernel decomposition is wrong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_location_of_disagreement, conceptual, 'Committer record: number_reading of zero_mathematical_status; siblings parmenidean_rejection and placeholder_reading differ on zero''s ontological status, not on its arithmetic rules.').

omega_variable(
    zero_division_indeterminacy,
    'Is a/0 undefined by convention, or does it mark a structural limit of treating zero as a number?',
    'Compare extensions that define division by zero (wheel theory, the projective line, IEEE floating point with signed zeros and infinities) and observe whether the sciences adopt them without changing what zero is taken to be.',
    'If division by zero is a convention, the number reading is extensible without revision; if it is a structural limit, part of the reading''s success is bounded by an operation it cannot express.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(zero_division_indeterminacy, conceptual, 'The status of a/0 and whether it constrains the number reading.').

omega_variable(
    historical_suppression_residue,
    'The medieval European refusal of zero and negative roots was pressure ON this reading; does that episode leave an extractive residue that the low modern extractiveness understates?',
    'Compare the institutional costs borne by adopters of zero arithmetic between the twelfth and seventeenth centuries with the modern incidence, using the same stakeholder set across both intervals.',
    'If the residue is real, extractiveness is higher for the early interval while the terminal state remains a coordination standard; if not, the low figure describes the whole interval.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(historical_suppression_residue, empirical, 'Whether the historical contest over zero contributes an extractive component to this reading.').

omega_variable(
    placeholder_reading_compatibility,
    'Is the notational account of zero a rival to the number reading, or a description of a different object (the numeral ''0'' rather than the number 0)?',
    'Separate digit from number in the history of positional notation: if the placeholder reading is about the sign, both readings hold at once and the kernel contest is partly a use-mention confusion.',
    'If compatible, the number reading''s beneficiary set is not exclusive and the reading_relations edge to placeholder_reading should be coexists_with rather than forecloses; if rival, the kernel has a genuine two-way contest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(placeholder_reading_compatibility, conceptual, 'Whether the placeholder reading rivals or complements the number reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zero_mathematical_status__number_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zero_tr_t0, zero_mathematical_status__number_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(zero_tr_t6, zero_mathematical_status__number_reading, theater_ratio, 6, 0.12).
narrative_ontology:measurement(zero_tr_t12, zero_mathematical_status__number_reading, theater_ratio, 12, 0.1).
narrative_ontology:measurement(zero_tr_t18, zero_mathematical_status__number_reading, theater_ratio, 18, 0.08).
narrative_ontology:measurement(zero_tr_t24, zero_mathematical_status__number_reading, theater_ratio, 24, 0.06).
narrative_ontology:measurement(zero_tr_t30, zero_mathematical_status__number_reading, theater_ratio, 30, 0.05).

% Extraction over time
narrative_ontology:measurement(zero_be_t0, zero_mathematical_status__number_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(zero_be_t6, zero_mathematical_status__number_reading, base_extractiveness, 6, 0.09).
narrative_ontology:measurement(zero_be_t12, zero_mathematical_status__number_reading, base_extractiveness, 12, 0.08).
narrative_ontology:measurement(zero_be_t18, zero_mathematical_status__number_reading, base_extractiveness, 18, 0.08).
narrative_ontology:measurement(zero_be_t24, zero_mathematical_status__number_reading, base_extractiveness, 24, 0.07).
narrative_ontology:measurement(zero_be_t30, zero_mathematical_status__number_reading, base_extractiveness, 30, 0.06).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(zero_mathematical_status__number_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zero_mathematical_status__number_reading, information_standard).
narrative_ontology:affects_constraint(zero_mathematical_status__number_reading, zero_mathematical_status__parmenidean_rejection).
narrative_ontology:affects_constraint(zero_mathematical_status__number_reading, zero_mathematical_status__placeholder_reading).

% DUAL FORMULATION NOTE:
% zero_mathematical_status decomposes into three readings of one kernel. This story is the number_reading (constraint_id zero_mathematical_status__number_reading); its siblings are zero_mathematical_status__parmenidean_rejection and zero_mathematical_status__placeholder_reading, referenced by short reading name in cs_structure.reading_relations. Each is a separate constraint with its own epsilon because the readings select different claims about the same commitment: arithmetic usability, ontological admissibility, notational function.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
