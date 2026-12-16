% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_kernel__boundary_maintenance_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_kernel__boundary_maintenance_reading, []).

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
 *   constraint_id: catastrophe_memory_kernel__boundary_maintenance_reading
 *   human_readable: Communal Mourning Rite as Group-Boundary Maintenance
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   Catastrophic loss is remembered communally: a mourning rite, repeated on
 *   a fixed calendar, names the dead, assigns the living their relation to
 *   them, and determines who may grieve in public and in what words. This
 *   story instantiates the boundary-maintenance reading of the
 *   catastrophe-memory kernel: the rite's memory work is real, but its
 *   operative function is to draw and police the line between those inside
 *   the mourning circle and those outside it. The in-group congregation gains
 *   solidarity and mutual aid; the ritual authority gains standing; bereaved
 *   individuals lose authority over their own grief; heterodox mourners and
 *   out-group communities bear the exclusion. The constraint is claimed as
 *   tangled rope: a genuine coordination function (shared memory, distributed
 *   care after loss) fused with a real asymmetric extraction (conformity
 *   pressure, exclusion) that requires active enforcement.
 *
 * KEY AGENTS:
 *   - communal_ritual_authority: agenda-setter and secondary beneficiary (organized/constrained) â administers the rite and draws standing from it
 *   - in_group_congregation: primary beneficiary (organized/constrained) â receives solidarity and mutual aid
 *   - bereaved_individuals: primary target (powerless/identity_locked) â grief is scripted by the communal frame; care received, autonomy surrendered
 *   - heterodox_mourners: target (powerless/constrained) â dissent read as disloyalty, sanctioned by removal from the mourning circle
 *   - out_group_communities: target and excluded seat (moderate/constrained) â their dead are unnamed and their relations with the bereaved are subordinated to the boundary
 *   - ritual_scholars: analytical observer (analytical/analytical) â compare, read, and interview, but set no calendar and bear no sanction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_kernel__boundary_maintenance_reading, 0.42).
domain_priors:suppression_score(catastrophe_memory_kernel__boundary_maintenance_reading, 0.55).
domain_priors:theater_ratio(catastrophe_memory_kernel__boundary_maintenance_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__boundary_maintenance_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__boundary_maintenance_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__boundary_maintenance_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_kernel__boundary_maintenance_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_kernel__boundary_maintenance_reading, "Communal Mourning Rite as Group-Boundary Maintenance").
narrative_ontology:topic_domain(catastrophe_memory_kernel__boundary_maintenance_reading, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_kernel__boundary_maintenance_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_kernel__boundary_maintenance_reading, 'b14611e5-8a8c-41f7-88d4-9966b5432765').
narrative_ontology:cs_kernel_codification('b14611e5-8a8c-41f7-88d4-9966b5432765', fixed_text).
narrative_ontology:cs_authority_grounding('b14611e5-8a8c-41f7-88d4-9966b5432765', lineage).
narrative_ontology:cs_interpretation_layer_present('b14611e5-8a8c-41f7-88d4-9966b5432765').
narrative_ontology:cs_reading_relation('b14611e5-8a8c-41f7-88d4-9966b5432765', catastrophe_memory_kernel__symbol_continuity_reading, influences).
narrative_ontology:cs_reading_relation('b14611e5-8a8c-41f7-88d4-9966b5432765', catastrophe_memory_kernel__survival_competence_reading, influences).
narrative_ontology:cs_reading_relation('b14611e5-8a8c-41f7-88d4-9966b5432765', catastrophe_memory_kernel__trauma_encoding_reading, coexists_with).
narrative_ontology:cs_axiom('b14611e5-8a8c-41f7-88d4-9966b5432765', foundational, mourning_rite_constitutes_group_boundary).
narrative_ontology:cs_axiom_status(mourning_rite_constitutes_group_boundary, holdable).
narrative_ontology:cs_axiom_grounding('b14611e5-8a8c-41f7-88d4-9966b5432765', mourning_rite_constitutes_group_boundary, empirically_contingent).
narrative_ontology:cs_axiom('b14611e5-8a8c-41f7-88d4-9966b5432765', secondary, communal_grief_precedes_private_mourning_form).
narrative_ontology:cs_axiom_status(communal_grief_precedes_private_mourning_form, holdable).
narrative_ontology:cs_axiom_grounding('b14611e5-8a8c-41f7-88d4-9966b5432765', communal_grief_precedes_private_mourning_form, deontological).
narrative_ontology:cs_reference_frame('b14611e5-8a8c-41f7-88d4-9966b5432765', mourning_as_memory_and_mutual_care).
narrative_ontology:cs_drift_state('b14611e5-8a8c-41f7-88d4-9966b5432765', post_founding_generation_commemoration, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b14611e5-8a8c-41f7-88d4-9966b5432765', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_kernel__boundary_maintenance_reading, catastrophe_memory_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__boundary_maintenance_reading, in_group_congregation).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__boundary_maintenance_reading, communal_ritual_authority).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__boundary_maintenance_reading, bereaved_individuals).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__boundary_maintenance_reading, heterodox_mourners).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__boundary_maintenance_reading, out_group_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__boundary_maintenance_reading, bereaved_individuals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the mourning calendar, the liturgy, and the roster of who may be publicly mourned and who may lead. Its standing rests on being keeper of the catastrophe memory; it draws moral authority, donations, and institutional position from administering the rites. It could reform the liturgy, but any reform that loosens the boundary rules is read by the congregation as a betrayal of the dead, so its room to move is narrow.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, communal_ritual_authority, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__boundary_maintenance_reading, communal_ritual_authority, beneficiary).

% Receives solidarity, a shared memory frame, ritual care after loss, and mutual aid from the network the rite sustains. Its members carry conformity costs and obligations, but they are net beneficiaries: leaving costs them the burial society, the support network, and the sense of continuity with ancestors. Most comply because the rite is also the only available form of care.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, in_group_congregation, beneficiary,
    organized, generational, constrained, regional).

% Their loss is taken up into the communal frame: the rite scripts how long they mourn, in what words, with whom, and what their grief is said to mean. Refusing the script costs them the support they need at the moment they need it most, and the identity of 'one who mourns properly' is fused with their standing in the group. They gain care and lose the authority to define their own loss.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, bereaved_individuals, payer,
    powerless, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__boundary_maintenance_reading, bereaved_individuals, beneficiary).

% Want to mourn privately, in mixed company with the out-group, or in forms the tradition does not authorize. They face reproach, quiet removal from the mourning circle, questioning of their loyalty, and sometimes loss of communal support altogether. Their dissent is read as a statement about where they belong rather than about how they grieve.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, heterodox_mourners, payer,
    powerless, biographical, constrained, local).

% Neighbors, co-religionists, or former fellow citizens outside the mourning circle. They are not invited to name their dead in the same rite, their losses are not commemorated on the same calendar, and ordinary relationships with the bereaved are subordinated to the boundary the rite marks. They bear the cost of the exclusion without a seat in the conversation that sets it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, out_group_communities, payer,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__boundary_maintenance_reading, out_group_communities, excluded).

% Study the rite from outside the mourning circle: historians of religion, anthropologists of collective memory, psychologists of grief. They can compare this rite with others, read its liturgy, and interview every seat, but they set no calendar and bear none of the sanctions. Their analyses are used by the other seats when convenient and ignored when not.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__boundary_maintenance_reading, ritual_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_kernel__boundary_maintenance_reading, in_group_congregation).
narrative_ontology:fixing_cost_class(catastrophe_memory_kernel__boundary_maintenance_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives a community a shared calendar, script, and place for mourning after catastrophic loss: it distributes care among the bereaved, assigns who speaks for the dead, and carries memory across generations when individual memory fails.
% TRANSFER_FUNCTION: Moves grief-work, attention, material support, and moral standing: from bereaved individuals toward the communal frame and its administrators; from out-group relations toward the boundary; and back to the congregation as solidarity and mutual aid.
% ABSENT_VOICES: Heterodox mourners and out-group communities would object that the rite's memory is selective and its care conditional, but they have no seat in setting the liturgy; the out-group dead are not in the conversation at all. Dissent inside the circle is heard as a loyalty problem rather than as a disagreement about mourning.
% DISAPPEARANCE_RATIONALE: If the rite vanished overnight, the burial society, the mutual-aid network, and the calendar that organizes care after loss would have to be rebuilt by other institutions; the group's boundary would need another marker, and bereaved households would lose the only support that currently reaches them. The memory of the catastrophe would not disappear, but it would be redistributed to families, states, and media.
% FOUNDING_PROBLEM: How a community survives catastrophic loss without fragmenting: where to put the dead, how to distribute care among the overwhelmed, and how to keep the event from dissolving into private grief.
% FOUNDING_PROBLEM_CORROBORATION: The ritual authority attests that the problem is still live and that the rite is its answer. Outside the benefiting parties, heterodox mourners, out-group communities, and scholars of collective memory attest that the memory problem is now served by other means (archives, civil commemoration, scholarship) while the rite's live function has shifted toward boundary maintenance. No one outside the beneficiary set attests that the boundary work is necessary for memory.
narrative_ontology:disappearance_verdict(catastrophe_memory_kernel__boundary_maintenance_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_kernel__boundary_maintenance_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_kernel__boundary_maintenance_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_kernel__boundary_maintenance_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_kernel__boundary_maintenance_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_kernel__boundary_maintenance_reading_tests).
:- end_tests(catastrophe_memory_kernel__boundary_maintenance_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42): the rite delivers real care and real coordination, but it also converts private loss into communal property and disciplines the ways it may be expressed. Suppression is higher (0.55) than extraction because persistence depends on active boundary policing â who may lead the mourning, whose dead are named, who is reproached for mourning wrongly. Theater is moderate (0.30): the liturgy does the memory work it claims, and a growing share of ritual labor goes to the loyalty-and-boundary side (roster of the mourned, seating, calendar politics) rather than to care for the bereaved. Accessibility collapse (0.45) is middling: alternatives exist (private mourning, other congregations, civil commemoration), but they cost the mourner the network that supplies aid. Resistance (0.35) comes from heterodox mourners and from members who want the memory without the boundary. All three tracked metrics share one time grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point; the drift runs toward institutionalized commemoration as the founding generation dies, which raises boundary work relative to care work.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge by structural position, not by opinion. From the ritual authority's seat the rite is a fragile inheritance that must be guarded, and loosening it looks like loss. From the congregation's seat it is care plus obligation, and compliance is the price of belonging. From the bereaved individual's seat the same rite is the only available support and simultaneously a claim on their grief they cannot refuse without losing it. From the heterodox mourner's and the out-group community's seats it is an exclusion machine whose memory work is selective. The engine computes each seat's type from power, exit options, and directionality; the authored claim adjudicates none of it.
 *
 * DIRECTIONALITY LOGIC:
 *   The congregation and the ritual authority are declared beneficiaries: the constraint subsidizes them with solidarity and standing, so their directionality sits near the beneficiary end (low d, damped or inverted effective extraction). The bereaved, heterodox mourners, and out-group communities are declared victims: they bear conformity costs, loss of authority over their own grief, and severed relations. Bereaved individuals are identity-locked (group standing fused with mourning properly), which pushes their d toward the target end even though they also receive care; heterodox mourners and out-group communities have constrained exit and sit nearer the full-target end. No overrides are authored: the structural declarations plus exit options already distinguish these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was memory: a community that had suffered catastrophe needed a way to hold the dead, distribute care, and transmit the event. That mandate may be dead while the arrangement persists, because the boundary function is self-sustaining once the rite becomes the marker of belonging. The tangled-rope classification prevents mislabeling in both directions: reading it as a rope would take the solidarity at face value and miss the exclusion; reading it as a snare would take the exclusion as the whole and miss that the rite genuinely cares for people and is often the only support available. The R5 mismatch consumer is the relevant probe: founding_problem_status=contested with disappearance_verdict=world_rearranges does not fire the zombie flag, and that is honest, because the parties genuinely dispute whether the founding problem is live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the mourning rite''s operative function boundary maintenance, symbolic continuity, survival-competence transmission, or trauma encoding?',
    'Compare the sibling readings on discriminating evidence: whether the rite sanctions heterodox mourning and out-group dead (boundary), whether it preserves specific symbols across generations (continuity), whether it transmits practical competences for persecution-survival, or whether its affect tracks trauma symptomatology.',
    'If the boundary reading is not dominant, the extraction measured here should be attributed to the sibling''s mechanism and the victim set changes; this constraint is one reading of the kernel, not the kernel itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which reading of the catastrophe-memory kernel explains the rite''s sanctions.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the conformity pressure on mourners structural (sanctions, removal from the mourning circle, loss of aid) or internalized (the bereaved experience deviation as betrayal of the dead)?',
    'Post-exit trajectory: follow mourners who leave the rite and measure whether guilt and self-sanction persist after external sanctions are removed.',
    'If internalized, effective suppression is higher than the structural measure suggests, and the identity_locked exit on bereaved individuals is the binding mechanism rather than community sanctions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized conformity pressure in mourning.').

omega_variable(
    authority_capture_of_solidarity,
    'Does the solidarity produced by the rite accrue to the congregation as a whole, or is it captured by the ritual authority that administers it?',
    'Track the distribution of material support, offices, and authority over the liturgy; compare solidarity outcomes where clerical authority is weak vs strong.',
    'If captured, gain_flow shifts to the ritual authority and the constraint reads as snare-flavored rather than tangled rope; if not, the coordination function is genuine and the extraction is the price of solidarity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_capture_of_solidarity, empirical, 'Whether in-group cohesion is captured by ritual leadership.').

omega_variable(
    boundary_cost_to_out_group_relations,
    'Is exclusion of out-group communities a necessary condition of in-group mourning, or a contingent feature that could be relaxed without dissolving the rite?',
    'Natural experiments in which congregations open mourning to the out-group dead (joint commemorations, shared calendars) and measure whether in-group cohesion declines.',
    'If cohesion survives openness, the boundary work is separable extraction riding on genuine coordination; if not, the exclusion is intrinsic to the solidarity and tangled rope is the floor.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(boundary_cost_to_out_group_relations, empirical, 'Whether out-group exclusion is intrinsic or contingent to communal mourning.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_kernel__boundary_maintenance_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cata_tr_t6, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(cata_tr_t18, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 18, 0.24).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_kernel__boundary_maintenance_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(cata_be_t6, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 6, 0.27).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(cata_be_t18, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 18, 0.37).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_kernel__boundary_maintenance_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(cata_su_t6, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 6, 0.36).
narrative_ontology:measurement(cata_su_t12, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(cata_su_t18, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 18, 0.47).
narrative_ontology:measurement(cata_su_t24, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(cata_su_t30, catastrophe_memory_kernel__boundary_maintenance_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_kernel__boundary_maintenance_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__boundary_maintenance_reading, catastrophe_memory_kernel__symbol_continuity_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__boundary_maintenance_reading, catastrophe_memory_kernel__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__boundary_maintenance_reading, catastrophe_memory_kernel__trauma_encoding_reading).

% DUAL FORMULATION NOTE:
% The catastrophe-memory kernel decomposes into four readings sharing one referent (the mourning rite after catastrophic loss) and differing in the mechanism they attribute to it. This story is the boundary-maintenance reading; the others are separate constraints with their own epsilon, beneficiary/victim structure, and type. They are linked rather than merged because the epsilon-invariance test fails across them: measuring the rite by its boundary work yields a moderate-extraction profile, while measuring it by symbolic transmission, survival competence, or trauma encoding yields different profiles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
