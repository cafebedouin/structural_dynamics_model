% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_preservation__mourning_practice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_preservation__mourning_practice_reading, []).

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
 *   constraint_id: catastrophe_memory_preservation__mourning_practice_reading
 *   human_readable: Catastrophe Mourning Practice as Symbolic Continuity
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   Catastrophic loss leaves a community with two heterogeneous tasks: to
 *   hold the dead and to hold the lesson. This constraint is the
 *   mourning-practice arrangement: liturgies, memorial days, requiems, and
 *   vigils that give dispersed people a shared form for grief and a durable
 *   answer to who they are after the rupture. It transmits symbolic
 *   continuity and collective identity; it does not transmit operational
 *   threat-recognition. Participation is voluntary and exit unpenalized; what
 *   the arrangement extracts is the modest upkeep of a repertoire (specialist
 *   time, donations, attention) rather than a transfer from a captive
 *   population. Metrics are authored independently of the rope claim:
 *   low-to-moderate extractiveness, low suppression, moderate theater,
 *   because the rite is performative in form while the performance is the
 *   coordination work itself.
 *
 * KEY AGENTS:
 *   - mourning_congregations: primary beneficiary (organized/mobile) â receive cohesion and continuity, can leave freely
 *   - bereaved_descendants: beneficiary (moderate/mobile) â inherit the duty and the frame for carrying an old loss
 *   - ritual_specialists: agenda setter (organized/constrained) â compose and lead the liturgy, bound to the liturgical order
 *   - memory_culture_institutions: agenda setter, secondarily beneficiary (institutional/mobile) â curate civic commemoration
 *   - operational_lesson_advocates: excluded (moderate/constrained) â would carry the operational lesson into the rite but have no seat
 *   - ritual_studies_scholars: analytical observer (analytical/analytical) â measure cohesion and transmission without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_preservation__mourning_practice_reading, 0.22).
domain_priors:suppression_score(catastrophe_memory_preservation__mourning_practice_reading, 0.12).
domain_priors:theater_ratio(catastrophe_memory_preservation__mourning_practice_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__mourning_practice_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__mourning_practice_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__mourning_practice_reading, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__mourning_practice_reading, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_preservation__mourning_practice_reading, rope).
narrative_ontology:human_readable(catastrophe_memory_preservation__mourning_practice_reading, "Catastrophe Mourning Practice as Symbolic Continuity").
narrative_ontology:topic_domain(catastrophe_memory_preservation__mourning_practice_reading, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_preservation__mourning_practice_reading, 'c56ed4a5-a641-4da0-9e25-c2712739ce06').
narrative_ontology:cs_kernel_codification('c56ed4a5-a641-4da0-9e25-c2712739ce06', formalized).
narrative_ontology:cs_authority_grounding('c56ed4a5-a641-4da0-9e25-c2712739ce06', practice).
narrative_ontology:cs_interpretation_layer_present('c56ed4a5-a641-4da0-9e25-c2712739ce06').
narrative_ontology:cs_reading_relation('c56ed4a5-a641-4da0-9e25-c2712739ce06', catastrophe_memory_preservation__survival_competence_reading, forecloses).
narrative_ontology:cs_reading_relation('c56ed4a5-a641-4da0-9e25-c2712739ce06', catastrophe_memory_preservation__hybrid_atrophy_reading, influences).
narrative_ontology:cs_axiom('c56ed4a5-a641-4da0-9e25-c2712739ce06', foundational, symbolic_continuity_is_the_preserved_function).
narrative_ontology:cs_axiom_status(symbolic_continuity_is_the_preserved_function, holdable).
narrative_ontology:cs_axiom_grounding('c56ed4a5-a641-4da0-9e25-c2712739ce06', symbolic_continuity_is_the_preserved_function, empirically_contingent).
narrative_ontology:cs_axiom('c56ed4a5-a641-4da0-9e25-c2712739ce06', secondary, collective_identity_continuity_is_intrinsic_good).
narrative_ontology:cs_axiom_status(collective_identity_continuity_is_intrinsic_good, holdable).
narrative_ontology:cs_axiom_grounding('c56ed4a5-a641-4da0-9e25-c2712739ce06', collective_identity_continuity_is_intrinsic_good, deontological).
narrative_ontology:cs_reference_frame('c56ed4a5-a641-4da0-9e25-c2712739ce06', symbolic_continuity_practice).
narrative_ontology:cs_drift_state('c56ed4a5-a641-4da0-9e25-c2712739ce06', secularized_memory_culture, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c56ed4a5-a641-4da0-9e25-c2712739ce06', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_preservation__mourning_practice_reading, catastrophe_memory_preservation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__mourning_practice_reading, mourning_congregations).
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__mourning_practice_reading, bereaved_descendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__mourning_practice_reading, memory_culture_institutions).
narrative_ontology:constraint_vindicates(catastrophe_memory_preservation__mourning_practice_reading, continuing_bonds_grief_model).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gather on fixed days to recite, sing, keep silence, and light candles for the dead. What flows to them is a ready-made repertoire for grief and a durable answer to who 'we' are after the loss; what flows from them is attendance, labor, and donations. They can stop attending at any time, with nothing worse than mild social expectation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, mourning_congregations, beneficiary,
    organized, generational, mobile, regional).

% Kin of the dead, for whom the rite is one of the few socially available forms for carrying a loss older than their own lives. They inherit the obligation to say the names, keep the candles, and tell the stories; the communal frame holds their grief, and they can withdraw into private mourning without formal sanction.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, bereaved_descendants, beneficiary,
    moderate, generational, mobile, local).

% Authorized to compose and lead the liturgy, decide which dead are named and which are passed over in silence, and interpret the catastrophe for the community. They are paid for administering the rites, and their standing depends on the liturgical order continuing, which binds them to it more tightly than it binds the congregation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, ritual_specialists, agenda_setter,
    organized, biographical, constrained, regional).

% Administer public commemoration: memorial days, museums, plaques, school curricula. They turn mourning into civic calendar and exhibit, and they draw legitimacy from curating the memory. They can change the form of commemoration without the consent of the bereaved.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, memory_culture_institutions, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_preservation__mourning_practice_reading, memory_culture_institutions, beneficiary).

% Historians, disaster-risk educators, and some survivors who argue that commemoration should carry forward the operational lessons of the catastrophe: what failed, what would have helped, how to prepare. They have no seat at the liturgical table; their material rarely enters the rite, and when it does it is subordinated to the symbolic register.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, operational_lesson_advocates, excluded,
    moderate, biographical, constrained, national).

% Study mourning as a meaning-making system, measuring cohesion, continuity, and narrative transmission. They neither collect from the rite nor pay its costs, but their analyses feed back into how congregations and institutions justify the practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__mourning_practice_reading, ritual_studies_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_preservation__mourning_practice_reading, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_preservation__mourning_practice_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, repeatable form in which a community can hold a rupture in its continuity: fixed dates, words, silences, and places that let dispersed people coordinate grief, agree on what the loss means, and re-establish who 'we' are afterward, without any enforcement apparatus.
% TRANSFER_FUNCTION: Moves attention, time, affect, and money from mourners and congregations into a maintained symbolic repertoire. What it returns is identity continuity and cohesion, not operational knowledge, resources, or warnings: how the catastrophe happened is not what is transmitted.
% ABSENT_VOICES: Operational-lesson advocates and survivors who reject being represented by the liturgy have no seat at the ritual table, and the dead cannot contest how they are named. If seated, they would argue that symbolic mourning absorbs attention that preparedness requires, and that the authority to compose the rite sits with specialists rather than the affected.
% DISAPPEARANCE_RATIONALE: Mourning would not stop, but it would lose its coordinating form: families and communities would have to invent local repertoires, public commemoration would fragment, and the identity claims now anchored to the rite would migrate to other institutions (museums, therapy, social media memorials). The rearrangement is real but modest, since grief and identity needs persist and substitutes are available.
% FOUNDING_PROBLEM: Catastrophic loss severs a community's sense of continuity and isolates the bereaved. The community needs a shared form that holds the dead, marks the rupture publicly, and re-establishes collective identity across generations.
% FOUNDING_PROBLEM_CORROBORATION: Bereavement research and ritual-studies scholarship, from outside the liturgical beneficiaries, attest that communal rites support continuity and identity after loss and that the need persists. Operational-lesson advocates corroborate the persistence of the problem while disputing that mourning addresses it. The specialists' own account is not the only testimony.
narrative_ontology:disappearance_verdict(catastrophe_memory_preservation__mourning_practice_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_preservation__mourning_practice_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_preservation__mourning_practice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_preservation__mourning_practice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_preservation__mourning_practice_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_preservation__mourning_practice_reading_tests).
:- end_tests(catastrophe_memory_preservation__mourning_practice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is rope and the metrics are authored from what the constraint does, not tuned toward that claim. Extractiveness is 0.22 at the end of the interval: the rite consumes time, money, and specialist labor but transfers nothing from a captive population, and the series (0.14 to 0.22) records slow professionalization and commemorative-industry growth around a roughly stable participant base. Suppression is 0.12: abstention carries mild social expectation, not penalty. Theater is 0.30 and rising modestly (0.20 to 0.30): mourning is performative by form, and the metric tracks maintenance-by-display; for this reading the display is the function, so a moderate ratio is expected rather than pathological, and its rise tracks declining participation rather than an atrophied operational core. Accessibility collapse is 0.20 (alternative ways to mourn are numerous and easy to reach) and resistance is 0.15 (secular and operational-lesson dissent is present but mild). Both temporal metrics share one time grid (0, 12, 24, 36, 48, 60), so neither is sampled where the other is missing; suppression is static and is carried by the scalar alone. identity_coordination is the declared dominant coordination function; because identity narratives are a common cover for extraction, the voluntary-exit boundary is carried as an omega rather than assumed.
 *
 * PERSPECTIVAL GAP:
 *   From the congregation seat the rite is a gift of form: it holds grief that would otherwise stay private and incoherent. From the specialist seat it is a vocation whose authority depends on the liturgy being the right form. From the institution seat it is a legitimacy source to be curated. From the excluded advocate seat the same rite is an attention sink that turns urgency into symbol. The engine computes each seat's type from power and exit; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries sit nearest the beneficiary end: the rite subsidizes their grief and identity with a ready-made form, and their exit is unpenalized (mobile). Ritual specialists administer the rite and are bound to its liturgical order (constrained), so their position sits nearer the symmetric middle than the congregations'. Memory-culture institutions are mobile and draw legitimacy, also near the middle. Operational-lesson advocates are excluded from the rite yet bear no transfer from it, which is why the story declares no victim set: their exclusion is representational, not extractive. The scholars are analytical and hold no position in the transfer. No directionality overrides are used, because the beneficiary declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question this reading must not get wrong is whether the practice is an atrophied survival mechanism or a live coordination of meaning. Mandatrophy presupposes a mandate that outlived its function; under this reading there is no operational mandate to have outlived, so low operational transfer is not evidence of decay. The piton signature would require a cost asymmetry: an administrator who could change the practice but does not, and payers bearing diffuse costs with no beneficiary capturing the gains. What the story shows instead is a low-extraction club good: the liturgy is plastic and reform is cheap for the specialists, the congregations can exit unpenalized, and the cohesion gains are diffuse across participants rather than captured by a seat. If participation keeps falling while commemorative display rises, the theater ratio would drift toward the piton range and this classification should be revisited.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_operational_transfer_boundary,
    'This story is the mourning_practice_reading of kernel catastrophe_memory_preservation: does the ritual carry any operational threat-recognition across generations, or only symbolic continuity? The sibling readings (survival_competence_reading, hybrid_atrophy_reading) locate their disagreement exactly at this boundary.',
    'Comparative study of communities whose catastrophe rites encode actionable hazard knowledge against those whose rites are purely commemorative, plus archival tracing of whether liturgical texts transmit operational warnings or only meaning.',
    'If operational transfer is demonstrated, this reading''s beneficiary structure gains a specialist knowledge monopoly and the constraint moves from rope toward tangled_rope; if not, the rope classification stands and the survival reading''s epsilon is the contested one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_operational_transfer_boundary, empirical, 'Kernel-reading boundary: symbolic continuity versus operational transfer.').

omega_variable(
    ritual_produces_or_marks_cohesion,
    'Is in-group cohesion produced by the mourning rite, or does the rite only mark boundaries that already exist?',
    'Cohesion measures for participants versus non-participating co-ethnics, and natural experiments where a ritual calendar is interrupted by pandemic or displacement.',
    'If the rite merely marks pre-existing identity, the coordination function weakens and the constraint drifts toward a piton (theatrical maintenance of identity markers); if it produces cohesion, the rope reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ritual_produces_or_marks_cohesion, empirical, 'Whether mourning ritual produces collective identity or merely marks it.').

omega_variable(
    voluntary_exit_boundary,
    'Is participation genuinely opt-in, or is exit socially suppressed through obligation, shunning, or identity lock?',
    'Exit interviews with non-participants and measurement of sanctions for abstention across communities.',
    'If abstention is penalized, the no-victim-set claim fails and the constraint shifts toward entangled coercion with a real payer set; if exit is free, the rope classification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_exit_boundary, empirical, 'Whether exit from mourning practice is free or socially penalized.').

omega_variable(
    meaning_versus_preparedness_priority,
    'Which good should catastrophe memory prioritize when they trade off: symbolic continuity for the bereaved, or operational preparedness for future generations?',
    'Normative deliberation, not data: the readings'' disagreement here is a value disagreement about what memory is for.',
    'Determines whether the near-absence of operational transfer is a defect to be corrected (the survival reading''s view) or the proper function of mourning (this reading''s view).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(meaning_versus_preparedness_priority, preference, 'Value disagreement over the purpose of catastrophe memory.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_preservation__mourning_practice_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(cata_tr_t36, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 36, 0.27).
narrative_ontology:measurement(cata_tr_t48, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 48, 0.29).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_preservation__mourning_practice_reading, theater_ratio, 60, 0.3).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 12, 0.16).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 24, 0.18).
narrative_ontology:measurement(cata_be_t36, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 36, 0.2).
narrative_ontology:measurement(cata_be_t48, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 48, 0.21).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_preservation__mourning_practice_reading, base_extractiveness, 60, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_preservation__mourning_practice_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_preservation__mourning_practice_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__mourning_practice_reading, catastrophe_memory_preservation__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__mourning_practice_reading, catastrophe_memory_preservation__hybrid_atrophy_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the catastrophe_memory_preservation kernel. This file is the mourning_practice_reading: ritual preserves symbolic continuity and collective identity without operational transfer. survival_competence_reading holds the preserved function is operational threat-recognition; hybrid_atrophy_reading holds that operational function has decayed into mourning under modernity. The readings are linked for contamination-propagation analysis; they are not one constraint viewed from different angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
