% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_kernel__study_as_exercise_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_kernel__study_as_exercise_reading, []).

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
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: sacrifice_obligation_kernel__study_as_exercise_reading
 *   human_readable: Study as Exercise of the Sacrifice Obligation
 *   domain: religious/halakhic
 *
 * SUMMARY:
 *   This is the halakhic reading that takes the sacrifice obligation to be
 *   occupied by intellectual engagement: one who studies the laws of the
 *   offerings is accounted as having exercised the mitzvah, so the obligation
 *   is neither abandoned nor merely remembered. The arrangement around that
 *   doctrine is a study economy: a scholarly class authorized to define what
 *   counts as study and fulfillment, householders who fund and attend it, a
 *   priestly lineage whose office is postponed, restoration movements who
 *   would perform instead, and the women and observers at the edges of the
 *   certified circle. The story claims a hybrid structure: genuine
 *   coordination of a community's relation to an inoperable obligation,
 *   together with a real concentration of status and support in the
 *   interpretive class.
 *
 * KEY AGENTS:
 *   - rabbinic_scholarly_authority: Primary beneficiary and agenda-setter (institutional/mobile) â defines and certifies what counts as study
 *   - lay_households: Payers and secondary beneficiaries (moderate/constrained) â fund the institutions and receive mediated fulfillment
 *   - kohanim_lineage: Excluded seat (moderate/constrained) â the hereditary performers whose office is deferred
 *   - temple_restoration_movements: Excluded seat (organized/identity_locked) â would restore performance rather than study
 *   - women_householders: Excluded seat (powerless/constrained) â outside the certified study houses
 *   - academic_talmud_scholars: Analytical observer (analytical/analytical) â documents the transformation without adjudicating it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_kernel__study_as_exercise_reading, 0.3).
domain_priors:suppression_score(sacrifice_obligation_kernel__study_as_exercise_reading, 0.25).
domain_priors:theater_ratio(sacrifice_obligation_kernel__study_as_exercise_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__study_as_exercise_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__study_as_exercise_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__study_as_exercise_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_kernel__study_as_exercise_reading, tangled_rope).
narrative_ontology:human_readable(sacrifice_obligation_kernel__study_as_exercise_reading, "Study as Exercise of the Sacrifice Obligation").
narrative_ontology:topic_domain(sacrifice_obligation_kernel__study_as_exercise_reading, "religious/halakhic").

domain_priors:requires_active_enforcement(sacrifice_obligation_kernel__study_as_exercise_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_kernel__study_as_exercise_reading, '3b423df9-d0a0-40ed-a227-af2e3ec1b3f7').
narrative_ontology:cs_kernel_codification('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', fixed_text).
narrative_ontology:cs_authority_grounding('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', lineage).
narrative_ontology:cs_interpretation_layer_present('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7').
narrative_ontology:cs_reading_relation('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', sacrifice_obligation_kernel__performance_only_reading, influences).
narrative_ontology:cs_reading_relation('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', sacrifice_obligation_kernel__messianic_suspension_reading, coexists_with).
narrative_ontology:cs_reading_relation('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', sacrifice_obligation_kernel__symbolic_archive_reading, coexists_with).
narrative_ontology:cs_axiom('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', foundational, study_is_exercise_of_sacrifice_obligation).
narrative_ontology:cs_axiom_status(study_is_exercise_of_sacrifice_obligation, holdable).
narrative_ontology:cs_axiom_grounding('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', study_is_exercise_of_sacrifice_obligation, theological).
narrative_ontology:cs_axiom('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', secondary, intellectual_engagement_occupies_obligation).
narrative_ontology:cs_axiom_status(intellectual_engagement_occupies_obligation, holdable).
narrative_ontology:cs_axiom_grounding('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', intellectual_engagement_occupies_obligation, conventional).
narrative_ontology:cs_reference_frame('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', study_as_avodah_framework).
narrative_ontology:cs_drift_state('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', contemporary_post_emancipation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3b423df9-d0a0-40ed-a227-af2e3ec1b3f7', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_kernel__study_as_exercise_reading, sacrifice_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__study_as_exercise_reading, rabbinic_scholarly_authority).
narrative_ontology:constraint_victim(sacrifice_obligation_kernel__study_as_exercise_reading, lay_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_kernel__study_as_exercise_reading, lay_households).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__study_as_exercise_reading, study_as_avodah_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and administers the curriculum of sacrificial law, ordains who may certify fulfillment, and interprets what counts as study. Communal support, honors, and legal authority flow to it as a consequence of that interpretive gate. Its authority is portable across communities and jurisdictions, so its structural exit is comparatively open.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, rabbinic_scholarly_authority, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_kernel__study_as_exercise_reading, rabbinic_scholarly_authority, beneficiary).

% Fund the study institutions and recite the offerings in prayer, receiving continuity, education, and a mediated share in the obligation. They cannot perform the sacrifice and cannot certify their own fulfillment; leaving means exiting observance or the community, both costly.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, lay_households, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_kernel__study_as_exercise_reading, lay_households, beneficiary).

% The hereditary performers of the cult. Under this arrangement their office is postponed: they keep residual honors (the priestly blessing, the first aliyah) while the exercise of the obligation is certified by scholars. Restoration would return the role to them; until then they wait inside a structure that defines them by an office they cannot occupy.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, kohanim_lineage, excluded,
    moderate, generational, constrained, national).

% Prepare for rebuilding and renewed offerings: they train priests, fashion vessels, and lobby for access to the sacred site. The arrangement treats their goal as a future horizon while treating their present activity as not itself fulfillment. Their commitment is identity-constitutive; leaving it would dissolve the group.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, temple_restoration_movements, excluded,
    organized, generational, identity_locked, national).

% Obligated in the sacrificial laws and in learning them, but generally outside the elite study houses where study is certified as the exercise of the obligation. Their participation runs through household practice, prayer, and mediated merit, so access to the certified mode is indirect rather than direct.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, women_householders, excluded,
    powerless, biographical, constrained, local).

% Study the doctrine historically and philologically: its Talmudic sources, its embedding in the liturgy, and the institutional interests it served. They neither collect from the arrangement nor bear its costs; their output describes the transformation without adjudicating its halakhic truth.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__study_as_exercise_reading, academic_talmud_scholars, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns a community on how a divinely commanded, currently unperformable sacrifice obligation is occupied: it fixes what counts as study, transmits the corpus intact, embeds it in liturgy, and gives scholars, householders, and priests a shared account of what fulfillment is.
% TRANSFER_FUNCTION: Moves time, textual labor, and communal material support from householders to scholarly institutions, and moves certified fulfillment, education, and legal guidance back. It also reassigns the exercise of the obligation from the hereditary priesthood to the interpretive class.
% ABSENT_VOICES: Those who would perform rather than study (restoration movements), the priestly lineage whose office is deferred, women kept outside the elite study houses where fulfillment is certified, and the sacrificial animals whose use is deferred rather than abolished. Each sits at the margin of the conversation that the same authority defines.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, the curriculum of the sacrificial orders, the recitation of the offerings in prayer, the scholarly economy built on certifying fulfillment, and the ordinary sense of occupying an inoperable obligation would all reorganize. Restoration movements would gain relative ground, and many householders would experience the obligation as either obsolete or purely performative.
% FOUNDING_PROBLEM: The destruction of the Temple left a commanded, identity-constitutive, animal-based obligation with no object and no altar, and a community that needed to keep both the obligation and the knowledge of it alive across an indefinite interval.
% FOUNDING_PROBLEM_CORROBORATION: Inside the tradition, the Talmudic formulation and the liturgy that recites the offerings attest both the problem and the study response. Outside the benefiting parties, academic Talmudists and historians of liturgy document the post-destruction transformation of sacrifice into study and prayer, and restoration movements corroborate that the problem is unresolved by insisting on performance.
narrative_ontology:disappearance_verdict(sacrifice_obligation_kernel__study_as_exercise_reading, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_kernel__study_as_exercise_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_kernel__study_as_exercise_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_kernel__study_as_exercise_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_kernel__study_as_exercise_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_kernel__study_as_exercise_reading_tests).
:- end_tests(sacrifice_obligation_kernel__study_as_exercise_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.30. The reading's own lights would put it near zero, since study costs nothing but time and distributes merit to whoever engages; the authored value records the asymmetry the reading itself names in its beneficiary, the interpretive class that certifies what counts as fulfillment and through which communal support flows. Suppression is low (0.25): the doctrine works mostly by authority and habit, and its coercive peak is historical (communal bans in the medieval period) rather than structural. Theater is 0.40: a substantial share of the practice maintains an apparatus that cannot be operated, which is exactly what the doctrine justifies. Accessibility collapse (0.45) and resistance (0.35) are moderate because rival accounts of the obligation remain available and are actively pressed by restoration movements and secular critique. The measurement series shares a single time grid (0, 400, 800, 1200, 1600, 2000) so no metric is silently backfilled from an end state.
 *
 * PERSPECTIVAL GAP:
 *   The scholarly seat experiences the arrangement as a service it provides and is supported for; its directionality should sit near the beneficiary end. Household seats experience the same structure as a mediated obligation they fund but cannot certify; their directionality sits nearer the middle. The priestly seat experiences it as exclusion from the office that defines it, and restoration movements experience it as delegitimation. The engine computes these differences from declared roles and exit options rather than from any seat's self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive authority is declared a beneficiary with portable exit, so the derivation should put it at the subsidy end (low d). Lay households are declared both payers and beneficiaries with constrained exit, which should land them mid-range: they carry material cost and receive continuity. The priestly lineage and restoration movements are declared neither beneficiaries nor victims; their d comes from the power-atom fallback plus their exit options (constrained and identity-locked respectively). Observers are analytical and neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   Two misreadings are live: pure extraction (a monopoly manufacturing its own necessity) and pure coordination (a faithful community preserving what it cannot perform). The story declares both a coordination function and a named beneficiary, and leaves the size of the transfer to an omega, so the classification is tied to structure rather than to either party's framing. The genealogy entry records a contested founding-problem status against a world_rearranges verdict, so no dead-mandate mismatch is asserted. Fixing cost is prohibitive: removal would cost the institutions their curriculum, their revenue, and a constitutive identity, far exceeding the benefit any single seat would capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    interpretive_monopoly_extraction,
    'Does the doctrine route material support and authority to the interpretive class in excess of the coordinating service it performs?',
    'Compare communal funding, honors, and legal authority flowing to scholars across communities with different interpretive arrangements, and measure how much laypeople participate in the study that is certified as fulfillment.',
    'If the transfer far exceeds service cost, lay seats move toward snare; if it tracks service, rope is the better classification for them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_monopoly_extraction, empirical, 'Size of the scholarly class''s share of the benefits.').

omega_variable(
    study_fulfillment_vs_preparation,
    'Is study the exercise of the obligation or a meritorious preparation that leaves it unmet?',
    'Halakhic consequence analysis: whether one who has studied still bears the obligation when performance becomes possible, and whether the obligation''s sanctions attach to study as they do to performance.',
    'If preparation only, the arrangement is a scaffold for performance rather than a fulfillment, and the beneficiary structure shifts from monopoly to service.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(study_fulfillment_vs_preparation, conceptual, 'Fulfillment or preparation.').

omega_variable(
    kernel_reading_contest,
    'Which reading of the sacrifice obligation kernel is authoritative: study-as-exercise, performance-only, messianic suspension, or symbolic archive?',
    'Not resolvable by data alone: it turns on normative commitments about revelation, history, and the authority of the tradition.',
    'This story instantiates only the study_as_exercise_reading. A performance-only sibling would raise extractiveness to include the animal-use cost and make the priesthood the primary beneficiary; a suspension sibling would lower it and treat study as readiness; an archive sibling would drop the halakhic claim altogether.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, preference, 'Committer-axis under-determination of the kernel.').

omega_variable(
    victim_set_under_authorized_transformation,
    'Is the minimal victim set a genuine authorized transformation, or are there unrecorded victims (the priestly lineage, women outside certified study, the animals whose use is deferred)?',
    'Track the actual costs each group bears relative to a counterfactual performance regime, and check who exits and at what price.',
    'A non-empty victim set would raise extractiveness and move those seats toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_under_authorized_transformation, conceptual, 'Whether the transformation is costless.').

omega_variable(
    deferred_animal_use,
    'Does the study reading spare the sacrificial animals or merely defer their use until restoration?',
    'Check whether the reading treats the sacrificial apparatus as normative for the future and whether its adherents support restoration.',
    'If deferral, the animals remain potential targets of the arrangement''s continuation, and the low extraction is provisional rather than structural.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(deferred_animal_use, conceptual, 'Sparing versus deferral of animal use.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_kernel__study_as_exercise_reading, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacrifice_study_reading_tr_t0, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sacrifice_study_reading_tr_t400, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 400, 0.25).
narrative_ontology:measurement(sacrifice_study_reading_tr_t800, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 800, 0.3).
narrative_ontology:measurement(sacrifice_study_reading_tr_t1200, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 1200, 0.32).
narrative_ontology:measurement(sacrifice_study_reading_tr_t1600, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 1600, 0.36).
narrative_ontology:measurement(sacrifice_study_reading_tr_t2000, sacrifice_obligation_kernel__study_as_exercise_reading, theater_ratio, 2000, 0.4).

% Extraction over time
narrative_ontology:measurement(sacrifice_study_reading_be_t0, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 0, 0.16).
narrative_ontology:measurement(sacrifice_study_reading_be_t400, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 400, 0.22).
narrative_ontology:measurement(sacrifice_study_reading_be_t800, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 800, 0.28).
narrative_ontology:measurement(sacrifice_study_reading_be_t1200, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 1200, 0.3).
narrative_ontology:measurement(sacrifice_study_reading_be_t1600, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 1600, 0.26).
narrative_ontology:measurement(sacrifice_study_reading_be_t2000, sacrifice_obligation_kernel__study_as_exercise_reading, base_extractiveness, 2000, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(sacrifice_study_reading_su_t0, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(sacrifice_study_reading_su_t400, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 400, 0.25).
narrative_ontology:measurement(sacrifice_study_reading_su_t800, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 800, 0.45).
narrative_ontology:measurement(sacrifice_study_reading_su_t1200, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 1200, 0.55).
narrative_ontology:measurement(sacrifice_study_reading_su_t1600, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 1600, 0.45).
narrative_ontology:measurement(sacrifice_study_reading_su_t2000, sacrifice_obligation_kernel__study_as_exercise_reading, suppression_requirement, 2000, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_kernel__study_as_exercise_reading, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__study_as_exercise_reading, sacrifice_obligation_kernel__performance_only_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__study_as_exercise_reading, sacrifice_obligation_kernel__messianic_suspension_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__study_as_exercise_reading, sacrifice_obligation_kernel__symbolic_archive_reading).

% DUAL FORMULATION NOTE:
% This is one of four readings of sacrifice_obligation_kernel. They share the referent (the sacrifice obligation) but not extractiveness: the study reading is far less extractive than a performance regime that consumes animals, and far more halakhically committed than an archive reading that makes no claim. The edge set records the shared kernel so contamination and comparison analyses can group them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
