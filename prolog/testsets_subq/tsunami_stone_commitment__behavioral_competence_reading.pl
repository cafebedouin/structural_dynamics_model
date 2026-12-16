% ============================================================================
% CONSTRAINT STORY: tsunami_stone_commitment__behavioral_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tsunami_stone_commitment__behavioral_competence_reading, []).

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
 *   constraint_id: tsunami_stone_commitment__behavioral_competence_reading
 *   human_readable: Tsunami Stone Building-Line Commitment (Behavioral-Competence Reading)
 *   domain: disaster_anthropology/institutional_memory
 *
 * SUMMARY:
 *   Japanese coastal communities have erected stone markers after major
 *   tsunamis for centuries; the Sanriku stones of 1896 and 1933 carry
 *   inscriptions such as 'do not build houses below this point'. The standing
 *   arrangement is a commitment: the stone stores an inundation datum no
 *   living witness can supply, and the community transmits the norm that the
 *   line governs siting. This story is the behavioral-competence reading of
 *   that kernel. On this reading transmission was live: elders kept the
 *   observance, taught the names of the drowned, and pressed households that
 *   proposed to build below the stone, and the 2011 Tohoku tsunami is a test
 *   the reading claims to pass where the norm was kept, while villages that
 *   had drifted downhill were destroyed. The rival commemorative-husk reading
 *   holds that the same stones had decayed into symbolic artifacts and that
 *   compliance was coincidental. Only the behavioral reading is generated
 *   here; the committer disagreement is carried by omega variables and by
 *   cs_structure.
 *
 * KEY AGENTS:
 *   - coastal_households: beneficiary seat (moderate/constrained) - inherit the protection and carry the building-line cost
 *   - stone_keeping_elders: agenda-setter seat (moderate/constrained) - transmit and informally enforce the norm
 *   - heir_generation_residents: beneficiary seat with real exit (moderate/mobile) - the generation whose acceptance decides whether transmission continues
 *   - municipal_reconstruction_planners: institutional agenda-setter (institutional/constrained) - hold the legal instruments that can ratify or override the line
 *   - tsunami_hazard_researchers: analytical observer (analytical/analytical) - reconstruct recurrence and test the line against deposits
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tsunami_stone_commitment__behavioral_competence_reading, 0.08).
domain_priors:suppression_score(tsunami_stone_commitment__behavioral_competence_reading, 0.18).
domain_priors:theater_ratio(tsunami_stone_commitment__behavioral_competence_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__behavioral_competence_reading, extractiveness, 0.08).
narrative_ontology:constraint_metric(tsunami_stone_commitment__behavioral_competence_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tsunami_stone_commitment__behavioral_competence_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(tsunami_stone_commitment__behavioral_competence_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tsunami_stone_commitment__behavioral_competence_reading, rope).
narrative_ontology:human_readable(tsunami_stone_commitment__behavioral_competence_reading, "Tsunami Stone Building-Line Commitment (Behavioral-Competence Reading)").
narrative_ontology:topic_domain(tsunami_stone_commitment__behavioral_competence_reading, "disaster_anthropology/institutional_memory").

domain_priors:requires_active_enforcement(tsunami_stone_commitment__behavioral_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tsunami_stone_commitment__behavioral_competence_reading, 'a6cd9122-1d6c-4967-bd65-e13d8daf31fb').
narrative_ontology:cs_kernel_codification('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', fixed_text).
narrative_ontology:cs_authority_grounding('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', lineage).
narrative_ontology:cs_interpretation_layer_present('a6cd9122-1d6c-4967-bd65-e13d8daf31fb').
narrative_ontology:cs_reading_relation('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', tsunami_stone_commitment__commemorative_husk_reading, coexists_with).
narrative_ontology:cs_axiom('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', foundational, inscribed_line_binds_settlement).
narrative_ontology:cs_axiom_status(inscribed_line_binds_settlement, holdable).
narrative_ontology:cs_axiom_grounding('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', inscribed_line_binds_settlement, empirically_contingent).
narrative_ontology:cs_axiom('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', foundational, transmission_carries_normative_force).
narrative_ontology:cs_axiom_status(transmission_carries_normative_force, holdable).
narrative_ontology:cs_axiom_grounding('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', transmission_carries_normative_force, conventional).
narrative_ontology:cs_reference_frame('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', living_ancestral_warning).
narrative_ontology:cs_drift_state('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', post_2011_reconstruction, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a6cd9122-1d6c-4967-bd65-e13d8daf31fb', '').
narrative_ontology:cs_kernel_id(tsunami_stone_commitment__behavioral_competence_reading, tsunami_stone_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__behavioral_competence_reading, coastal_households).
narrative_ontology:constraint_beneficiary(tsunami_stone_commitment__behavioral_competence_reading, heir_generation_residents).
narrative_ontology:constraint_vindicates(tsunami_stone_commitment__behavioral_competence_reading, ancestral_experience_as_hazard_evidence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live on the elevated terrace above the inscribed line and inherit both the protection and the building rule. They carry the daily cost of steeper access and smaller usable plots, and they hold the intergenerational benefit of a settlement sited above recorded inundation. Leaving means severing a fishing livelihood and kinship network; staying means accepting the line as a condition of residence.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__behavioral_competence_reading, coastal_households, beneficiary,
    moderate, generational, constrained, local).

% Hold the norm in custody: they recite the inundation history at the stone, keep the annual observance, press households that propose to build below the line, and teach children the names of the ancestors who set it. Their authority is traditional rather than legal, and it lasts only while the next generation accepts the telling.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__behavioral_competence_reading, stone_keeping_elders, agenda_setter,
    moderate, generational, constrained, local).

% The generation that must accept or drop the norm. They inherit the protected site but can leave for urban employment, and the norm's force depends on whether they find the old warning credible. They are the ones for whom the stone must still mean more than heritage.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__behavioral_competence_reading, heir_generation_residents, beneficiary,
    moderate, generational, mobile, regional).

% Set building permits, reconstruction zones, and coastal-defense budgets. The stone line is one input among many, and after 2011 it competes with engineered seawall standards that allow low-lying land to be reoccupied behind higher walls. They hold the legal instruments that can ratify the line or quietly override it.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__behavioral_competence_reading, municipal_reconstruction_planners, agenda_setter,
    institutional, generational, constrained, regional).

% Reconstruct recurrence intervals from deposits and historical records and test whether the inscribed lines match actual maximum inundation. They translate the stone's experiential datum into evidence that planners can use or dismiss.
narrative_ontology:constraint_stakeholder(tsunami_stone_commitment__behavioral_competence_reading, tsunami_hazard_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tsunami_stone_commitment__behavioral_competence_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a coastal settlement above the historical inundation line across generations that cannot remember the flood themselves: the stone stores the datum and the transmitted norm converts it into a standing building decision, solving an intergenerational information and commitment problem that no living witness can solve alone.
% TRANSFER_FUNCTION: Moves land-use value and household labor from the low-lying littoral to the elevated terrace, and moves the record of ancestral catastrophe into the present as a rule. No rent is captured: the households that bear the higher building cost are the households whose lives the line protects.
% ABSENT_VOICES: The dead of earlier inundations cannot testify except through the stone; households who would prefer the flat land and harbor access are not present when the line is adjudicated; and future residents inherit the norm without a seat at its making. Their objection would be that the line is a cost imposed by the past on the present.
% DISAPPEARANCE_RATIONALE: If the norm vanished overnight, low-lying plots would be reoccupied within a generation as memory of the flood faded and harbor access pulled settlement downhill; the arrangement of the village, and its survival margin in the next inundation, would change.
% FOUNDING_PROBLEM: Recurrent, multi-century-interval tsunami inundation of coastal settlements that no individual or single generation can remember, in a setting where the low-lying land is the most useful land.
% FOUNDING_PROBLEM_CORROBORATION: The 2011 inundation is the external witness: water reached below the stones again. Sediment and deposit studies by tsunami researchers independently attest recurrence, and villages that kept the line (Aneyoshi's households stayed above the stone) recorded no dead from the wave.
narrative_ontology:disappearance_verdict(tsunami_stone_commitment__behavioral_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(tsunami_stone_commitment__behavioral_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tsunami_stone_commitment__behavioral_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tsunami_stone_commitment__behavioral_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tsunami_stone_commitment__behavioral_competence_reading, 0.08, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tsunami_stone_commitment__behavioral_competence_reading_tests).
:- end_tests(tsunami_stone_commitment__behavioral_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is rope: the arrangement solves a genuine intergenerational coordination problem (remembering a hazard whose return period exceeds memory) with minimal coercive overhead, the participants are net beneficiaries, and no seat captures a rent from it. Extractiveness is authored very low (0.08) because the norm's material exaction is the land-use option it forecloses on the households who are themselves its beneficiaries; suppression is low (0.18) because enforcement is social pressure and storytelling, not coercion; theater is low (0.15) because in transmitting communities the observance is tied to actual siting decisions rather than substituting for them; accessibility collapse is moderate (0.35) because building below the line remained possible throughout; resistance is low (0.2) because opposition came mainly from development pressure rather than organized contestation. Piton was considered and rejected: the piton profile (atrophied primary function, theatrical maintenance, no party benefiting enough to maintain it or hurt enough to fix it) describes the sibling commemorative-husk reading, not this one. The measurement series share one eight-point grid (0, 37, 55, 70, 85, 95, 115, 130 indexing 1896, 1933, 1951, 1966, 1981, 1991, 2011, 2026); theater rises through the twentieth century as observance drifts toward commemoration and falls after 2011 as the disaster re-anchors the stones to real outcomes.
 *
 * PERSPECTIVAL GAP:
 *   From the households' seat the line is a protective inheritance with a daily cost in access and usable land; from the elders' seat it is a trust that must be re-earned in each telling; from the planners' seat it is one traditional input competing with engineered defense standards that promise more usable land behind higher walls; from the researchers' seat it is a natural experiment in whether transmitted memory tracks inundation. The same inscription reads as protection, duty, obstacle, or datum depending on the seat, and the engine computes those per-seat differences from the structural data rather than from any authored verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are coastal_households and heir_generation_residents: the constraint subsidizes them with survival margin and inherited siting knowledge, so their directionality sits near the beneficiary end. No victim class is declared because the cost-bearers are the beneficiaries themselves - the elders' transmission labor and the planners' constrained options are maintenance and coordination costs, not extraction. No seat collects a rent from the line, which is why gain_flow is authored as diffuse rather than as any named stakeholder.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy would be the right diagnosis if the founding problem had died while the arrangement persisted. The founding problem is recurrent inundation on a scale no living generation remembers, and it is live: 2011 reset the clock. What the husk reading calls mandatrophy, this reading calls uneven erosion - transmission decayed in some communities and held in others. The classification guards against reading low extraction as inertness: a rope can be quiet and still be working, and the post-2011 record in villages that kept the line is the evidence that the work is real.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where do the behavioral-competence and commemorative-husk readings of the tsunami-stone kernel actually diverge?',
    'Community-level audit of transmission practice (stone observances, school instruction, elders'' sanctioning) paired with settlement-elevation decisions before and after 2011.',
    'If transmission was already nominal before 2011, this reading collapses into the husk reading and the profile becomes piton-like (atrophied function, theatrical maintenance); if transmission was active and compliance followed, the rope profile holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Kernel-reading location: live transmission versus symbolic residue.').

omega_variable(
    compliance_attribution,
    'Did settlements above the stones survive 2011 because of the norm, or because of elevation and luck?',
    'Comparative analysis of villages with and without active stone norms at matched elevation and exposure, plus interviews on why households chose their sites.',
    'If survival is fully explained by topography, the norm''s behavioral force is not demonstrated and the husk reading gains support; if siting decisions tracked the norm, behavioral competence is established.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_attribution, empirical, 'Causal attribution of post-2011 outcomes to the norm.').

omega_variable(
    transmission_mechanism,
    'Is the norm carried by narrative authority, ritual participation, or household material interest in the elevated site?',
    'Ethnographic comparison of communities where the line held against communities where it decayed, separating the contribution of story, ceremony, and economic interest.',
    'If only ritual carries it, the husk reading''s atrophy thesis gains; if narrative authority plus material interest carry it, behavioral competence is robust to ritual decline.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_mechanism, conceptual, 'What mechanism carries the norm across generations.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tsunami_stone_commitment__behavioral_competence_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tsun_tr_t0, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(tsun_tr_t37, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 37, 0.1).
narrative_ontology:measurement(tsun_tr_t55, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 55, 0.12).
narrative_ontology:measurement(tsun_tr_t70, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 70, 0.16).
narrative_ontology:measurement(tsun_tr_t85, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 85, 0.2).
narrative_ontology:measurement(tsun_tr_t95, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 95, 0.24).
narrative_ontology:measurement(tsun_tr_t115, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 115, 0.19).
narrative_ontology:measurement(tsun_tr_t130, tsunami_stone_commitment__behavioral_competence_reading, theater_ratio, 130, 0.15).

% Extraction over time
narrative_ontology:measurement(tsun_be_t0, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(tsun_be_t37, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 37, 0.1).
narrative_ontology:measurement(tsun_be_t55, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 55, 0.08).
narrative_ontology:measurement(tsun_be_t70, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 70, 0.09).
narrative_ontology:measurement(tsun_be_t85, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 85, 0.1).
narrative_ontology:measurement(tsun_be_t95, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 95, 0.11).
narrative_ontology:measurement(tsun_be_t115, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 115, 0.1).
narrative_ontology:measurement(tsun_be_t130, tsunami_stone_commitment__behavioral_competence_reading, base_extractiveness, 130, 0.08).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(tsunami_stone_commitment__behavioral_competence_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tsunami_stone_commitment__behavioral_competence_reading, identity_coordination).
narrative_ontology:affects_constraint(tsunami_stone_commitment__behavioral_competence_reading, tsunami_stone_commitment__commemorative_husk_reading).

% DUAL FORMULATION NOTE:
% Constraint family: two readings of one kernel. This story is the behavioral-competence reading; the sibling is the commemorative-husk reading. They share the referent (the standing tsunami-stone commitment) and differ on whether transmission carried behavioral force, which moves the profile between live coordination (rope) and inert maintenance (piton).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
