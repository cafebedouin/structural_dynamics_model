% ============================================================================
% CONSTRAINT STORY: aneyoshi_stone_commitment__behavioral_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_stone_commitment__behavioral_competence_reading, []).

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
 *   constraint_id: aneyoshi_stone_commitment__behavioral_competence_reading
 *   human_readable: Aneyoshi Tsunami Stone as Live Settlement Boundary
 *   domain: disaster_anthropology/commitment_systems
 *
 * SUMMARY:
 *   The Aneyoshi stone stands on a slope above a small harbor in what is now
 *   Miyako, Iwate. Inscribed after the 1933 Sanriku tsunami, it instructs
 *   descendants not to build below it. This constraint treats the inscription
 *   as what it says: a land-use rule that stayed operative for 78 years,
 *   transmitted by the parish, applied in household decisions about house
 *   sites, and vindicated in 2011 when the households above the line survived
 *   the wave that inundated the harbor below. The reading does not claim the
 *   stone was the only cause of survival; it claims the stone functioned as a
 *   regulatory mechanism rather than a memorial. Extraction is authored as
 *   very low because the rule collects no rent: its cost is uphill land,
 *   daily distance from the sea, and the labor of observance, and those costs
 *   were accepted by the households that bore them.
 *
 * KEY AGENTS:
 *   - aneyoshi_resident_households: primary beneficiary (organized/constrained) - receive the line's protection, pay in uphill land and distance
 *   - descendant_generations: inherited beneficiary (powerless/identity_locked) - protected if they stay, obliged if they return
 *   - aneyoshi_ujiko_parish_association: agenda setter and custodian (organized/identity_locked) - transmits and maintains the rule, collects nothing
 *   - municipal_land_use_authority: competing agenda setter (institutional/mobile) - permits, hazard zones, reconstruction plans
 *   - coastal_defense_infrastructure_program: competing agenda setter (institutional/mobile) - shoreline engineering authority
 *   - tsunami_historians_and_anthropologists: analytical observer (analytical/analytical) - can corroborate or dissolve the reading
 *   - emigrant_descendants: excluded claimant (moderate/mobile) - inheritance claims without a voice at the observances
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_stone_commitment__behavioral_competence_reading, 0.08).
domain_priors:suppression_score(aneyoshi_stone_commitment__behavioral_competence_reading, 0.22).
domain_priors:theater_ratio(aneyoshi_stone_commitment__behavioral_competence_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__behavioral_competence_reading, extractiveness, 0.08).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__behavioral_competence_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(aneyoshi_stone_commitment__behavioral_competence_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_stone_commitment__behavioral_competence_reading, rope).
narrative_ontology:human_readable(aneyoshi_stone_commitment__behavioral_competence_reading, "Aneyoshi Tsunami Stone as Live Settlement Boundary").
narrative_ontology:topic_domain(aneyoshi_stone_commitment__behavioral_competence_reading, "disaster_anthropology/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_stone_commitment__behavioral_competence_reading, '9a60dd61-b944-4bd3-83dc-4d784a52d780').
narrative_ontology:cs_kernel_codification('9a60dd61-b944-4bd3-83dc-4d784a52d780', fixed_text).
narrative_ontology:cs_authority_grounding('9a60dd61-b944-4bd3-83dc-4d784a52d780', lineage).
narrative_ontology:cs_interpretation_layer_present('9a60dd61-b944-4bd3-83dc-4d784a52d780').
narrative_ontology:cs_reading_relation('9a60dd61-b944-4bd3-83dc-4d784a52d780', aneyoshi_stone_commitment__commemorative_husk_reading, coexists_with).
narrative_ontology:cs_axiom('9a60dd61-b944-4bd3-83dc-4d784a52d780', foundational, inscription_binds_land_use).
narrative_ontology:cs_axiom_status(inscription_binds_land_use, holdable).
narrative_ontology:cs_axiom_grounding('9a60dd61-b944-4bd3-83dc-4d784a52d780', inscription_binds_land_use, conventional).
narrative_ontology:cs_axiom('9a60dd61-b944-4bd3-83dc-4d784a52d780', foundational, compliance_preserved_households_in_2011).
narrative_ontology:cs_axiom_status(compliance_preserved_households_in_2011, holdable).
narrative_ontology:cs_axiom_grounding('9a60dd61-b944-4bd3-83dc-4d784a52d780', compliance_preserved_households_in_2011, empirically_contingent).
narrative_ontology:cs_reference_frame('9a60dd61-b944-4bd3-83dc-4d784a52d780', stone_as_binding_settlement_boundary).
narrative_ontology:cs_drift_state('9a60dd61-b944-4bd3-83dc-4d784a52d780', post_2011_reconstruction, gap(revival_pressure, minor, true)).
narrative_ontology:cs_created_at('9a60dd61-b944-4bd3-83dc-4d784a52d780', '').
narrative_ontology:cs_kernel_id(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_stone_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_resident_households).
narrative_ontology:constraint_beneficiary(aneyoshi_stone_commitment__behavioral_competence_reading, descendant_generations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_resident_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live above the stone's line, with houses, fields, and graves on the slope and the harbor and fishing grounds below. They receive the protection the line affords and pay for it in daily distance, in flat land they cannot build on, and in the labor of maintaining the stone and its observances. Leaving for wage work elsewhere is possible, but it means abandoning inherited land, so their choice is narrower than it looks.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_resident_households, beneficiary,
    organized, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_resident_households, payer).

% Inherit the village's land, its rule, and its account of the waves without having chosen any of them. The line protects them if they stay and obliges them if they return; their sense of who they are is fused with the place, so leaving is not a simple option even when there is no house and no work.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, descendant_generations, beneficiary,
    powerless, generational, identity_locked, local).

% Cares for the stone, decides when it is cleaned and read, and repeats the line to each household. Its authority is not written down: it is the standing of elders and the memory of the waves. It collects nothing from the rule; what it spends is time and ritual, and what it stands to lose as the community ages is the practice itself.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_ujiko_parish_association, agenda_setter,
    organized, generational, identity_locked, local).

% Administers building permits, disaster hazard zones, and reconstruction plans. Its rules arrive as maps and statutes rather than as an inscribed line, and since 2011 it has had its own reasons to prefer high ground. It can treat the stone's line as a datum or override it with a designated zone, and it does not depend on the village's memory to do its work.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, municipal_land_use_authority, agenda_setter,
    institutional, generational, mobile, regional).

% Builds seawalls, breakwaters, and coastal roads, and its engineering authority has long promised protection at the shoreline rather than by retreat. Its works decide where flat land exists and where it is considered safe to build; in 2011 its structures were overtopped. It is not answerable to the stone, and its budget does not depend on the village's rule.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, coastal_defense_infrastructure_program, agenda_setter,
    institutional, generational, mobile, national).

% Read the stone as evidence: of wave heights, of vernacular risk memory, of how a small community organized itself. They can date the inscription, model run-up against the house sites, and compare villages. They bear none of the rule's costs and decide none of its applications, and their accounts can either support or dissolve the villagers' own reading of what the stone did.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, tsunami_historians_and_anthropologists, observer,
    analytical, generational, analytical, global).

% Left the village for cities and no longer appear at the observances, though they hold inheritance claims to land above the line. They would have something to say about whether the rule binds their property and about which account of 2011 they wish to inherit; they are not in the conversation that decides it.
narrative_ontology:constraint_stakeholder(aneyoshi_stone_commitment__behavioral_competence_reading, emigrant_descendants, excluded,
    moderate, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(aneyoshi_stone_commitment__behavioral_competence_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps settlement above a remembered inundation line so that a small coastal community can live beside a hazardous bay across generations without re-deriving the hazard each time: the stone encodes a wave record and a building rule in a durable public marker any household can consult.
% TRANSFER_FUNCTION: Moves safety and continuity to resident households and their descendants, paid for with uphill land, daily distance from the harbor, and the labor of maintaining the stone and its observances. Nothing is transferred out of the village: there is no rent collector.
% ABSENT_VOICES: Emigrant descendants holding inheritance claims are not present when the rule is invoked, and neither are would-be downslope builders, whose case is represented only by the pull of the harbor economy. In the wider region, households in settlements that built below their own stones' lines and were destroyed in 2011 cannot testify about what the line was worth.
% DISAPPEARANCE_RATIONALE: If the commitment vanished overnight, the priority of uphill plots, the parish's transmission role, and the village's account of itself would all lose their object, and the flat harbor-adjacent land would be built on within a generation. The wave hazard would not vanish, but the arrangement that carries its memory would.
% FOUNDING_PROBLEM: Houses built near the harbor were destroyed by the Sanriku tsunamis, most recently in 1933; survivors needed a rule that would keep their descendants from rebuilding in the inundation zone after the memory of the wave had faded.
% FOUNDING_PROBLEM_CORROBORATION: Tsunami science attests the hazard independently of the village, the 1896 and 1933 wave records are documented outside the beneficiary set, and 2011 run-up measured against the house sites attests the problem's continued freshness. The village's account of the founding problem is therefore corroborated by sources it does not control.
narrative_ontology:disappearance_verdict(aneyoshi_stone_commitment__behavioral_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(aneyoshi_stone_commitment__behavioral_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_stone_commitment__behavioral_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_stone_commitment__behavioral_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_stone_commitment__behavioral_competence_reading, 0.08, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_stone_commitment__behavioral_competence_reading_tests).
:- end_tests(aneyoshi_stone_commitment__behavioral_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is very low (0.08): the rule collects no rent, and what it costs is land and distance rather than transfer. Suppression is low (0.22): compliance is carried by expectation and the standing of elders, and exit from the village has always been physically available. Accessibility collapse is moderate (0.45): building below the line was possible and happened in neighboring settlements, so the rule's persistence is evidence of its force rather than of physical impossibility. Resistance is moderate-low (0.30): the harbor economy and postwar convenience pressed against the line, and the parish's authority had to be renewed, notably after the 1960 Chile tsunami. Theater is moderate (0.28) and was higher mid-century (0.40 in 1993), when few new houses were being built and upkeep was more ceremonial than decisional; 2011 re-functionalized it. All three tracked metrics are authored on one shared grid (0, 27, 40, 60, 78) so no metric is silently backfilled at earlier times.
 *
 * PERSPECTIVAL GAP:
 *   From the parish's seat the stone is an instruction with living authority; from the municipal planner's seat it is one datum among hazard maps and permits; from the historian's seat it is evidence of vernacular risk memory; from the descendants' seat it is an inherited obligation that shapes identity. The engine computes per-seat types from these positions. The very low story-level extraction is the village-side view; seats that must work through state planning can experience the same stone as irrelevant rather than as coordination.
 *
 * DIRECTIONALITY LOGIC:
 *   Resident households and descendant generations are the beneficiaries: the line subsidizes their safety and continuity, and their constrained exit is a property of land and inheritance rather than of coercion, which keeps them nearer the beneficiary end than a trapped reading would put them. The parish bears maintenance without collecting anything, so it sits near symmetric. The municipal and coastal-defense seats neither pay nor collect from the stone; their authority is independent of it. No agent is a full target, and no seat captures the constraint's gain - the protection is non-excludable within the village - so gain_flow is authored as diffuse.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophic question is whether the stone's mandate died while its observance continued. Under this reading the founding problem (inundation) is live, the rule was applied in land-use decisions, and 2011 re-grounded rather than retired it; the theater ratio never dominated the functional ratio. If the rule were merely commemorative, the mandate would be dead, the theater ratio would be dominant, and the constraint would be a piton-like observance; the metrics authored here say otherwise, and the omegas record what evidence would change that. Mandatrophy is therefore unresolved rather than resolved in this reading's favor.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_location,
    'This constraint is one reading of kernel aneyoshi_stone_commitment: where do the readings actually disagree?',
    'Structural comparison of the readings'' axioms - whether the inscription is taken to bind land use (behavioral_competence_reading) or to commemorate a commitment no longer enforced (commemorative_husk_reading) - resolved by evidence on building decisions rather than by interpretation of the text.',
    'If the commemorative reading holds, land-use extraction is near zero while the theater ratio is high; if the behavioral reading holds, extraction is low and theater low. The readings author different metrics over the same referent and are separate constraints, not one constraint with a measurement parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_location, conceptual, 'Location of the disagreement between the kernel''s readings.').

omega_variable(
    causal_link_2011_survival,
    'Was the survival of Aneyoshi''s households in 2011 causally due to compliance with the stone''s line, or to valley topography, house elevation, evacuation timing, and the wave''s path?',
    'Run-up and inundation modeling compared against the actual house sites, counterfactual placement below the line, and comparison with neighboring settlements where stones were not honored.',
    'If compliance is not causal, the reading''s foundational empirical axiom fails and the constraint is better described as observance; if causal, the stone is an operative risk rule and the low extraction is the cost of a working coordination mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_link_2011_survival, empirical, 'Whether compliance caused survival or coincided with it.').

omega_variable(
    operational_force_across_78_years,
    'Did the stone actually decide building locations across 1933-2011, or did the village simply never have the opportunity to build below?',
    'Cadastral and household records, house-site histories, permit records, and oral histories of families who considered downslope plots.',
    'If no building was ever attempted below, the rule is untested rather than binding, and its operational force is lower than this reading claims - which would raise the theater ratio and push toward the sibling reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(operational_force_across_78_years, empirical, 'Whether the rule constrained decisions or merely coincided with them.').

omega_variable(
    framing_inscription_vs_practice,
    'Is the operative rule the stone''s inscription, or the community''s unwritten practice that the stone merely records?',
    'Compare settlements with similar practices but no stones, and settlements with stones but no practice, to identify which element actually governs building decisions.',
    'If practice is primary and the stone secondary, the kernel is mislocated: the constraint is a settlement norm rather than a text, kernel_codification shifts from fixed_text to implicit, and the reference frame changes accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(framing_inscription_vs_practice, conceptual, 'Whether the kernel is the inscription or the practice it records.').

omega_variable(
    transmission_viability_post_2011,
    'Can the parish continue to transmit the rule as households age and disperse after 2011?',
    'Household counts, migration records, observance participation, and whether new households settle above the line.',
    'If transmission fails, the low extraction is a terminal state: operational force would decay into observance and the kernel''s other reading would become the accurate description over time.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_viability_post_2011, empirical, 'Whether the rule survives its transmitters.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_stone_commitment__behavioral_competence_reading, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(aney_tr_t27, aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 27, 0.15).
narrative_ontology:measurement(aney_tr_t40, aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(aney_tr_t60, aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement(aney_tr_t78, aneyoshi_stone_commitment__behavioral_competence_reading, theater_ratio, 78, 0.28).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_stone_commitment__behavioral_competence_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(aney_be_t27, aneyoshi_stone_commitment__behavioral_competence_reading, base_extractiveness, 27, 0.1).
narrative_ontology:measurement(aney_be_t40, aneyoshi_stone_commitment__behavioral_competence_reading, base_extractiveness, 40, 0.14).
narrative_ontology:measurement(aney_be_t60, aneyoshi_stone_commitment__behavioral_competence_reading, base_extractiveness, 60, 0.1).
narrative_ontology:measurement(aney_be_t78, aneyoshi_stone_commitment__behavioral_competence_reading, base_extractiveness, 78, 0.08).

% Suppression requirement over time
narrative_ontology:measurement(aney_su_t0, aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(aney_su_t27, aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 27, 0.35).
narrative_ontology:measurement(aney_su_t40, aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 40, 0.25).
narrative_ontology:measurement(aney_su_t60, aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 60, 0.18).
narrative_ontology:measurement(aney_su_t78, aneyoshi_stone_commitment__behavioral_competence_reading, suppression_requirement, 78, 0.22).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_stone_commitment__behavioral_competence_reading, information_standard).
narrative_ontology:affects_constraint(aneyoshi_stone_commitment__behavioral_competence_reading, aneyoshi_stone_commitment__commemorative_husk_reading).

% DUAL FORMULATION NOTE:
% Kernel aneyoshi_stone_commitment: this story is the behavioral_competence_reading (stone as live land-use rule, very low epsilon). The sibling commemorative_husk_reading authors the same referent with the opposite structural claim (observance without behavioral constraint). The two are linked so that evidence or degradation in one propagates to the other; they are two constraints over one kernel, not two measurements of one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
