% ============================================================================
% CONSTRAINT STORY: aneyoshi_land_use_prohibition__behavioral_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_aneyoshi_land_use_prohibition__behavioral_competence_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: aneyoshi_land_use_prohibition__behavioral_competence_reading
 *   human_readable: Aneyoshi Tsunami Stone Land-Use Prohibition (Behavioral Competence Reading)
 *   domain: disaster_anthropology/land_use/risk_governance
 *
 * SUMMARY:
 *   Aneyoshi is a small settlement on a narrow Sanriku inlet. After the 1933
 *   Showa tsunami, the community erected a stone above the village with an
 *   inscription forbidding houses below that point. This story is the
 *   behavioral_competence reading of the prohibition: the line was a live
 *   land-use rule, maintained by households and the neighborhood association,
 *   and no house was built below it over the 78 years to 2011, when the
 *   Tohoku run-up stopped at the stone while settlements that had rebuilt
 *   below their own stones were destroyed. Extraction is negligible: the rule
 *   withholds convenient land but collects nothing from anyone, and the 2011
 *   record corroborates its siting logic. Assumption stated explicitly:
 *   interval year 0 = 1933 and year 78 = 2011; the metrics describe the
 *   rule's actual operation, while the naturalness of the constraint is a
 *   separate authored claim (see the omegas for the physical-vs-social
 *   persistence question).
 *
 * KEY AGENTS:
 *   - aneyoshi_households: Primary rule-holder (moderate/constrained) - keeps houses above the line, maintains the stone, enforces the norm on peers
 *   - municipal_reconstruction_planners: Institutional agenda-setter (institutional/mobile) - post-2011 seawall and relocation regime that now governs new housing
 *   - heritage_authorities: Commemorative frame administrator (institutional/analytical) - designates and interprets the stone as cultural property
 *   - departed_younger_generation: Excluded (powerless/mobile) - left for urban employment; absent from the land-use conversation
 *   - disaster_anthropologists: Analytical observer (analytical/analytical) - studies the rule as risk communication and customary land-use governance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(aneyoshi_land_use_prohibition__behavioral_competence_reading, 0.05).
domain_priors:suppression_score(aneyoshi_land_use_prohibition__behavioral_competence_reading, 0.15).
domain_priors:theater_ratio(aneyoshi_land_use_prohibition__behavioral_competence_reading, 0.08).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, extractiveness, 0.05).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 0.08).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, accessibility_collapse, 0.82).
narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(aneyoshi_land_use_prohibition__behavioral_competence_reading, mountain).
narrative_ontology:human_readable(aneyoshi_land_use_prohibition__behavioral_competence_reading, "Aneyoshi Tsunami Stone Land-Use Prohibition (Behavioral Competence Reading)").
narrative_ontology:topic_domain(aneyoshi_land_use_prohibition__behavioral_competence_reading, "disaster_anthropology/land_use/risk_governance").

domain_priors:requires_active_enforcement(aneyoshi_land_use_prohibition__behavioral_competence_reading).
domain_priors:emerges_naturally(aneyoshi_land_use_prohibition__behavioral_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(aneyoshi_land_use_prohibition__behavioral_competence_reading, '8252b876-95fb-4c24-9af9-23566e03ba71').
narrative_ontology:cs_kernel_codification('8252b876-95fb-4c24-9af9-23566e03ba71', fixed_text).
narrative_ontology:cs_authority_grounding('8252b876-95fb-4c24-9af9-23566e03ba71', practice).
narrative_ontology:cs_interpretation_layer_present('8252b876-95fb-4c24-9af9-23566e03ba71').
narrative_ontology:cs_reading_relation('8252b876-95fb-4c24-9af9-23566e03ba71', aneyoshi_land_use_prohibition__commemorative_husk_reading, forecloses).
narrative_ontology:cs_axiom('8252b876-95fb-4c24-9af9-23566e03ba71', foundational, prohibition_functioned_as_building_rule).
narrative_ontology:cs_axiom_status(prohibition_functioned_as_building_rule, holdable).
narrative_ontology:cs_axiom_grounding('8252b876-95fb-4c24-9af9-23566e03ba71', prohibition_functioned_as_building_rule, empirically_contingent).
narrative_ontology:cs_axiom('8252b876-95fb-4c24-9af9-23566e03ba71', foundational, ancestral_warning_constitutes_land_use_law).
narrative_ontology:cs_axiom_status(ancestral_warning_constitutes_land_use_law, holdable).
narrative_ontology:cs_axiom_grounding('8252b876-95fb-4c24-9af9-23566e03ba71', ancestral_warning_constitutes_land_use_law, conventional).
narrative_ontology:cs_reference_frame('8252b876-95fb-4c24-9af9-23566e03ba71', living_customary_building_prohibition).
narrative_ontology:cs_drift_state('8252b876-95fb-4c24-9af9-23566e03ba71', contemporary_heritage_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('8252b876-95fb-4c24-9af9-23566e03ba71', '').
narrative_ontology:cs_kernel_id(aneyoshi_land_use_prohibition__behavioral_competence_reading, aneyoshi_land_use_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(aneyoshi_land_use_prohibition__behavioral_competence_reading, ancestral_warning_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold their houses and fields above the stone's line and maintain the stone and its ceremonies. Through the neighborhood association they enforce the building line on one another, and they forgo the flat lowland that would be easier to build on. Leaving is legally possible but means abandoning inherited land and the community that gives the line its force.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__behavioral_competence_reading, aneyoshi_households, agenda_setter,
    moderate, generational, constrained, local).

% Design coastal defenses, zoning, and post-2011 relocation and public housing for the Sanriku coast. They cite the stone with respect while their seawall-and-relocation regime, not the stone, now determines where new housing is permitted. Their instruments can override a village building line through ordinary planning procedure, and they do not live on the side of the line that the wave reaches.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__behavioral_competence_reading, municipal_reconstruction_planners, agenda_setter,
    institutional, generational, mobile, national).

% Designate the stone and its setting as cultural property and interpret it for visitors and school groups. Their mandate is conservation and commemoration of the inscription; they neither set nor enforce the building line, and they bear none of the siting costs it imposes.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__behavioral_competence_reading, heritage_authorities, observer,
    institutional, generational, analytical, national).

% Left Aneyoshi for schooling and wage work in cities and inherit the stone's rule without living under its daily enforcement. They are absent from village land-use decisions, which happen among remaining households, and they would have something to say about who maintains the rule after the current cohort.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__behavioral_competence_reading, departed_younger_generation, excluded,
    powerless, biographical, mobile, regional).

% Study the stone's rule as a case of risk communication and customary land-use governance. They interview households, read building records, and compare Aneyoshi with other coastal settlements; they neither bear the rule's costs nor administer it.
narrative_ontology:constraint_stakeholder(aneyoshi_land_use_prohibition__behavioral_competence_reading, disaster_anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps every household above the historical tsunami run-up line, so that no one must re-derive the risk from personal experience and no household defects to the more convenient lowland.
% TRANSFER_FUNCTION: Withholds the lowland from building and transmits the 1933 generation's wave knowledge to successors; no material rent is transferred between parties.
% ABSENT_VOICES: The departed younger generation and would-be newcomers have no seat in the village's land-use conversation; lowland commercial interests are absent; the tsunami itself cannot testify except through the stone and the 2011 run-up.
% DISAPPEARANCE_RATIONALE: If the line vanished overnight, lowland lots would become buildable under ordinary zoning and post-disaster housing pressure would use them; the settlement's arrangement above the line exists because the rule holds it.
% FOUNDING_PROBLEM: The 1933 Showa tsunami destroyed houses sited at the shore; survivors needed a durable siting rule that would bind descendants who had not experienced the wave.
% FOUNDING_PROBLEM_CORROBORATION: Independently surveyed 2011 run-up data show inundation stopping at the stone while neighboring lowland settlements were destroyed, corroborating from outside the community that the hazard the rule addresses is still live. The households attest their own enforcement; heritage officials attest only the commemorative frame.
narrative_ontology:disappearance_verdict(aneyoshi_land_use_prohibition__behavioral_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(aneyoshi_land_use_prohibition__behavioral_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(aneyoshi_land_use_prohibition__behavioral_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(aneyoshi_land_use_prohibition__behavioral_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(aneyoshi_land_use_prohibition__behavioral_competence_reading, 0.05, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(aneyoshi_land_use_prohibition__behavioral_competence_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, ExtMetricName, E),
    domain_priors:suppression_score(aneyoshi_land_use_prohibition__behavioral_competence_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(aneyoshi_land_use_prohibition__behavioral_competence_reading),
    narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(aneyoshi_land_use_prohibition__behavioral_competence_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(aneyoshi_land_use_prohibition__behavioral_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.05: the rule restricts lowland use but transfers nothing to any party. Suppression is 0.15: compliance is maintained by a tight community and by the visible 1933 destruction, not by coercion; the temporal series shows the informal enforcement capacity declining as the cohort with direct memory died and out-migration reduced the village (0.28 to 0.15), while compliance held. Theater is 0.08: the stone's ceremonies exist, but the line's function is real. Accessibility collapse is 0.82 because once the run-up history is understood, building below is nearly unthinkable; resistance is 0.15 because younger households leave rather than contest the line. All metrics are authored on one shared seven-point grid (0, 13, 26, 39, 52, 65, 78) so no metric is sampled at a time point another lacks.
 *
 * PERSPECTIVAL GAP:
 *   From the households' seat the line is a lived safety custom whose cost is the lost lowland; from the municipal planners' seat it is one local input among seawalls and relocation budgets; from the heritage seat it is an inscription to conserve; from the departed generation's seat it is an inherited obligation without daily relevance. The seats differ in exit options, not in extraction: none collects from the rule.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary or victim is declared because no party collects from the rule's operation; directionality is therefore that of a constraint whose costs and benefits fall on the same community roughly symmetrically. Households bear a siting cost and receive safety; planners can override the rule at negligible personal cost; the departed generation sits outside enforcement. If a seat were shown to capture rents (heritage tourism, land values), the beneficiary structure would change and the reading would move toward a mixed coordination-extraction form.
 *
 * MANDATROPHY ANALYSIS:
 *   The kernel contest is exactly a mandatrophy question: whether the prohibition's mandate outlived its function. This reading argues it did not - the 2011 run-up and the 78-year compliance record show a live function. The low theater ratio and the flat extraction series are what distinguish a live rule from an inertial one; a husk would show rising theater and declining compliance. The classification therefore prevents mislabeling a functioning customary rule as mere extraction or mere performance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_behavioral_force,
    'Is the stone''s line a live land-use rule or a commemorative husk, and which reading of kernel aneyoshi_land_use_prohibition is correct?',
    'Building-permit and household records below the line from 1933 to 2011, resident and heritage-official interviews, and comparison with the sibling constraint story aneyoshi_land_use_prohibition__commemorative_husk_reading.',
    'If the husk reading is correct, the constraint is an inertial performance with high theater rather than a live siting rule; if this reading is correct, the rule held with negligible extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_behavioral_force, empirical, 'Kernel-reading contest: live building rule vs commemorative husk.').

omega_variable(
    physical_constraint_vs_social_practice,
    'Does the prohibition persist because the tsunami hazard is physically real, because the community norm is strong, or because of institutional inertia?',
    'Compare coastal settlements with stones where buildings were sited below the line and their 2011 outcomes; measure compliance after the cohort with direct 1933 memory died.',
    'If the norm alone sustains it, the constraint is coordination; if inertia, it is performance; if the hazard is decisive, it is a natural constraint. The answer changes the claimed type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_constraint_vs_social_practice, empirical, 'Physical vs social vs inertial persistence of the building line.').

omega_variable(
    beneficiary_structure_absence,
    'Is the absence of a beneficiary structure because no party collects from the rule, or because the collective safety benefit is uncaptured rather than absent?',
    'Trace whether heritage tourism, land values, or municipal budgets capture gains from the stone; interview households about costs borne.',
    'If a seat captures rents, the constraint shifts from a zero-extraction form toward mixed coordination-extraction; if not, the zero-beneficiary reading stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_structure_absence, conceptual, 'Whether zero beneficiaries means no collector or uncaptured collective benefit.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the pressure enforcing the building line structural (land loss, community exclusion) or internalized (residents find building below unthinkable)?',
    'Interview residents about reasons for compliance and observe post-2011 relocation choices.',
    'If internalized, effective suppression persists as the village depopulates; if structural, it decays with the community.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs internalized suppression of lowland building.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(aneyoshi_land_use_prohibition__behavioral_competence_reading, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(aney_tr_t0, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 0, 0.04).
narrative_ontology:measurement(aney_tr_t13, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 13, 0.05).
narrative_ontology:measurement(aney_tr_t26, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 26, 0.05).
narrative_ontology:measurement(aney_tr_t39, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 39, 0.06).
narrative_ontology:measurement(aney_tr_t52, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 52, 0.07).
narrative_ontology:measurement(aney_tr_t65, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 65, 0.08).
narrative_ontology:measurement(aney_tr_t78, aneyoshi_land_use_prohibition__behavioral_competence_reading, theater_ratio, 78, 0.08).

% Extraction over time
narrative_ontology:measurement(aney_be_t0, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement(aney_be_t13, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 13, 0.07).
narrative_ontology:measurement(aney_be_t26, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 26, 0.06).
narrative_ontology:measurement(aney_be_t39, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 39, 0.05).
narrative_ontology:measurement(aney_be_t52, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 52, 0.05).
narrative_ontology:measurement(aney_be_t65, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 65, 0.05).
narrative_ontology:measurement(aney_be_t78, aneyoshi_land_use_prohibition__behavioral_competence_reading, base_extractiveness, 78, 0.05).

% Suppression requirement over time
narrative_ontology:measurement(aney_su_t0, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(aney_su_t13, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 13, 0.25).
narrative_ontology:measurement(aney_su_t26, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 26, 0.22).
narrative_ontology:measurement(aney_su_t39, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 39, 0.19).
narrative_ontology:measurement(aney_su_t52, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 52, 0.17).
narrative_ontology:measurement(aney_su_t65, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 65, 0.15).
narrative_ontology:measurement(aney_su_t78, aneyoshi_land_use_prohibition__behavioral_competence_reading, suppression_requirement, 78, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(aneyoshi_land_use_prohibition__behavioral_competence_reading, resource_allocation).
narrative_ontology:affects_constraint(aneyoshi_land_use_prohibition__behavioral_competence_reading, aneyoshi_land_use_prohibition__commemorative_husk_reading).

% DUAL FORMULATION NOTE:
% Kernel aneyoshi_land_use_prohibition decomposes into two readings: behavioral_competence (this story; a live building rule with negligible extraction across 1933-2011) and commemorative_husk (the sibling; a memorial whose prohibition lost behavioral force). They are separate constraints because the two readings assign different extractiveness and different drift to the same kernel; averaging them would hide the disagreement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
