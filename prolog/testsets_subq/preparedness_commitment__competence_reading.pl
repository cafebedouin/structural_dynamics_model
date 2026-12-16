% ============================================================================
% CONSTRAINT STORY: preparedness_commitment__competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_commitment__competence_reading, []).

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
 *   constraint_id: preparedness_commitment__competence_reading
 *   human_readable: Preparedness Commitment (Competence Reading): Live Exercised Knowledge Across Generations
 *   domain: institutional/disaster_preparedness/commitment_systems
 *
 * SUMMARY:
 *   This constraint is the competence reading of the preparedness_commitment
 *   kernel: the standing arrangement by which an institution (a hospital, a
 *   city, a utility, a civil-defense organization) maintains the operational
 *   capacity to respond to rare but severe events through exercised routines,
 *   and transmits that capacity across generational staff turnover. On this
 *   reading the drills are not memorials to past disasters or artifacts of a
 *   compliance culture; they are the live epistemic mechanism by which
 *   judgment is tested, corrected and handed on. The reading does not deny
 *   cost: the exercise apparatus moves uncompensated labor and public money,
 *   and it legitimizes the institutions that run it. It claims that the
 *   coordination return dominates, that theater is a minority of activity,
 *   and that the D5 break (capacity loss at turnover) is contained by
 *   effective training. Sibling readings of the same kernel would author
 *   different epsilon over the same referent: the husk reading would find the
 *   routines hollowed into performance with high epsilon and high theater;
 *   the hybrid reading would split the difference, treating memorial elements
 *   as stabilizers of commitment while competence elements maintain function.
 *   This story's epsilon (0.34) is the competence reading's own estimate of
 *   the standing arrangement, not an average over the family.
 *
 * KEY AGENTS:
 *   - institutional_continuity_office: agenda setter (institutional/constrained) - administers the exercise program and collects legitimacy and liability protection
 *   - frontline_responders: primary payer (organized/constrained) - staff the drills, bear the labor cost, and gain real judgment
 *   - general_public: beneficiary (powerless/trapped) - receives the safety good without a seat
 *   - unaffiliated_community_volunteers: payer (powerless/mobile) - give free labor with easy exit
 *   - under_resourced_communities: payer (powerless/trapped) - bear the residual risk the scenarios do not model
 *   - community_knowledge_holders: excluded (powerless/constrained) - hold lived disaster memory kept out of the design
 *   - exercise_and_credentialing_industry: beneficiary (powerful/arbitrage) - sells exercise and documentation capacity across many agencies
 *   - accreditation_authorities: agenda setter (institutional/analytical) - mandate and audit, reading paper more easily than competence
 *   - next_generation_staff: beneficiary (moderate/mobile) - absorb, or fail to absorb, transmitted tacit judgment
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_commitment__competence_reading, 0.34).
domain_priors:suppression_score(preparedness_commitment__competence_reading, 0.3).
domain_priors:theater_ratio(preparedness_commitment__competence_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_commitment__competence_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(preparedness_commitment__competence_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(preparedness_commitment__competence_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_commitment__competence_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(preparedness_commitment__competence_reading, resistance, 0.28).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_commitment__competence_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_commitment__competence_reading, "Preparedness Commitment (Competence Reading): Live Exercised Knowledge Across Generations").
narrative_ontology:topic_domain(preparedness_commitment__competence_reading, "institutional/disaster_preparedness/commitment_systems").

domain_priors:requires_active_enforcement(preparedness_commitment__competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_commitment__competence_reading, 'b1df1fff-0cd0-4677-b6df-a6516ca4a95b').
narrative_ontology:cs_kernel_codification('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', formalized).
narrative_ontology:cs_authority_grounding('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', practice).
narrative_ontology:cs_interpretation_layer_present('b1df1fff-0cd0-4677-b6df-a6516ca4a95b').
narrative_ontology:cs_reading_relation('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', preparedness_commitment__husk_reading, coexists_with).
narrative_ontology:cs_reading_relation('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', preparedness_commitment__hybrid_reading, influences).
narrative_ontology:cs_axiom('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', foundational, exercised_performance_is_the_measure_of_preparedness).
narrative_ontology:cs_axiom_status(exercised_performance_is_the_measure_of_preparedness, holdable).
narrative_ontology:cs_axiom_grounding('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', exercised_performance_is_the_measure_of_preparedness, empirically_contingent).
narrative_ontology:cs_axiom('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', secondary, tacit_judgment_transfers_through_live_exercise).
narrative_ontology:cs_axiom_status(tacit_judgment_transfers_through_live_exercise, holdable).
narrative_ontology:cs_axiom_grounding('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', tacit_judgment_transfers_through_live_exercise, empirically_contingent).
narrative_ontology:cs_reference_frame('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', live_exercise_practice_standard).
narrative_ontology:cs_drift_state('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', contemporary_turnover_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b1df1fff-0cd0-4677-b6df-a6516ca4a95b', '').
narrative_ontology:cs_kernel_id(preparedness_commitment__competence_reading, preparedness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, general_public).
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, institutional_continuity_office).
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, exercise_and_credentialing_industry).
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, next_generation_staff).
narrative_ontology:constraint_victim(preparedness_commitment__competence_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_commitment__competence_reading, unaffiliated_community_volunteers).
narrative_ontology:constraint_victim(preparedness_commitment__competence_reading, under_resourced_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, frontline_responders).
narrative_ontology:constraint_beneficiary(preparedness_commitment__competence_reading, unaffiliated_community_volunteers).
narrative_ontology:constraint_vindicates(preparedness_commitment__competence_reading, performance_based_readiness_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and administers the exercise program: schedules drills, contracts facilitators, compiles after-action reports, and answers to the accreditation relationship. Its budget and standing rise with a documented program, and it is exposed if an incident finds the institution unprepared. It cannot leave the mandate; it can only decide how much of the program is genuine exercise and how much is documentation.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, institutional_continuity_office, agenda_setter,
    institutional, generational, constrained, national).

% Nurses, firefighters, line crews and emergency managers who staff exercises on top of their shifts, often backfilled or unpaid. They gain real judgment from drills that test decisions, but bear the time, fatigue and stress cost; they can change employers but cannot leave the drill regime. Their unions negotiate over the burden, which is the main reason the burden is visible at all.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, frontline_responders, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_commitment__competence_reading, frontline_responders, beneficiary).

% Receives the safety benefit without participating or choosing the scenarios, and cannot exit being at risk. Has no direct seat in exercise design; its interests are represented imperfectly by regulators and by the responders who take the drills seriously.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, general_public, beneficiary,
    powerless, generational, trapped, national).

% Volunteer teams trained by the program who give free labor at drills and at real incidents. They gain skills but no compensation or portable credential; because they can quit easily, the program depends on their goodwill and tends to design tasks around retention rather than around hard training.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, unaffiliated_community_volunteers, payer,
    powerless, biographical, mobile, local).
narrative_ontology:stakeholder_secondary_role(preparedness_commitment__competence_reading, unaffiliated_community_volunteers, beneficiary).

% Bear the residual risk when response capacity is designed around institutional facilities. Their actual emergency networks and past-disaster memory are rarely incorporated into official scenarios, so exercises rehearse a response that will not fit their conditions, and they absorb the consequences.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, under_resourced_communities, payer,
    powerless, generational, trapped, local).

% Elders, faith leaders and informal network organizers who hold the lived memory of the last real disaster. They are not seated in exercise design or after-action review; if consulted they would correct the scenarios' assumptions about who evacuates, who shelters, and who trusts official instructions.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, community_knowledge_holders, excluded,
    powerless, generational, constrained, local).

% Designs, facilitates and evaluates exercises, and sells the documentation that accreditation reads. Revenue scales with exercise volume and documentation rigor rather than with readiness outcomes, and it can serve many agencies, so it is mobile across the demand. Its expertise is real and its incentive is toward more exercisable paper.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, exercise_and_credentialing_industry, beneficiary,
    powerful, biographical, arbitrage, national).

% Mandate and audit the exercise program through standards and site visits. They read documentation and observe drills they schedule; they cannot easily distinguish live competence from a well-documented routine, and their standards change slowly relative to operational conditions.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, accreditation_authorities, agenda_setter,
    institutional, generational, analytical, national).

% New hires who absorb tacit judgment through mentored drills and shadowing during incidents. Their competence depends on whether the current cohort transmits judgment or only procedures; they are mobile, so a degraded program both loses them sooner and hides the loss until an incident.
narrative_ontology:constraint_stakeholder(preparedness_commitment__competence_reading, next_generation_staff, beneficiary,
    moderate, biographical, mobile, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_commitment__competence_reading, exercise_and_credentialing_industry).
narrative_ontology:fixing_cost_class(preparedness_commitment__competence_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared operational vocabulary, role structure and practiced decision-making so that responders can act together under conditions where improvisation fails: incident command, triage, evacuation, mutual aid, and the tacit judgment of when to deviate from the plan.
% TRANSFER_FUNCTION: Moves time, attention and public money from responders, volunteers and institutional budgets into a maintained capacity pool (trained people, updated plans, tested communication paths), and moves legitimacy and liability protection to the institutions that run the exercises.
% ABSENT_VOICES: Community knowledge holders from under-resourced neighborhoods, residents of the facilities being drilled, and the disaster-affected public are not seated in exercise design or after-action review; they would argue that the scenarios encode institutional assumptions rather than lived risk.
% DISAPPEARANCE_RATIONALE: If the preparedness commitment vanished overnight, trained judgment and interagency relationships would decay within one generation: turnover would have nothing to absorb it, mutual aid habits would lapse, and the first large incident would meet improvised rather than exercised response. The public would not notice until an event, so the rearrangement is slow but real.
% FOUNDING_PROBLEM: Large-scale emergencies exceed any single organization's standing capacity: they require coordinated action by people who do not normally work together, under stress, with incomplete and changing information.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting institutions by post-incident investigations (the 9/11 Commission's findings on interagency communication; the Hurricane Katrina after-action reports) and by disaster researchers, who consistently find the founding problem live while finding specific exercise programs partially disconnected from it. The exercise industry's own attestation sits inside the beneficiary set and is discounted.
narrative_ontology:disappearance_verdict(preparedness_commitment__competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_commitment__competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_commitment__competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_commitment__competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_commitment__competence_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_commitment__competence_reading_tests).
:- end_tests(preparedness_commitment__competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.34 because the arrangement moves real resources out of the people who staff it (uncompensated exercise time, attention diverted from service) and out of public budgets, yet most of the moved value returns as shared operational capacity rather than being captured privately. Suppression is 0.30: participation is mandated by accreditation and professional norms, but the coercion is administrative rather than violent and the main pressure is career and reputational. Theater is 0.22 in this reading because most exercise activity tests decisions (scenario injection, communication failure, evacuation timing); a minority is compliance documentation, and that minority is what the temporal series shows growing. Accessibility collapse is 0.30: alternatives to the official exercise path (lived incident experience, informal apprenticeship, community self-organization) remain available, so the constraint does not foreclose them. Resistance is 0.28: staff object to the burden, communities object to exclusion, and the industry has no interest in reducing documentation. The measurement series run on one shared grid (0,5,10,15,20,25,30) so every metric is authored at every examined point; extractiveness drifts up as documentation and credentialing grow, and theater drifts up more slowly alongside it.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural here. The continuity office and the accreditors see a program whose value is demonstrated by records they can read. Frontline responders see the same program as work that is real when the scenario is hard and ceremonial when it is not; their judgment of a drill is formed under stress, not in a binder. The public sees only outcomes, and only after an event. The industry sees a market. One arrangement, five different objects of experience - and the engine computes these differences from power and exit, not from the narrative's assertion.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: general_public (receives safety, cannot exit risk), institutional_continuity_office (collects legitimacy and liability protection), exercise_and_credentialing_industry (collects revenue), next_generation_staff (receives transmitted competence). These sit toward the low-d end. Victims: frontline_responders (bear labor and fatigue under a mandate they cannot leave), unaffiliated_community_volunteers (bear labor with mobile exit), under_resourced_communities (bear residual risk, trapped). These sit toward the high-d end. Power and exit modulate within that: the volunteers' easy exit pulls them back toward the middle, while the trapped communities sit nearest the full-target end. The responders' union power does not convert into exit - they can negotiate the burden but cannot leave the regime.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (coordinated response to rare severe events) is still live, so this is not a mandatrophy case by the R5 mismatch test: founding_problem_status = live and disappearance_verdict = world_rearranges agree. The mandatrophy risk is partial and located in the documentation layer rather than the commitment: if the exercise program outlives its competence function, the same structure becomes a husk. The tangled_rope claim keeps both faces visible - calling it a rope would hide the labor and liability transfer; calling it a snare would hide that drills demonstrably change decisions. The claim/metric gap is deliberate: the claim is tangled_rope while epsilon = 0.34 and theater = 0.22 are this reading's descriptive estimates, and the engine may compute a different seat type.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_competence_vs_husk,
    'Does the exercise activity of the preparedness commitment transfer decision-making capacity, or does it only document the appearance of it? This constraint is one reading of kernel preparedness_commitment (the competence reading); the husk reading would classify the same standing arrangement as substantially extractive.',
    'Blind comparison of decisions made in exercises against decisions made in actual incidents by the same personnel; longitudinal tracking of capacity before and after turnover waves; comparison of programs matched on documentation volume but differing in exercise realism.',
    'If the husk reading is correct, the same arrangement is a high-theater, high-extraction constraint with a coordination story as cover rather than a mostly-coordinating one. The disagreement is located specifically at whether exercise activity changes what people do under stress or only what institutions can prove they did.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_competence_vs_husk, empirical, 'Kernel-reading ambiguity: is exercised preparedness live competence or memorial husk?').

omega_variable(
    memorial_elements_stabilize_or_decorate,
    'Do the memorial and ceremonial elements of preparedness (anniversaries, public ceremonies, static displays) stabilize commitment across generations, as the hybrid reading claims, or are they decoration that the competence reading can discount?',
    'Natural experiments in which ceremonial elements are removed or retained while exercise programs are held constant, measuring budget, volunteer retention and political attention.',
    'If ceremony carries the commitment load, the hybrid reading gains and this reading''s attribution of maintenance to live exercise is partial. If it does not, the competence reading stands without a layering qualification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(memorial_elements_stabilize_or_decorate, conceptual, 'Committer structure: hybrid reading''s layering claim versus competence reading''s exercise attribution.').

omega_variable(
    tacit_transfer_measurability,
    'Can the absorption of generational turnover be measured before the next real incident, or is tacit judgment invisible until its absence is demonstrated under stress?',
    'Prospective cohort comparison of staff entering before and after turnover waves on simulated incident decisions scored blind to seniority and training mode.',
    'If transfer is unmeasurable ex ante, the D5 break can only be detected after failure, which pushes the classification''s time horizon from biographical to generational and makes the husk reading''s error mode undetectable in the interval where it operates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tacit_transfer_measurability, empirical, 'Whether cross-generational competence transfer is observable before failure.').

omega_variable(
    drill_labor_extraction_boundary,
    'Is the uncompensated time responders spend in exercises extraction through the coordination structure, or is it a professional duty the participants themselves would not trade away?',
    'Wage-and-time records for drill participation across employment types, combined with surveys of responders on whether drills are burden or benefit, and comparison against paid training regimes.',
    'If drill labor is experienced as extraction by the payers, extractiveness should be read at the higher end and the tangled_rope character dominates; if participants are net beneficiaries of the exercise, the rope character dominates. The classification boundary between rope and tangled_rope sits here.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(drill_labor_extraction_boundary, preference, 'Whether drill labor is extraction or professional duty.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_commitment__competence_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(preparedness_competence_tr_t0, preparedness_commitment__competence_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(preparedness_competence_tr_t5, preparedness_commitment__competence_reading, theater_ratio, 5, 0.14).
narrative_ontology:measurement(preparedness_competence_tr_t10, preparedness_commitment__competence_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement(preparedness_competence_tr_t15, preparedness_commitment__competence_reading, theater_ratio, 15, 0.17).
narrative_ontology:measurement(preparedness_competence_tr_t20, preparedness_commitment__competence_reading, theater_ratio, 20, 0.19).
narrative_ontology:measurement(preparedness_competence_tr_t25, preparedness_commitment__competence_reading, theater_ratio, 25, 0.2).
narrative_ontology:measurement(preparedness_competence_tr_t30, preparedness_commitment__competence_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(preparedness_competence_be_t0, preparedness_commitment__competence_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(preparedness_competence_be_t5, preparedness_commitment__competence_reading, base_extractiveness, 5, 0.27).
narrative_ontology:measurement(preparedness_competence_be_t10, preparedness_commitment__competence_reading, base_extractiveness, 10, 0.29).
narrative_ontology:measurement(preparedness_competence_be_t15, preparedness_commitment__competence_reading, base_extractiveness, 15, 0.3).
narrative_ontology:measurement(preparedness_competence_be_t20, preparedness_commitment__competence_reading, base_extractiveness, 20, 0.31).
narrative_ontology:measurement(preparedness_competence_be_t25, preparedness_commitment__competence_reading, base_extractiveness, 25, 0.33).
narrative_ontology:measurement(preparedness_competence_be_t30, preparedness_commitment__competence_reading, base_extractiveness, 30, 0.34).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(preparedness_commitment__competence_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_commitment__competence_reading, identity_coordination).
narrative_ontology:affects_constraint(preparedness_commitment__competence_reading, preparedness_commitment__husk_reading).
narrative_ontology:affects_constraint(preparedness_commitment__competence_reading, preparedness_commitment__hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the preparedness_commitment kernel is decomposed into three readings (competence, husk, hybrid). Each reading is a separate epsilon-invariant constraint over the same standing arrangement; they are linked rather than averaged. The competence reading finds the coordination return dominant and authors the lowest epsilon of the family; the husk reading is expected to author high extraction and high theater; the hybrid reading sits between and attributes part of the maintenance to memorial stabilization. Cross-reading comparison is valid precisely because each file keeps one stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
