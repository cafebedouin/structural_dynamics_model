% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__mvic_d3, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: hebrew_continuity__bridge_pidginized__mvic_d3
 *   human_readable: Hebrew as a contact language for Jewish diaspora interaction
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   enabling basic communication in market and ritual contexts without being
 *   a mother tongue for most users. This reading views the arrangement as
 *   instrumental and coordinative, sustained by practical utility rather than
 *   ideological commitment to nativeness or liturgical purity. The Ossary
 *   Ferrymen's Guild bears the cost of maintaining pidgin proficiency to
 *   facilitate exchanges, receiving neither symbolic nor material benefit.
 *
 * KEY AGENTS:
 *   - diaspora_jewish_communities: Primary beneficiary (organized/mobile) — gains symbolic coordination without fluency burden
 *   - liturgical_institutions: Primary beneficiary (institutional/constrained) — gains authority as custodians of sacred text
 *   - ossary_ferrymen_s_guild: Cost-bearer (powerless/identity_locked) — bears cognitive labor of pidgin maintenance without exit or gain
 *   - language_activists: Excluded actor (moderate/mobile) — advocates for generative use but lacks diaspora influence
 *   - linguistic_anthropologists: Analytical observer — documents functional distribution and contact dynamics
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mvic_d3, 0.42).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__mvic_d3, 0.58).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__mvic_d3, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d3, extractiveness, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d3, accessibility_collapse, 0.63).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d3, resistance, 0.47).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__mvic_d3, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__mvic_d3, "Hebrew as a contact language for Jewish diaspora interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__mvic_d3, "sociolinguistics/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__mvic_d3, 'd9c93906-85d9-4df5-8daa-d622c6fef4e0').
narrative_ontology:cs_kernel_codification('d9c93906-85d9-4df5-8daa-d622c6fef4e0', fixed_text).
narrative_ontology:cs_authority_grounding('d9c93906-85d9-4df5-8daa-d622c6fef4e0', lineage).
narrative_ontology:cs_interpretation_layer_present('d9c93906-85d9-4df5-8daa-d622c6fef4e0').
narrative_ontology:cs_reading_relation('d9c93906-85d9-4df5-8daa-d622c6fef4e0', hebrew_continuity__liturgical_preservation__mvic_d3, coexists_with).
narrative_ontology:cs_reading_relation('d9c93906-85d9-4df5-8daa-d622c6fef4e0', hebrew_continuity__native_generative__mvic_d3, coexists_with).
narrative_ontology:cs_axiom('d9c93906-85d9-4df5-8daa-d622c6fef4e0', foundational, instrumental_utility_legitimizes_contact_use).
narrative_ontology:cs_axiom_status(instrumental_utility_legitimizes_contact_use, holdable).
narrative_ontology:cs_axiom_grounding('d9c93906-85d9-4df5-8daa-d622c6fef4e0', instrumental_utility_legitimizes_contact_use, instrumental).
narrative_ontology:cs_axiom('d9c93906-85d9-4df5-8daa-d622c6fef4e0', secondary, diachronic_variation_is_acceptable).
narrative_ontology:cs_axiom_status(diachronic_variation_is_acceptable, holdable).
narrative_ontology:cs_axiom_grounding('d9c93906-85d9-4df5-8daa-d622c6fef4e0', diachronic_variation_is_acceptable, conventional).
narrative_ontology:cs_reference_frame('d9c93906-85d9-4df5-8daa-d622c6fef4e0', diachronic_stability_framework).
narrative_ontology:cs_drift_state('d9c93906-85d9-4df5-8daa-d622c6fef4e0', contemporary_diaspora, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('d9c93906-85d9-4df5-8daa-d622c6fef4e0', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__mvic_d3, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d3, diaspora_jewish_communities).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d3, liturgical_institutions).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mvic_d3, ossary_ferrymen_s_guild).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mvic_d3, instrumental_language_utility).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mvic_d3, diaspora_cohesion_through_contact).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew for rituals, correspondence, and limited market exchange; benefit from shared symbolic reference without needing fluency for daily life.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d3, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Preserve and transmit Hebrew liturgy; collect prestige and authority from being custodians of the sacred tongue.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d3, liturgical_institutions, beneficiary,
    institutional, generational, constrained, global).

% Facilitate Hebrew-language transactions in market settings; bear the cognitive labor of maintaining pidgin proficiency without symbolic or material gain.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d3, ossary_ferrymen_s_guild, payer,
    powerless, biographical, identity_locked, local).

% Advocate for Hebrew as a living native language; would push for generative use and intergenerational transmission but lack institutional backing.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d3, language_activists, excluded,
    moderate, biographical, mobile, national).

% Study Hebrew as a contact language; document its pidginized forms and functional distribution across diaspora communities.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d3, linguistic_anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables basic communication and ritual participation across geographically dispersed Jewish communities lacking a shared vernacular.
% TRANSFER_FUNCTION: Moves symbolic prestige and limited transactional utility from liturgical institutions and diaspora communities to the Ossary Ferrymen's Guild via the expectation of Hebrew-use in market exchanges.
% ABSENT_VOICES: Native Hebrew speakers raised in Israel would object to the characterization of Hebrew as a pidginized contact language; they are absent from diaspora market settings where this constraint operates.
% DISAPPEARANCE_RATIONALE: If Hebrew ceased to function as a contact language, diaspora communities would fragment along linguistic lines, liturgical institutions would lose their mediating role, and the Ossary Ferrymen's Guild would see reduced demand for their services as market transactions defaulted to local vernaculars.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared linguistic reference for ritual, correspondence, and trade despite vernacular dispersion.
% FOUNDING_PROBLEM_CORROBORATION: Historical records from the Cairo Geniza and medieval trade attest to Hebrew's use as a lingua franca among Jewish merchants; contemporary linguistic anthropologists outside the benefiting parties confirm its ongoing role in diaspora interaction.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__mvic_d3, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__mvic_d3_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42) because the constraint moves limited prestige and transactional utility to the Ossary Ferrymen's Guild, who bear cognitive costs without gain. Suppression is higher (0.58) due to the social expectation of Hebrew-use in exchanges, which creates mild coercion against vernacular alternatives. Theater ratio is low (0.22) as the coordination function — enabling diaspora interaction — remains substantively present. Metrics are stable over the interval, reflecting the constraint's equilibrium as a contact language.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiaries' perspective, the arrangement is genuine coordination enabling diaspora cohesion. From the Ossary Ferrymen's Guild's perspective, it is an asymmetric extraction where they pay the coordination cost through identity-locked labor. The engine computes this divergence from the structural data — the claim of rope reflects the coordination function, while metrics capture the extraction burden on the guild.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities and liturgical institutions are beneficiaries (low d): they gain coordination and prestige without bearing the cognitive load of pidgin maintenance. The Ossary Ferrymen's Guild is the target (high d): they bear the cost of maintaining proficiency for market exchanges and receive no benefit. Identity-locked exit reflects the guild's fusion of professional identity with the role of Hebrew-facilitator, making exit unthinkable despite lack of gain.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy because its coordination function — enabling basic diaspora interaction — remains substantively valuable. The Ossary Ferrymen's Guild bears costs, but the arrangement persists due to real utility, not inertia. There is no concentrated beneficiary capturing gains; prestige flows diffusely to communities and institutions, preventing snare-like dynamics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_language_vs_liturgical_artifact,
    'Is Hebrew''s diaspora use a stable contact language or a diminishing liturgical artifact sustained by communal habit?',
    'Longitudinal study of Hebrew proficiency and usage patterns in diaspora market settings across generations.',
    'If a stable contact language, the constraint sustains rope-like coordination; if a diminishing artifact, extraction rises as use becomes increasingly performative and costly for users like the Ossary Ferrymen''s Guild.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_language_vs_liturgical_artifact, empirical, 'Whether the contact language is functionally stable or ritually residual').

omega_variable(
    identity_locked_cost_bearing,
    'Does the Ossary Ferrymen''s Guild''s identity lock stem from professional role fusion or communal expectation of Hebrew-use?',
    'Interviews with guild members assessing whether exit would feel like professional betrayal or communal disapproval.',
    'If professional fusion, the identity lock is internalized and exit remains blocked even if communal expectations shift; if communal expectation, shifts in diaspora language norms could reduce the lock.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_cost_bearing, conceptual, 'Source of identity lock for the cost-bearing stakeholder').

omega_variable(
    kernel_reading_disambiguation,
    'Does the bridge_pidginized reading represent a structurally distinct constraint from liturgical_preservation and native_generative, or are they observables of the same arrangement?',
    'Comparative analysis of beneficiary/victim structures and directionality across the three readings.',
    'If structurally distinct, each reading warrants its own constraint story with independent ε; if observables of one arrangement, the kernel framework risks conflating distinct structural claims.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_disambiguation, conceptual, 'Whether the kernel decomposition yields ε-invariant constraints').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__mvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 10, 0.21).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 20, 0.22).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 30, 0.22).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 40, 0.22).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__mvic_d3, theater_ratio, 50, 0.22).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 30, 0.41).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 40, 0.42).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__mvic_d3, base_extractiveness, 50, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(hebr_su_t10, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 10, 0.57).
narrative_ontology:measurement(hebr_su_t20, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(hebr_su_t30, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(hebr_su_t40, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(hebr_su_t50, hebrew_continuity__bridge_pidginized__mvic_d3, suppression_requirement, 50, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
