% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__msun_d1, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: hebrew_continuity__bridge_pidginized__msun_d1
 *   human_readable: Hebrew as a Contact Language for Jewish Diaspora Interaction
 *   domain: sociolinguistics/commitment_system
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   occupying a middle ground between liturgical preservation and native
 *   generative use. It is neither purely sacred nor fully vernacular, but a
 *   pragmatic instrument for transnational Jewish life. The arrangement
 *   carries an explicit sunset clause expiring on 31 December 2031 unless
 *   renewed.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__msun_d1, 0.32).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__msun_d1, 0.18).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__msun_d1, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d1, extractiveness, 0.32).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d1, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d1, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__msun_d1, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__msun_d1, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__msun_d1, "Hebrew as a Contact Language for Jewish Diaspora Interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__msun_d1, "sociolinguistics/commitment_system").

narrative_ontology:has_sunset_clause(hebrew_continuity__bridge_pidginized__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__msun_d1, '791d0880-e155-4cd1-abdd-815db081d889').
narrative_ontology:cs_kernel_codification('791d0880-e155-4cd1-abdd-815db081d889', fixed_text).
narrative_ontology:cs_authority_grounding('791d0880-e155-4cd1-abdd-815db081d889', lineage).
narrative_ontology:cs_interpretation_layer_present('791d0880-e155-4cd1-abdd-815db081d889').
narrative_ontology:cs_reading_relation('791d0880-e155-4cd1-abdd-815db081d889', hebrew_continuity__liturgical_preservation__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('791d0880-e155-4cd1-abdd-815db081d889', hebrew_continuity__native_generative__msun_d1, coexists_with).
narrative_ontology:cs_axiom('791d0880-e155-4cd1-abdd-815db081d889', foundational, instrumental_utility_preserves_linguistic_continuity).
narrative_ontology:cs_axiom_status(instrumental_utility_preserves_linguistic_continuity, holdable).
narrative_ontology:cs_axiom_grounding('791d0880-e155-4cd1-abdd-815db081d889', instrumental_utility_preserves_linguistic_continuity, empirically_contingent).
narrative_ontology:cs_reference_frame('791d0880-e155-4cd1-abdd-815db081d889', liturgical_hebrew_as_sacred_middle_language).
narrative_ontology:cs_drift_state('791d0880-e155-4cd1-abdd-815db081d889', contemporary_diaspora_contact_language_norm, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('791d0880-e155-4cd1-abdd-815db081d889', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__msun_d1, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__msun_d1, diaspora_jewish_communities).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d1, instrumental_language_utility_thesis).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__msun_d1, contact_language_adaptation_model).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew for cross-border communication, ritual contexts, and identity signaling without requiring native fluency; benefit from a shared linguistic resource that lowers coordination costs for transnational Jewish life.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d1, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Maintain and propagate Modern Hebrew standards through education, media, and official channels; benefit from the prestige and utility of Hebrew as a national language while accommodating diaspora usage patterns.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d1, israeli_hebrew_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Prioritize preserving Biblical and Mishnaic Hebrew forms for religious use; view the contact language hybrid as a dilution of sacred linguistic integrity.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d1, liturgical_hebrew_practitioners, excluded,
    organized, biographical, constrained, global).

% Use Hebrew as a first language in Israel; observe diaspora usage with interest but do not participate directly in transnational contact language practices.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__msun_d1, native_hebrew_speakers, observer,
    powerful, biographical, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared linguistic medium for Jewish communities across national boundaries to communicate, coordinate, and maintain transnational ties without requiring native proficiency in all participants.
% TRANSFER_FUNCTION: Moves communicative effort, identity signaling, and cultural capital from local vernaculars toward a shared high-register written form and a simplified spoken contact variety, enabling interaction across divergent Hebrew proficiencies.
% ABSENT_VOICES: Advocates for exclusive liturgical Hebrew use and proponents of mandatory native fluency would object if present; they are excluded from the contact language framework by design.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, diaspora Jewish communities would revert to local vernaculars or lingua francas for transnational coordination, increasing friction in international Jewish organizations, reducing cross-border cultural exchange, and weakening the sense of a shared linguistic heritage.
% FOUNDING_PROBLEM: Jewish diaspora communities lacked a shared spoken language for daily interaction, relying on local vernaculars that created barriers to transnational coordination and weakened pan-Jewish cultural cohesion.
% FOUNDING_PROBLEM_CORROBORATION: Historical linguists and sociologists of Jewish life outside the benefiting communities attest that the founding problem was real and persists in attenuated form; Israeli language policy documents from the 1940s-1960s explicitly frame Hebrew revival as solving the diaspora communication problem.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__msun_d1, 0.32, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__msun_d1_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extremely low extractiveness (0.32) reflects that no party extracts rents from the arrangement; coordination benefits are diffuse and mutual. Low suppression (0.18) indicates minimal coercion — participation is voluntary and alternatives persist. High accessibility collapse (0.78) shows that once understood, the contact language largely supplants ad hoc alternatives for diaspora communication. Low resistance (0.22) arises because the constraint imposes no significant burden and offers clear utility. Theater ratio (0.41) reflects growing performative elements in ceremonial usage, but core coordination function remains intact.
 *
 * PERSPECTIVAL GAP:
 *   Beneficiaries experience the constraint as a liberating coordination tool; agenda_setters see it as a language maintenance project; excluded liturgical practitioners view it as a threat to purity; observers note its sociolinguistic interest without direct stake. These divergent experiences arise from structural roles, not observable differences in the constraint itself.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora Jewish communities are beneficiaries (low d) — they gain coordination utility without bearing significant costs. Israeli Hebrew institutions are agenda_setters — they administer the standard but do not collect rents. Liturgical practitioners are excluded — they oppose the hybrid but are not subject to it. Native speakers are observers — they see the structure but do not participate in the contact language dynamics. Directionality flows from beneficiary to agenda_setter to excluded/observer seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrophic — its coordination function remains genuinely useful for transnational Jewish interaction, and its sunset clause ensures it will not persist inertly beyond its useful life. Theatrical elements are growing but do not yet override the core function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_language_stability_threshold,
    'What is the minimum threshold of native Hebrew speaker interaction required to prevent the contact language from decreolizing or diverging into unintelligible varieties?',
    'Longitudinal comparative study of diaspora Hebrew usage patterns across communities with varying degrees of exposure to Israeli Hebrew norms.',
    'If the threshold is not met, the bridge_pidginized reading may fragment into mutually unintelligible contact variants, undermining its coordination function and potentially favoring the liturgical_preservation reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_language_stability_threshold, empirical, 'Stability condition for the contact language as a coordination medium').

omega_variable(
    sunset_clause_credibility,
    'Will the explicit expiry date of 31 December 2031 be honored in practice, or will institutional inertia lead to quiet renewal despite the absence of affirmative action?',
    'Monitoring of Israeli language policy discourse and diaspora organizational behavior as the expiry date approaches; tracking of any de facto continuation beyond 2031 without formal renewal.',
    'If the sunset clause is not honored, the constraint risks becoming a piton — maintained performatively despite lost coordination utility — favoring interpretations that see Hebrew continuity as inert rather than instrumental.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_credibility, conceptual, 'Credibility of the mandated termination mechanism').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__msun_d1, 1948, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t1948, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 1948, 0.05).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t1970, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 1970, 0.12).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t1990, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 1990, 0.22).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t2010, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 2010, 0.31).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t2020, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 2020, 0.36).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_tr_t2031, hebrew_continuity__bridge_pidginized__msun_d1, theater_ratio, 2031, 0.41).

% Extraction over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t1948, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 1948, 0.1).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t1970, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 1970, 0.18).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t1990, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 1990, 0.25).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t2010, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 2010, 0.28).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t2020, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 2020, 0.3).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__msun_d1_be_t2031, hebrew_continuity__bridge_pidginized__msun_d1, base_extractiveness, 2031, 0.32).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__msun_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
