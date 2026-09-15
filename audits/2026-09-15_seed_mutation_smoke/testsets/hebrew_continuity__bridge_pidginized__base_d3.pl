% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-22
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__base_d3, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: hebrew_continuity__bridge_pidginized__base_d3
 *   human_readable: Hebrew as a Contact Language for Diaspora Interaction
 *   domain: sociolinguistics/commitment_system
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   serving practical communication and symbolic identity purposes without
 *   requiring native fluency. This reading views Hebrew's continuity as
 *   grounded in instrumental utility rather than liturgical preservation or
 *   generative native use, a perspective dismissed by both
 *   liturgical_preservation and native_generative readings as 'not really
 *   Hebrew.' The constraint exhibits low extraction and suppression,
 *   reflecting its voluntary, coordinative nature in diaspora spaces.
 *
 * KEY AGENTS:
 *   - diaspora_jewish_communities: Primary beneficiary (organized/mobile) — gains communicative access and symbolic identity
 *   - secular_jewish_institutions: Primary beneficiary (institutional/mobile) — gains symbolic capital and outreach utility
 *   - israeli_diaspora_outreach_orgs: Primary beneficiary (institutional/mobile) — gains engagement justification from instrumental framing
 *   - native_hebrew_speakers: Excluded agent (powerful/identity_locked) — views contact usage as inauthentic, limiting participation
 *   - language_purists: Excluded agent (moderate/identity_locked) — regards pidginized forms as compromises to linguistic integrity
 *   - linguistic_anthropologists: Analytical observer — studies adaptation without prescribing norms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__base_d3, 0.18).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__base_d3, 0.12).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__base_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d3, extractiveness, 0.18).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d3, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d3, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__base_d3, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__base_d3, "Hebrew as a Contact Language for Diaspora Interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__base_d3, "sociolinguistics/commitment_system").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__base_d3, 'f55a6da9-90dc-4fbc-a091-fe0de6d50835').
narrative_ontology:cs_kernel_codification('f55a6da9-90dc-4fbc-a091-fe0de6d50835', formalized).
narrative_ontology:cs_authority_grounding('f55a6da9-90dc-4fbc-a091-fe0de6d50835', extraction).
narrative_ontology:cs_interpretation_layer_present('f55a6da9-90dc-4fbc-a091-fe0de6d50835').
narrative_ontology:cs_reading_relation('f55a6da9-90dc-4fbc-a091-fe0de6d50835', hebrew_continuity__liturgical_preservation__base_d3, coexists_with).
narrative_ontology:cs_reading_relation('f55a6da9-90dc-4fbc-a091-fe0de6d50835', hebrew_continuity__native_generative__base_d3, coexists_with).
narrative_ontology:cs_axiom('f55a6da9-90dc-4fbc-a091-fe0de6d50835', foundational, instrumental_utility_as_legitimate_basis).
narrative_ontology:cs_axiom_status(instrumental_utility_as_legitimate_basis, holdable).
narrative_ontology:cs_axiom_grounding('f55a6da9-90dc-4fbc-a091-fe0de6d50835', instrumental_utility_as_legitimate_basis, instrumental).
narrative_ontology:cs_axiom('f55a6da9-90dc-4fbc-a091-fe0de6d50835', secondary, contact_forms_preserve_symbolic_function).
narrative_ontology:cs_axiom_status(contact_forms_preserve_symbolic_function, holdable).
narrative_ontology:cs_axiom_grounding('f55a6da9-90dc-4fbc-a091-fe0de6d50835', contact_forms_preserve_symbolic_function, empirically_contingent).
narrative_ontology:cs_created_at('f55a6da9-90dc-4fbc-a091-fe0de6d50835', '2026-07-22T14:30:00Z').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__base_d3, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d3, diaspora_jewish_communities).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d3, secular_jewish_institutions).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d3, israeli_diaspora_outreach_orgs).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d3, instrumental_language_utility_thesis).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d3, diaspora_cohesion_via_shared_lexicon).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d3, adaptive_linguistic_pragmatism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew for cross-diaspora communication, symbolic identity marking, and limited liturgical participation; gain communicative access without requiring native fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Employ Hebrew in educational materials, cultural programming, and diplomatic outreach as a shared reference point; benefit from symbolic capital without demanding generative fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, secular_jewish_institutions, beneficiary,
    institutional, generational, mobile, global).

% Promote Hebrew as a bridge language for Israel-diaspora engagement; gain engagement metrics and funding justification from its instrumental utility.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, israeli_diaspora_outreach_orgs, beneficiary,
    institutional, generational, mobile, global).

% View Hebrew as a generative mother tongue; often dismiss contact-language usage as inauthentic or degraded, limiting their participation in diaspora Hebrew spaces.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, native_hebrew_speakers, excluded,
    powerful, biographical, identity_locked, national).

% Advocate for Hebrew as a fully revived native language; regard pidginized or contact forms as compromises that undermine linguistic integrity.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, language_purists, excluded,
    moderate, biographical, identity_locked, global).

% Study Hebrew as a contact language, documenting its pragmatic adaptation in diaspora interaction without prescribing normative standards.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d3, linguistic_anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables practical communication and symbolic cohesion across geographically dispersed Jewish communities lacking a shared vernacular.
% TRANSFER_FUNCTION: Moves symbolic status, cultural access, and communicative utility from Hebrew's institutional promoters to diaspora users seeking connection without native fluency demands.
% ABSENT_VOICES: Native Hebrew speakers and linguistic purists would object to the characterization of diaspora Hebrew as a legitimate contact form, arguing it undermines language revival goals; they are largely absent from diaspora Hebrew-speaking spaces.
% DISAPPEARANCE_RATIONALE: If Hebrew ceased to function as a contact language overnight, diaspora interaction would revert to local languages or English for practical communication, but symbolic and institutional uses of Hebrew would persist in preserved forms; no structural rearrangement would occur.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared linguistic reference point for communication and identity maintenance after centuries of geographic dispersion and language shift.
% FOUNDING_PROBLEM_CORROBORATION: Historical linguists and sociologists of Jewish communities attest that the founding problem of diaspora communication remains live, citing ongoing language shift and intermarriage trends; no diaspora Jewish leadership claims the problem is solved.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__base_d3, world_unchanged).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__base_d3, 0.18, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__base_d3_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extremely low extraction (0.18) and suppression (0.12) reflect the voluntary, coordinative nature of Hebrew as a diaspora contact language; theater ratio (0.25) indicates some performative aspect in institutional promotion but core function remains genuine coordination. Accessibility collapse (0.65) shows alternatives like English or local languages are partially displaced for symbolic purposes, while resistance (0.30) indicates mild pushback from purists but no organized opposition. Measurements show gradual increase over time as diaspora engagement grows, but no acceleration suggesting extraction layering.
 *
 * PERSPECTIVAL GAP:
 *   Beneficiary agents experience the arrangement as genuine coordination enabling connection; excluded agents experience it as a deviation from linguistic ideals. The engine computes this divergence from structural data: beneficiaries gain utility (low d), excluded agents uphold identity commitments (identity_locked exit) without bearing costs, creating a perceptibility gap where the same constraint reads as coordinative to some and inauthentic to others.
 *
 * DIRECTIONALITY LOGIC:
 *   All beneficiary agents (diaspora communities, secular institutions, Israeli outreach orgs) are structural beneficiaries — they gain utility without bearing costs, placing them near the beneficiary end of directionality (d ≈ 0.1–0.2). Excluded agents (native speakers, purists) bear no direct costs but identity-locked exit options reflect their ideological commitment to native norms; they are not victims as they do not pay extraction, but their exclusion stems from identity commitments rather than coercion. The engine computes low directionality for beneficiaries and moderate for excluded agents based on beneficiary declarations and exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as extraction because its low extractiveness and suppression reflect voluntary participation and lack of coercive enforcement; there is no identifiable victim set bearing costs, and gains are diffuse across participants rather than captured by a single seat. Mandatrophy analysis confirms the function persists due to ongoing diaspora communication needs, not institutional inertia or theatrical maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_vs_native_tension,
    'To what extent does the use of Hebrew as a contact language for diaspora interaction undermine or complement goals of Hebrew language revival as a native tongue?',
    'Longitudinal sociolinguistic studies tracking language attitudes and usage patterns across diaspora generations, comparing contact-language users with native-speaker households.',
    'If contact usage supports broader engagement without inhibiting native transmission, it complements revival goals; if it correlates with reduced generative fluency in younger diaspora, it may pose a tension requiring pedagogical intervention.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_vs_native_tension, empirical, 'Whether diaspora contact usage aids or hinders native Hebrew revival objectives').

omega_variable(
    instrumental_utility_decline_threshold,
    'At what point does declining instrumental utility of Hebrew as a contact language trigger a shift to alternative lingua francas (e.g., English) for diaspora interaction?',
    'Comparative analysis of Hebrew usage in diaspora institutions against proficiency surveys and language-shift modeling, identifying critical utility thresholds.',
    'If instrumental utility remains above threshold, Hebrew persists as a contact language; if it falls below, diaspora interaction shifts to English or local languages, altering the constraint''s structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(instrumental_utility_decline_threshold, empirical, 'Critical utility threshold for Hebrew''s persistence as a diaspora contact language').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__base_d3, 1948, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t1948, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 1948, 0.08).
narrative_ontology:measurement(hebr_tr_t1987, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 1987, 0.12).
narrative_ontology:measurement(hebr_tr_t2000, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 2000, 0.15).
narrative_ontology:measurement(hebr_tr_t2013, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 2013, 0.19).
narrative_ontology:measurement(hebr_tr_t2020, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 2020, 0.22).
narrative_ontology:measurement(hebr_tr_t2026, hebrew_continuity__bridge_pidginized__base_d3, theater_ratio, 2026, 0.25).

% Extraction over time
narrative_ontology:measurement(hebr_be_t1948, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 1948, 0.05).
narrative_ontology:measurement(hebr_be_t1987, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 1987, 0.1).
narrative_ontology:measurement(hebr_be_t2000, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 2000, 0.12).
narrative_ontology:measurement(hebr_be_t2013, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 2013, 0.15).
narrative_ontology:measurement(hebr_be_t2020, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 2020, 0.17).
narrative_ontology:measurement(hebr_be_t2026, hebrew_continuity__bridge_pidginized__base_d3, base_extractiveness, 2026, 0.18).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t1948, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 1948, 0.02).
narrative_ontology:measurement(hebr_su_t1987, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 1987, 0.04).
narrative_ontology:measurement(hebr_su_t2000, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 2000, 0.06).
narrative_ontology:measurement(hebr_su_t2013, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 2013, 0.08).
narrative_ontology:measurement(hebr_su_t2020, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 2020, 0.1).
narrative_ontology:measurement(hebr_su_t2026, hebrew_continuity__bridge_pidginized__base_d3, suppression_requirement, 2026, 0.12).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
