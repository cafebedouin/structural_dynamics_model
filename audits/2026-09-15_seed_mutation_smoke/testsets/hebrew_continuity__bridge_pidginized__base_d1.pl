% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__base_d1, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized__base_d1
 *   human_readable: Hebrew as a Bridge Pidgin for Diaspora Interaction
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functioned as a contact language across the Jewish diaspora,
 *   enabling basic interaction for trade, ritual, and scholarship without
 *   serving as a mother tongue or exclusive liturgical language. This reading
 *   views the contact variety as a structurally genuine coordination tool
 *   that emerged from instrumental utility, not as a degraded or extractive
 *   constraint. Both the liturgical preservation and native generative
 *   readings dismiss this contact variety as 'not really Hebrew,' but this
 *   reading treats it as a legitimate adaptation to diaspora conditions.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__base_d1, 0.15).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__base_d1, 0.1).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__base_d1, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d1, extractiveness, 0.15).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d1, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__base_d1, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__base_d1, "Hebrew as a Bridge Pidgin for Diaspora Interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__base_d1, "sociolinguistics/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__base_d1, 'a1105215-00d1-4da5-a59b-96a5c3e37029').
narrative_ontology:cs_kernel_codification('a1105215-00d1-4da5-a59b-96a5c3e37029', distributed).
narrative_ontology:cs_authority_grounding('a1105215-00d1-4da5-a59b-96a5c3e37029', practice).
narrative_ontology:cs_reading_relation('a1105215-00d1-4da5-a59b-96a5c3e37029', hebrew_continuity__liturgical_preservation__base_d1, coexists_with).
narrative_ontology:cs_reading_relation('a1105215-00d1-4da5-a59b-96a5c3e37029', hebrew_continuity__native_generative__base_d1, coexists_with).
narrative_ontology:cs_axiom('a1105215-00d1-4da5-a59b-96a5c3e37029', foundational, instrumental_utility_defines_language_continuity).
narrative_ontology:cs_axiom_status(instrumental_utility_defines_language_continuity, holdable).
narrative_ontology:cs_axiom_grounding('a1105215-00d1-4da5-a59b-96a5c3e37029', instrumental_utility_defines_language_continuity, empirically_contingent).
narrative_ontology:cs_axiom('a1105215-00d1-4da5-a59b-96a5c3e37029', foundational, contact_varieties_are_valid_adaptations).
narrative_ontology:cs_axiom_status(contact_varieties_are_valid_adaptations, holdable).
narrative_ontology:cs_axiom_grounding('a1105215-00d1-4da5-a59b-96a5c3e37029', contact_varieties_are_valid_adaptations, conventional).
narrative_ontology:cs_created_at('a1105215-00d1-4da5-a59b-96a5c3e37029', '2026-06-12T14:30:00Z').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__base_d1, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d1, diaspora_jewish_traders).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d1, intercommunal_ritual_participants).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d1, scholarly_correspondents).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d1, instrumental_utility_justifies_language_continuity).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d1, contact_varieties_serve_real_social_functions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew as a lingua franca for cross-community trade and negotiation across Mediterranean and Near Eastern markets; value lies in shared script and root recognition enabling rudimentary communication without full fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, diaspora_jewish_traders, beneficiary,
    organized, biographical, mobile, continental).

% Employ Hebrew phrases and liturgical snippets in shared ceremonies (e.g., weddings, funerals) across geographically dispersed communities to signal mutual recognition and shared heritage.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, intercommunal_ritual_participants, beneficiary,
    organized, biographical, mobile, regional).

% Exchange letters and treatises in Hebrew for theological, medical, and philosophical discourse; rely on shared written conventions despite divergent spoken vernaculars.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, scholarly_correspondents, beneficiary,
    organized, biographical, mobile, continental).

% Use local Judeo-Arabic, Judeo-Persian, or other vernaculars in daily life; Hebrew is inaccessible for spontaneous conversation but retains symbolic value as a heritage marker.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, vernacular_speaker_majority, excluded,
    powerless, biographical, identity_locked, local).

% Preserve and transmit Hebrew through fixed prayer texts and scriptural study; view the contact language as a corruption of sacred language but tolerate its use in secular domains.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, liturgical_tradition_keepers, observer,
    organized, generational, analytical, global).

% Advocate for Hebrew as a living mother tongue through education and media; dismiss the contact variety as insufficient for true linguistic renewal and seek to replace it with standardized Israeli Hebrew.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d1, native_hebrew_revivalists, excluded,
    moderate, generational, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables minimal viable communication across linguistically dispersed Jewish communities for trade, ritual coordination, and scholarly exchange without requiring full language acquisition.
% TRANSFER_FUNCTION: Facilitates the exchange of goods, ritual recognition, and intellectual content through a shared script and limited lexical overlap, from traders and scholars to their counterparts in other communities.
% ABSENT_VOICES: Vernacular-speaking majority and native Hebrew revivalists would object if present: the former see Hebrew as irrelevant to daily life, the latter see the contact variety as an obstacle to authentic renewal; both are excluded from the instrumental coordination network due to lack of utility or ideological mismatch.
% DISAPPEARANCE_RATIONALE: If the Hebrew contact variety vanished overnight, trade would rely on interpreters or lingua francas (e.g., Arabic, Ladino), ritual coordination would use shared gestures or vernacular translations, and scholarly exchange would shift to Arabic or Latin; diaspora Jewish life would continue with minimal disruption as the contact language was instrumental, not foundational.
% FOUNDING_PROBLEM: Jewish communities dispersed across language barriers needed a practical means of communication for commerce, religious coordination, and intellectual exchange without adopting the local vernacular or mastering multiple languages.
% FOUNDING_PROBLEM_CORROBORATION: Historical records from the Cairo Geniza and Mediterranean trade networks attest to the live problem of cross-communication needs; outside observers (e.g., Arab merchants, Christian pilgrims) confirm the utility of Hebrew as a contact tool in diaspora settings.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__base_d1, world_unchanged).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__base_d1, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__base_d1_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extremely low extractiveness (0.15) and suppression (0.10) reflect the absence of coercion or rent-seeking — participation is voluntary and beneficial. High theater_ratio (0.60) indicates that much of the activity is performative or symbolic (e.g., using Hebrew phrases in ritual without comprehension), but this does not imply extraction; rather, it reflects the symbolic weight of the language even in limited use. Low accessibility_collapse (0.20) and resistance (0.05) show that alternatives (vernaculars, other lingua francas) remain readily available and face no opposition.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats, the constraint is a useful coordination tool with minimal cost; from the excluded vernacular majority, it is irrelevant to daily life but not coercive; from the excluded native revivalists, it is an inadequate substitute for true linguistic renewal. No seat bears extraction or coercion, so all seats would compute as near-symmetric or beneficiary-leaning, consistent with a rope classification.
 *
 * DIRECTIONALITY LOGIC:
 *   All active participants (traders, ritual participants, scholars) are beneficiaries who gain coordination value from the shared linguistic resource; they have mobile exit options to vernaculars or other lingua francas. The vernacular-speaking majority is excluded and identity-locked to their local speech, but this exclusion is not enforced by the Hebrew constraint — it stems from lack of utility. Liturgical tradition keepers and native revivalists are analytical or excluded observers who do not participate in the contact network but comment on its legitimacy.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not outlived its function; it continues to serve as a low-cost coordination mechanism for diaspora interaction. Its theatricality reflects symbolic use, not functional decay, and there is no evidence of mandate atrophy — the instrumental utility persists where communities remain dispersed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    contact_variety_vs_degraded_liturgical,
    'Is the Hebrew contact variety a genuine coordination tool or a degraded form of liturgical Hebrew maintained through symbolic obligation?',
    'Comparative analysis of actual usage patterns in trade letters vs. liturgical texts: if trade shows productive, goal-directed use despite grammatical simplification, it supports the coordination reading; if use is formulaic and ritual-bound, it supports degradation.',
    'If genuine coordination, the constraint is a low-extraction rope; if degraded liturgical, it may function as a snare where participation is driven by identity-locked obligation rather than utility.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contact_variety_vs_degraded_liturgical, empirical, 'Whether the contact variety serves real coordination or symbolic obligation').

omega_variable(
    instrumental_utility_vs_identity_locked_exclusion,
    'Is the vernacular-speaking majority''s exclusion from Hebrew use due to lack of instrumental utility or identity-locked rejection of the contact variety as illegitimate?',
    'Historical evidence of vernacular speakers attempting to use Hebrew in trade or ritual: if attempts were made and failed due to linguistic barriers, exclusion is utility-based; if attempts were blocked by community sanctions, exclusion is identity-locked.',
    'If utility-based, the exclusion is benign and the constraint remains a rope; if identity-locked, the exclusion may reflect coercive norm enforcement that could support a snare classification under different conditions.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(instrumental_utility_vs_identity_locked_exclusion, conceptual, 'Whether exclusion stems from utility mismatch or identity-based rejection').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__base_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 0, 0.4).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 10, 0.45).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 20, 0.5).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 30, 0.55).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 40, 0.58).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__base_d1, theater_ratio, 50, 0.6).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 10, 0.12).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 20, 0.13).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 30, 0.14).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 40, 0.14).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__base_d1, base_extractiveness, 50, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__base_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
