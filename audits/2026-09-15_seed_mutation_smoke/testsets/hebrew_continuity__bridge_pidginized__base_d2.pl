% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__base_d2, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized__base_d2
 *   human_readable: Hebrew as diaspora contact language: instrumental utility through high-register writing and marketplace pidgin
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   sustained through high-register written production (religious texts,
 *   official documents) and a simplified marketplace pidgin for basic
 *   commerce. It is neither purely liturgical (used only in ritual) nor fully
 *   native (spoken as a mother tongue by most diaspora Jews). The kernel of
 *   Hebrew continuity is contested: one reading sees it as preserved through
 *   liturgical recitation alone, another as requiring native speaker
 *   generative use, and this reading sees it as sustained through
 *   instrumental utility in diaspora settings.
 *
 * KEY AGENTS:
 *   - diaspora_jewish_communities: Primary beneficiary (organized/mobile) — gains cultural cohesion and access to Israeli institutions
 *   - israeli_institutions: Primary agenda_setter (institutional/mobile) — sets linguistic standards and promotes Hebrew as a unifying resource
 *   - language_learners: Secondary beneficiary (moderate/mobile) — study Hebrew for access to communal and economic networks
 *   - vernacular_language_speakers: Excluded (powerful/mobile) — have no stake in the contact language dynamic and would resist imposition
 *   - analytical observer: Sees the full structure of instrumental utility without identity fusion to either liturgical or native readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__base_d2, 0.42).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__base_d2, 0.58).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__base_d2, 0.31).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d2, extractiveness, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d2, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 0.31).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d2, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__base_d2, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__base_d2, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__base_d2, "Hebrew as diaspora contact language: instrumental utility through high-register writing and marketplace pidgin").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__base_d2, "sociolinguistics/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__base_d2, '37fe42c5-1ce2-491a-82ff-072b39e5b59d').
narrative_ontology:cs_kernel_codification('37fe42c5-1ce2-491a-82ff-072b39e5b59d', formalized).
narrative_ontology:cs_authority_grounding('37fe42c5-1ce2-491a-82ff-072b39e5b59d', lineage).
narrative_ontology:cs_interpretation_layer_present('37fe42c5-1ce2-491a-82ff-072b39e5b59d').
narrative_ontology:cs_reading_relation('37fe42c5-1ce2-491a-82ff-072b39e5b59d', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('37fe42c5-1ce2-491a-82ff-072b39e5b59d', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_axiom('37fe42c5-1ce2-491a-82ff-072b39e5b59d', foundational, instrumental_utility_sustains_language).
narrative_ontology:cs_axiom_status(instrumental_utility_sustains_language, holdable).
narrative_ontology:cs_axiom_grounding('37fe42c5-1ce2-491a-82ff-072b39e5b59d', instrumental_utility_sustains_language, empirically_contingent).
narrative_ontology:cs_reference_frame('37fe42c5-1ce2-491a-82ff-072b39e5b59d', liturgical_exclusivity_framework).
narrative_ontology:cs_drift_state('37fe42c5-1ce2-491a-82ff-072b39e5b59d', contemporary_diaspora_realities, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('37fe42c5-1ce2-491a-82ff-072b39e5b59d', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__base_d2, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d2, diaspora_jewish_communities).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d2, israeli_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__base_d2, language_learners).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d2, instrumental_language_utility_thesis).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__base_d2, diglossic_stability_model).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew for religious texts, communal signage, and limited commercial exchange; rely on Israeli institutions for linguistic standards and resources; exit involves shifting to vernacular languages for daily life while maintaining Hebrew for ritual.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d2, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Promote Hebrew as a unifying national language through education, media, and official standards; benefit from diaspora engagement and linguistic affinity; exit involves reducing investment in Hebrew promotion and focusing on Hebrew as a domestic language only.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d2, israeli_institutions, agenda_setter,
    institutional, generational, mobile, national).

% Study Hebrew for religious, cultural, or professional reasons; benefit from access to Israeli institutions and diaspora networks; exit involves discontinuing study and shifting to other languages.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d2, language_learners, beneficiary,
    moderate, biographical, mobile, global).

% Use local vernaculars for daily life and have little need for Hebrew; would object if Hebrew were imposed as a daily language but are not engaged in the diaspora contact language dynamic.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__base_d2, vernacular_language_speakers, excluded,
    powerful, biographical, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables basic communication and shared cultural reference across geographically dispersed Jewish communities through a common linguistic resource.
% TRANSFER_FUNCTION: Moves attention, cultural prestige, and institutional resources toward Hebrew maintenance from diaspora communities to Israeli linguistic authorities and back via shared texts and digital media.
% ABSENT_VOICES: Vernacular language speakers who would resist Hebrew as a daily language but are not part of the diaspora contact language dynamic; they are excluded because the constraint serves interaction, not domination.
% DISAPPEARANCE_RATIONALE: If Hebrew as a contact language vanished overnight, diaspora communities would revert to local vernaculars for all communication, Israeli institutions would lose a tool for diaspora engagement, and shared cultural reference would fragment along linguistic lines.
% FOUNDING_PROBLEM: Jewish communities dispersed across linguistic barriers needed a shared language for religious, cultural, and economic interaction without requiring native fluency in all communities.
% FOUNDING_PROBLEM_CORROBORATION: Israeli Ministry of Diaspora Affairs and international Jewish cultural organizations attest the founding problem is live, citing ongoing need for cross-communal communication; linguistic studies from outside the benefiting parties confirm Hebrew's role as a contact language rather than a native language in most diaspora settings.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__base_d2, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__base_d2_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42) because maintaining Hebrew requires effort from diaspora communities (study, institutional engagement) but yields coordinated benefits in communication and identity. Suppression is higher (0.58) because alternatives (vernacular languages) are functionally sufficient for daily life, creating pressure to abandon Hebrew outside of coordinated contexts. Theater ratio is moderate-low (0.31) because while the liturgical and educational functions are real, a share of activity maintains the appearance of broader native use than exists. Accessibility collapse is high (0.78) because once the instrumental utility of Hebrew is understood, shifting to vernaculars for daily life is highly accessible and common. Resistance is low (0.22) because the constraint does not coercively enforce Hebrew use; persistence depends on voluntary engagement and perceived utility.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora community's perspective, Hebrew is a valuable coordination tool that enhances connection without demanding native fluency. From the perspective of those advocating for native generative use, the same arrangement appears as insufficient and extractive because it does not produce mother-tongue proficiency. The engine computes this divergence from the structural data — the claimed type (rope) reflects the coordination function, while the metrics describe the actual operation where utility varies by engagement level.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora Jewish communities and language learners are beneficiaries (low directionality) because they gain coordinated cultural and communicative benefits from Hebrew without bearing disproportionate costs. Israeli institutions are agenda_setters with neutral directionality because they administer the linguistic standard but also benefit from diaspora affinity and soft power. Vernacular language speakers are excluded with high directionality potential but mobile exit, placing them near the beneficiary end structurally due to lack of engagement.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction because it maintains a genuine coordination function (enabling cross-communal interaction) without asymmetric extraction — benefits are diffuse and costs are voluntary. It avoids mislabeling extraction as coordination because it does not suppress alternatives or coerce participation; persistence relies on voluntary utility, not enforcement. The claimed type (rope) correctly captures this balance, while the metrics show moderate extractiveness due to the effort required to maintain the language across dispersed communities.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    instrumental_vs_liturgical_balance,
    'Is the instrumental utility of Hebrew in diaspora settings sufficient to sustain the language long-term, or does it require liturgical exclusivity to prevent decay?',
    'Longitudinal studies of diaspora communities measuring Hebrew use in religious, commercial, and daily contexts over 20+ years, correlated with intermarriage and vernacular shift rates.',
    'If instrumental utility alone is insufficient, the bridge_pidginized reading underestimates the need for liturgical preservation; if sufficient, it supports the claim that Hebrew can persist as a contact language without requiring native fluency.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(instrumental_vs_liturgical_balance, empirical, 'Whether instrumental utility can sustain Hebrew without liturgical exclusivity').

omega_variable(
    native_speaker_threshold,
    'What threshold of native speaker prevalence is required for a language to be considered ''truly native'' in a diaspora context, and does Hebrew meet it?',
    'Comparative sociolinguistic analysis of diaspora language vitality, benchmarking Hebrew against other diaspora languages (e.g., Yiddish, Ladino) with known native speaker trajectories.',
    'If the threshold is low and Hebrew meets it, the native_generative reading gains strength; if the threshold is high and Hebrew does not meet it, the bridge_pidginized reading''s claim of sparse native speakers is validated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(native_speaker_threshold, conceptual, 'Defining the native speaker threshold for language vitality in diaspora settings').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__base_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 0, 0.25).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 10, 0.27).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 20, 0.29).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 30, 0.31).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 40, 0.3).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__base_d2, theater_ratio, 50, 0.31).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 40, 0.41).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__base_d2, base_extractiveness, 50, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__base_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
