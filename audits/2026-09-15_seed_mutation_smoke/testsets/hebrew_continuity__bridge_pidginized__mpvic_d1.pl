% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__mpvic_d1, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized__mpvic_d1
 *   human_readable: Hebrew as a Contact Language for Jewish Diaspora Interaction
 *   domain: sociolinguistics/commitment_systems
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   serving instrumental coordination purposes while being neither purely
 *   liturgical nor fully native. This arrangement benefits diaspora
 *   communities and the Israeli state through shared linguistic access, but
 *   imposes costs on native Hebrew speakers whose language undergoes
 *   degradation through contact-induced hybridization. The constraint
 *   persists because it solves a genuine transnational coordination problem,
 *   even as it asymmetrically affects different speaker communities.
 *
 * KEY AGENTS:
 *   - diaspora_jewish_communities: Primary beneficiary (organized/mobile) — benefits from transnational linguistic access
 *   - modern_israeli_state: Agenda setter (institutional/mobile) — benefits from symbolic unity and international support
 *   - native_hebrew_speakers: Primary target (powerless/identity_locked) — bears linguistic degradation costs without compensatory benefits
 *   - language_purists: Excluded actor (moderate/constrained) — advocates for purist ideals unrealized in practice
 *   - linguistic_anthropologists: Analytical observer — documents the contact-language equilibrium without advocacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mpvic_d1, 0.45).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__mpvic_d1, 0.35).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__mpvic_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d1, extractiveness, 0.45).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d1, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d1, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mpvic_d1, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__mpvic_d1, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__mpvic_d1, "Hebrew as a Contact Language for Jewish Diaspora Interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__mpvic_d1, "sociolinguistics/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__mpvic_d1, 'c87cda6c-1a6f-45d9-9648-1f164ef41a1d').
narrative_ontology:cs_kernel_codification('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', fixed_text).
narrative_ontology:cs_authority_grounding('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', lineage).
narrative_ontology:cs_interpretation_layer_present('c87cda6c-1a6f-45d9-9648-1f164ef41a1d').
narrative_ontology:cs_reading_relation('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', hebrew_continuity__liturgical_preservation__mpvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', hebrew_continuity__native_generative__mpvic_d1, coexists_with).
narrative_ontology:cs_axiom('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', foundational, instrumental_utility_defines_living_language).
narrative_ontology:cs_axiom_status(instrumental_utility_defines_living_language, holdable).
narrative_ontology:cs_axiom_grounding('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', instrumental_utility_defines_living_language, instrumental).
narrative_ontology:cs_reference_frame('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', revivalist_hebrew_as_native_tongue).
narrative_ontology:cs_drift_state('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', contemporary_diaspora_realities, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c87cda6c-1a6f-45d9-9648-1f164ef41a1d', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__mpvic_d1, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mpvic_d1, diaspora_jewish_communities).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mpvic_d1, modern_israeli_state).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mpvic_d1, native_hebrew_speakers).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mpvic_d1, instrumental_utility_of_sacred_languages).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew as a lingua franca for religious, cultural, and commercial interaction across national boundaries; benefit from shared linguistic access without requiring native fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d1, diaspora_jewish_communities, beneficiary,
    organized, generational, mobile, global).

% Promotes Hebrew as the state language and symbol of national unity; benefits from international Jewish identification and support while managing the tension between ideological ideals and sociolinguistic reality.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d1, modern_israeli_state, agenda_setter,
    institutional, generational, mobile, national).

% Experience language degradation through contact-language influence; bear the cost of linguistic hybridization without receiving compensatory benefits from the arrangement's transnational function.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d1, native_hebrew_speakers, payer,
    powerless, biographical, identity_locked, national).

% Advocate for Hebrew as a purely native or liturgical language; excluded from influence over the contact-language equilibrium that actually sustains transnational Jewish interaction.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d1, language_purists, excluded,
    moderate, biographical, constrained, national).

% Study Hebrew as a living contact language; document its pidginized features and marketplace usage without advocating for preservation or rejection of its hybrid character.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mpvic_d1, linguistic_anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables transnational Jewish communication and cultural coordination without requiring universal native fluency or liturgical specialization.
% TRANSFER_FUNCTION: Moves communicative burden from native speakers to diaspora communities via acceptable linguistic hybridity; shifts symbolic capital from purist ideals to instrumental utility.
% ABSENT_VOICES: Native Hebrew speakers experiencing language degradation would object if consulted; they are systematically excluded from language policy forums dominated by symbolic and state interests.
% DISAPPEARANCE_RATIONALE: If the contact-language arrangement vanished overnight, diaspora interaction would fragment along national linguistic lines or default to local vernaculars, weakening transnational Jewish institutions and reducing Israel's symbolic pull among global Jewry.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared language for religious, cultural, and economic coordination that could survive geographic dispersion and linguistic assimilation pressures.
% FOUNDING_PROBLEM_CORROBORATION: Israeli sociolinguists outside the benefiting parties (e.g., researchers studying language attrition in immigrant communities) attest the founding problem remains live; diaspora leaders report ongoing coordination challenges despite English's rise as a global lingua franca.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__mpvic_d1, 0.45, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__mpvic_d1_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45) because the arrangement imposes real costs on native speakers through language degradation, but these costs are not extreme and are offset by coordination benefits. Suppression is lower (0.35) because alternatives like local vernaculars or English persist, though they fail to solve the transnational coordination problem. Theater ratio is low (0.25) as the coordination function is genuinely operative. Accessibility collapse is high (0.7) because abandoning the contact language would severely disrupt diaspora interaction. Resistance is moderate (0.3) as native speakers express concern but lack power to change the equilibrium.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary perspective (diaspora communities, Israeli state), the arrangement is a successful coordination tool enabling transnational Jewish life. From the payer perspective (native Hebrew speakers), the same structure operates as a silent tax on linguistic integrity — a cost imposed without consent or benefit. The engine computes this divergence from the declared structural relationships.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities and the Israeli state are structural beneficiaries (low directionality): they gain transnational access and symbolic value without bearing the arrangement's primary costs. Native Hebrew speakers are identity-locked targets (high directionality): they experience linguistic degradation as an inherent cost of participation, cannot exit the linguistic community, and receive no compensatory benefits from the diaspora function. Language purists are excluded but not identity-locked; they can exit to other linguistic projects or accept the sociolinguistic reality.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement prevents mislabeling coordination as pure extraction by maintaining a genuine transnational function: it enables Jewish diaspora coordination that would be far more difficult without a shared linguistic medium. However, it risks being misread as pure coordination because the asymmetric costs on native speakers are diffuse and often unacknowledged in communal discourse that celebrates Hebrew's revival.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    language_degradation_magnitude,
    'To what extent does contact-language use actually degrade the linguistic competence of native Hebrew speakers, and is this degradation reversible through increased exposure to high-register input?',
    'Longitudinal studies tracking native speakers in mixed-language environments, combined with controlled exposure experiments to high-register Hebrew.',
    'If degradation is substantial and irreversible, the effective extraction on native speakers is higher than currently modeled; if minor or reversible, the cost burden is lighter and more amenable to mitigation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(language_degradation_magnitude, empirical, 'Whether contact-induced linguistic change constitutes a real cost or transient adaptation').

omega_variable(
    kernel_naturalness_vs_construct,
    'Is the Hebrew contact-language equilibrium a natural sociolinguistic outcome of diaspora life, or a constructed compromise maintained by communal and state institutions?',
    'Historical comparison with Jewish lingua francas in other diaspora contexts (e.g., Judeo-Arabic, Yiddish) to assess whether similar equilibria emerge without explicit institutional promotion.',
    'If natural, the constraint leans toward rope characteristics; if constructed, it raises the possibility of institutional benefit extraction and increases effective extraction for native speakers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_naturalness_vs_construct, conceptual, 'Whether the arrangement is a spontaneous sociolinguistic equilibrium or an institutionally sustained compromise').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__mpvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 0, 0.15).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 10, 0.18).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 20, 0.2).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 30, 0.22).
narrative_ontology:measurement(hebr_tr_t40, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 40, 0.24).
narrative_ontology:measurement(hebr_tr_t50, hebrew_continuity__bridge_pidginized__mpvic_d1, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(hebr_be_t40, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 40, 0.44).
narrative_ontology:measurement(hebr_be_t50, hebrew_continuity__bridge_pidginized__mpvic_d1, base_extractiveness, 50, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_continuity__bridge_pidginized__mpvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
