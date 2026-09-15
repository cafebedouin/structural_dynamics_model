% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized__mvic_d1, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized__mvic_d1
 *   human_readable: Hebrew as a contact language for Jewish diaspora interaction
 *   domain: sociolinguistics
 *
 * SUMMARY:
 *   Hebrew functions as a contact language for Jewish diaspora interaction,
 *   serving as a bridge for trade and scholarly exchange without being either
 *   purely liturgical or fully native. This reading (bridge_pidginized)
 *   emphasizes instrumental utility and coordination, contrasting with
 *   liturgical_preservation (which sees Hebrew as preserved through ritual)
 *   and native_generative (which sees Hebrew as living only through native
 *   speaker intuition). The Ossary Ferrymen's Guild bears the logistical
 *   costs of maintaining this linguistic infrastructure without receiving
 *   benefits, making them the structural payer in this arrangement.
 *
 * KEY AGENTS:
 *   - diaspora_traders: Primary beneficiary (organized/mobile) — gains trade coordination
 *   - scholarly_communities: Primary beneficiary (organized/mobile) — gains scholarly prestige
 *   - ossary_ferrymen_guild: Primary target (powerless/trapped) — bears logistical burdens
 *   - native_hebrew_speakers: Excluded actor (moderate/mobile) — intuitive use dismissed
 *   - liturgical_authorities: Excluded actor (institutional/constrained) — sacred continuity disputed
 *   - language_academics: Analytical observer — studies evolution without advocacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized__mvic_d1, 0.25).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized__mvic_d1, 0.15).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized__mvic_d1, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d1, extractiveness, 0.25).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d1, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized__mvic_d1, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized__mvic_d1, rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized__mvic_d1, "Hebrew as a contact language for Jewish diaspora interaction").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized__mvic_d1, "sociolinguistics").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized__mvic_d1, '71a7047e-d935-4ca2-a969-8c0e7b4544de').
narrative_ontology:cs_kernel_codification('71a7047e-d935-4ca2-a969-8c0e7b4544de', fixed_text).
narrative_ontology:cs_authority_grounding('71a7047e-d935-4ca2-a969-8c0e7b4544de', lineage).
narrative_ontology:cs_interpretation_layer_present('71a7047e-d935-4ca2-a969-8c0e7b4544de').
narrative_ontology:cs_reading_relation('71a7047e-d935-4ca2-a969-8c0e7b4544de', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('71a7047e-d935-4ca2-a969-8c0e7b4544de', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_axiom('71a7047e-d935-4ca2-a969-8c0e7b4544de', foundational, instrumental_utility_defines_vitality).
narrative_ontology:cs_axiom_status(instrumental_utility_defines_vitality, holdable).
narrative_ontology:cs_axiom_grounding('71a7047e-d935-4ca2-a969-8c0e7b4544de', instrumental_utility_defines_vitality, instrumental).
narrative_ontology:cs_reference_frame('71a7047e-d935-4ca2-a969-8c0e7b4544de', liturgical_and_native_continuity).
narrative_ontology:cs_drift_state('71a7047e-d935-4ca2-a969-8c0e7b4544de', diaspora_expansion_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('71a7047e-d935-4ca2-a969-8c0e7b4544de', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized__mvic_d1, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d1, diaspora_traders).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized__mvic_d1, scholarly_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized__mvic_d1, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mvic_d1, instrumental_utility_of_hebrew).
narrative_ontology:constraint_vindicates(hebrew_continuity__bridge_pidginized__mvic_d1, diaspora_coordination_through_language).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Use Hebrew as a lingua franca for market transactions across Jewish communities, enabling trade without reliance on local vernaculars; benefit from reduced transaction costs and expanded networks.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, diaspora_traders, beneficiary,
    organized, biographical, mobile, global).

% Employ Hebrew for high-register textual production and cross-community academic exchange; gain access to a shared intellectual tradition and prestige in religious and secular scholarship.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, scholarly_communities, beneficiary,
    organized, generational, mobile, global).

% Provide physical transport and logistical support for Hebrew texts and scholars moving between communities; bear the burden of maintaining linguistic infrastructure without receiving status or material benefits from the language's use.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% Raise children with Hebrew as a first language in isolated pockets; their intuitive, generative use of the language is dismissed by the bridge_pidginized reading as irrelevant to the diaspora contact function.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, native_hebrew_speakers, excluded,
    moderate, biographical, mobile, local).

% Preserve Hebrew through fixed ritual recitation and textual transmission; view the bridge_pidginized reading as reducing the language to a utilitarian tool, stripping it of sacred continuity.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, liturgical_authorities, excluded,
    institutional, generational, constrained, global).

% Study Hebrew's evolution as a contact language, noting its pidginized features in marketplace use and high-register production; remain analytically detached from advocacy positions.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized__mvic_d1, language_academics, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Enables communication and coordination across geographically dispersed Jewish communities lacking a shared vernacular.
% TRANSFER_FUNCTION: Moves linguistic labor and prestige from scholarly and trader communities to sustain a shared contact language; no material extraction occurs, but coordination benefits flow to participants.
% ABSENT_VOICES: Native Hebrew speakers and liturgical authorities would object if present; they argue that the bridge_pidginized reading misrepresents Hebrew's vitality and sacredness, but they are not engaged in the diaspora trade and scholarly networks that sustain this arrangement.
% DISAPPEARANCE_RATIONALE: If the Hebrew contact language arrangement vanished overnight, diaspora traders would revert to local vernaculars or lingua francas like Arabic or Ladino for trade, and scholarly communities would use Latin or vernacular languages for academic exchange; no structural rearrangement would occur because the coordination function is weak and replaceable.
% FOUNDING_PROBLEM: Jewish diaspora communities needed a shared language for trade and scholarship despite lacking territorial continuity or a monolingual population base.
% FOUNDING_PROBLEM_CORROBORATION: Historical records from the Cairo Geniza and Mediterranean trade networks attest to the use of Hebrew as a lingua franca among Jewish merchants; this corroboration comes from outside the benefiting parties (scholars and traders) as it is grounded in archaeological and documentary evidence.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized__mvic_d1, world_unchanged).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized__mvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized__mvic_d1, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized__mvic_d1_tests).
:- end_tests(hebrew_continuity__bridge_pidginized__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.25) because no party extracts material rents; the arrangement provides coordination benefits without asymmetric transfer. Suppression is low (0.15) because exit options exist for beneficiaries and the constraint does not coercively enforce participation. Theater ratio is moderate (0.30) reflecting some performative maintenance of linguistic standards, but the core coordination function remains accessible. Accessibility collapse is high (0.70) because alternatives like local vernaculars are less effective for pan-diaspora coordination, though not completely inaccessible. Resistance is low (0.20) as the arrangement faces little opposition from its participants.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary seats (traders, scholars) experience the constraint as genuine coordination that enables their activities; the payer seat (ferrymen's guild) experiences the same structure as a burden they bear without benefit. The excluded seats (native speakers, liturgical authorities) observe the constraint from outside and judge it based on their own commitments to linguistic purity or sacredness, not from structural participation.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora traders and scholarly communities are beneficiaries (low directionality) as they gain coordination benefits without bearing costs. The Ossary Ferrymen's Guild is the payer (high directionality) as it bears the burden of maintaining linguistic infrastructure without receiving status or material benefits. Native Hebrew speakers and liturgical authorities are excluded, not directly governed by the constraint's operation, so their directionality is not structurally derived from this constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy because its coordination function remains relevant for diaspora interaction; there is no gap between mandate and function that would lead to inertial persistence. The arrangement persists because it solves a live coordination problem, not because of theatrical maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    beneficiary_vs_payer_asymmetry,
    'Is the Ossary Ferrymen''s Guild truly a payer (bearing costs without benefits) or do they receive non-material benefits (e.g., communal status, spiritual merit) from supporting the Hebrew contact language?',
    'Ethnographic study of the Ossary Ferrymen''s Guild members'' self-conception and community perception of their role; analysis of whether supporting Hebrew linguistic infrastructure confers non-material benefits.',
    'If the guild receives non-material benefits, the effective extraction decreases and the constraint may shift toward rope from all seats; if they are pure payers with no benefits, the current low extraction stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_vs_payer_asymmetry, empirical, 'Whether the payer role includes non-material benefits that offset perceived costs.').

omega_variable(
    contact_language_stability,
    'Is the Hebrew contact language arrangement stable as a bridge pidgin, or does it face pressure to creolize or revert to local vernaculars over time?',
    'Longitudinal linguistic analysis of Hebrew use in diaspora trade networks across centuries; comparison with known pidgin and creole trajectories in other contact situations.',
    'If the arrangement pressures toward creolization, extraction may increase as standardization efforts emerge; if stable as a bridge pidgin, low extraction persists; if pressure to revert to vernaculars increases, the coordination function weakens and the constraint may decay.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(contact_language_stability, empirical, 'Whether the contact language is stable or subject to evolutionary pressure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized__mvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t0, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 0, 0.1).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t10, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 10, 0.15).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t20, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 20, 0.2).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t30, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 30, 0.25).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t40, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 40, 0.28).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_tr_t50, hebrew_continuity__bridge_pidginized__mvic_d1, theater_ratio, 50, 0.3).

% Extraction over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t0, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t10, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 10, 0.2).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t20, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 20, 0.22).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t30, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 30, 0.23).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t40, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 40, 0.24).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_be_t50, hebrew_continuity__bridge_pidginized__mvic_d1, base_extractiveness, 50, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t0, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t10, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 10, 0.12).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t20, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 20, 0.13).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t30, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 30, 0.14).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t40, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 40, 0.14).
narrative_ontology:measurement(hebrew_continuity__bridge_pidginized__mvic_d1_su_t50, hebrew_continuity__bridge_pidginized__mvic_d1, suppression_requirement, 50, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
