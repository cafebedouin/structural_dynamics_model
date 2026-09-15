% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mvic_d1, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mvic_d1
 *   human_readable: Salic Law as revocable positive law subject to sovereign legislative authority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Salic Law, traditionally interpreted as a barrier to female succession,
 *   is read here as revocable positive law subject to sovereign legislative
 *   authority. Under this reading, the prohibition is not immutable but can
 *   be overridden by sovereign act (e.g., Pragmatic Sanction), permitting
 *   female succession when the ruler decrees it. The constraint coordinates
 *   succession stability but extracts from female pretenders and
 *   identity-locked traditional enforcers like the Ossary Ferrymen's Guild,
 *   who bear costs without benefit. Male heirs and loyalist nobles benefit
 *   from the default rule, while rebels pay costs to challenge it. The ruling
 *   dynasty acts as agenda_setter, able to modify the rule but constrained by
 *   tradition and legitimacy concerns.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mvic_d1, 0.3).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mvic_d1, 0.4).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mvic_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d1, extractiveness, 0.3).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d1, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d1, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mvic_d1, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mvic_d1, "Salic Law as revocable positive law subject to sovereign legislative authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mvic_d1, "political/historical").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mvic_d1, 'c685a220-4f24-4339-9647-e524661566c9').
narrative_ontology:cs_kernel_codification('c685a220-4f24-4339-9647-e524661566c9', fixed_text).
narrative_ontology:cs_authority_grounding('c685a220-4f24-4339-9647-e524661566c9', extraction).
narrative_ontology:cs_interpretation_layer_present('c685a220-4f24-4339-9647-e524661566c9').
narrative_ontology:cs_reading_relation('c685a220-4f24-4339-9647-e524661566c9', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('c685a220-4f24-4339-9647-e524661566c9', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('c685a220-4f24-4339-9647-e524661566c9', foundational, sovereign_can_override_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_can_override_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('c685a220-4f24-4339-9647-e524661566c9', sovereign_can_override_succession_rules, conventional).
narrative_ontology:cs_axiom('c685a220-4f24-4339-9647-e524661566c9', foundational, salic_law_is_positive_not_natural_law).
narrative_ontology:cs_axiom_status(salic_law_is_positive_not_natural_law, holdable).
narrative_ontology:cs_axiom_grounding('c685a220-4f24-4339-9647-e524661566c9', salic_law_is_positive_not_natural_law, conventional).
narrative_ontology:cs_reference_frame('c685a220-4f24-4339-9647-e524661566c9', immutable_dynastic_norm).
narrative_ontology:cs_drift_state('c685a220-4f24-4339-9647-e524661566c9', contemporary_historical_consensus, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('c685a220-4f24-4339-9647-e524661566c9', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mvic_d1, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d1, ruling_dynasty).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d1, male_heirs_apparent).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d1, regnal_legitimacy_faction).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d1, loyalist_nobility).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d1, rebel_factions).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d1, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mvic_d1, patrilineal_dynastic_continuity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces succession rules through legislative acts; benefits from stabilized male-line succession but can alter rules via sovereign decree (e.g., Pragmatic Sanction). Bears political risk when overriding tradition but retains institutional power to do so.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, ruling_dynasty, agenda_setter,
    institutional, generational, constrained, national).

% Benefit from automatic succession rights under Salic Law; their position is secure unless the sovereign exercises override power to permit female succession, in which case they may be displaced.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, male_heirs_apparent, beneficiary,
    organized, biographical, constrained, national).

% Excluded from succession by Salic Law unless a sovereign override permits it; their claims are dismissed as illegitimate absent sovereign sanction, and they lack independent power to enforce claims.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, female_pretenders, excluded,
    powerless, biographical, trapped, national).

% Challenge sovereign authority by asserting female succession rights; bear costs of rebellion (military defeat, attainder, exile) when their challenges fail.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, rebel_factions, payer,
    organized, biographical, constrained, national).

% Benefit from dynastic stability under Salic Law; support sovereign authority to maintain order and oppose rebel challenges to succession.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, loyalist_nobility, beneficiary,
    organized, biographical, constrained, national).

% Bears the arrangement's costs as custodians of Salic Law tradition; receives none of its benefits; their role is tied to enforcing the prohibition through ritual and local authority, making exit unthinkable due to identity fusion with the duty.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, ossary_ferrymen_guild, payer,
    powerless, biographical, identity_locked, local).

% Interprets Salic Law as historical custom or legal rule; analyzes its validity and evolution without direct stake in succession outcomes.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d1, scholarly_tradition, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, rule-based criterion for dynastic inheritance that reduces ambiguity over who is legitimate heir.
% TRANSFER_FUNCTION: Moves the right to succeed from potential female heirs to male-line heirs, unless overridden by sovereign legislative act, thereby concentrating succession authority in the patriline unless dispensed.
% ABSENT_VOICES: Female pretenders and sympathetic local communities would object if present; they are excluded from formal succession councils and their claims are dismissed as lacking sovereign sanction.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would default to cognatic principles or proximity of blood, enabling female lines to inherit and altering dynastic alliances, inheritance patterns, and the gender composition of ruling houses.
% FOUNDING_PROBLEM: Early Frankish succession was marked by violent partitions and fratricidal conflict among male heirs; the Salic prohibition emerged to consolidate inheritance in a single male line to prevent realm fragmentation.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles (e.g., Fredegar) attest that the founding problem of realm fragmentation due to equal partible inheritance was a live concern in the 5th-6th centuries; modern historical scholarship outside nationalist traditions confirms the problem is obsolete in centralized states with primogeniture or other succession rules.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mvic_d1, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mvic_d1, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mvic_d1_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.30) because the constraint's primary function is coordination, and sovereign override capacity limits its extractive potential; suppression is moderate (0.40) as enforcement relies on tradition and local custodians rather than state coercion. Theater ratio is low (0.25) because the coordination function (succession clarity) remains largely intact, with minimal performative drift. Measurements show shallow increases over time, reflecting gradual normalization of override practices and persistent traditionalist resistance.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter (ruling dynasty) experiences the constraint as a tool it can wield; payer seats (rebel factions, Ossary Ferrymen) experience it as a burden they bear or challenge; beneficiary seats (male heirs, loyalist nobles) experience it as protective default. The engine computes this divergence from structural data — the claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The ruling dynasty is a structural beneficiary (sets rules, benefits from stability, can override — d near beneficiary end). Male heirs apparent benefit from default rule but are vulnerable to override (d slightly beneficiary-side). Female pretenders are excluded and bear exclusion costs without benefit (d near target end). Rebel factions pay costs of failed challenges (d target-side). Loyalist nobles benefit from stability (d beneficiary-side). Ossary Ferrymen's Guild is identity-locked, bearing ritual costs without benefit, unable to exit due to identity fusion (d near target end). Scholarly tradition observes analytically (d neutral).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved mandatrophy: it continues to function as a coordination device for succession stability, and sovereign overrides remain rare and legitimacy-dependent. No evidence suggests the arrangement persists purely by inertia; its persistence is tied to active legitimacy claims and occasional sovereign intervention.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_legitimacy,
    'How frequently and under what conditions can sovereigns legitimately override Salic Law to permit female succession without triggering rebellion or loss of authority?',
    'Historical analysis of override attempts (e.g., Pragmatic Sanction of 1713) correlating success with contemporaneous legitimacy metrics, succession crisis severity, and dynastic necessity.',
    'If overrides are rarely legitimate, the constraint functions as a near-immutable mandate; if legitimate override is routine, the coordination function is weak and extraction is concentrated in traditionalist custodians.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_legitimacy, empirical, 'Legitimacy conditions for sovereign override of Salic Law').

omega_variable(
    identity_locked_custodians,
    'Is the Ossary Ferrymen''s Guild''s identity lock to Salic Law enforcement a durable structural feature or a contingent historical artifact that would dissolve with institutional modernization?',
    'Comparative study of similar ritual custodians (e.g., Gongshi in Confucian rites, Cambuk in Javanese court) across modernization trajectories to assess persistence of identity-locked roles.',
    'If identity lock is durable, suppression persists via internalized duty even if formal enforcement weakens; if contingent, the constraint''s suppression would decline with institutional rationalization.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_custodians, conceptual, 'Durability of identity lock in Salic Law''s traditional enforcers').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t0, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 0, 0.2).
narrative_ontology:measurement(sali_tr_t10, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 10, 0.22).
narrative_ontology:measurement(sali_tr_t20, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 20, 0.23).
narrative_ontology:measurement(sali_tr_t30, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 30, 0.24).
narrative_ontology:measurement(sali_tr_t40, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 40, 0.25).
narrative_ontology:measurement(sali_tr_t50, salic_prohibition__sovereign_override_reading__mvic_d1, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(sali_be_t0, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(sali_be_t10, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 10, 0.27).
narrative_ontology:measurement(sali_be_t20, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 20, 0.28).
narrative_ontology:measurement(sali_be_t30, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 30, 0.29).
narrative_ontology:measurement(sali_be_t40, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(sali_be_t50, salic_prohibition__sovereign_override_reading__mvic_d1, base_extractiveness, 50, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t0, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(sali_su_t10, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 10, 0.37).
narrative_ontology:measurement(sali_su_t20, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 20, 0.39).
narrative_ontology:measurement(sali_su_t30, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 30, 0.4).
narrative_ontology:measurement(sali_su_t40, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 40, 0.4).
narrative_ontology:measurement(sali_su_t50, salic_prohibition__sovereign_override_reading__mvic_d1, suppression_requirement, 50, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
