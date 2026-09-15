% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__base_d2, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__base_d2
 *   human_readable: Salic Law as revocable positive law subject to sovereign legislative authority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Salic Law originated as a Frankish inheritance custom excluding females
 *   from succession, later codified in some kingdoms as a barrier to female
 *   rule. This reading treats it as revocable positive law subject to
 *   sovereign legislative authority, where the dynastic house or realm can
 *   override the prohibition via formal act (e.g., Pragmatic Sanction). The
 *   constraint coordinates succession stability but allows sovereign
 *   flexibility, making it a Rope rather than a Snare or Mountain.
 *   Female-line claimants are excluded but not victimized, as unsanctioned
 *   claims are framed as rebellion against legitimate authority.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__base_d2, 0.4).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__base_d2, 0.3).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__base_d2, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d2, extractiveness, 0.4).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d2, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d2, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d2, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d2, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__base_d2, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__base_d2, "Salic Law as revocable positive law subject to sovereign legislative authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__base_d2, "political/historical").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__base_d2, 'd0b251f6-46d5-4352-824d-99b1c3554633').
narrative_ontology:cs_kernel_codification('d0b251f6-46d5-4352-824d-99b1c3554633', fixed_text).
narrative_ontology:cs_authority_grounding('d0b251f6-46d5-4352-824d-99b1c3554633', extraction).
narrative_ontology:cs_interpretation_layer_present('d0b251f6-46d5-4352-824d-99b1c3554633').
narrative_ontology:cs_reading_relation('d0b251f6-46d5-4352-824d-99b1c3554633', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('d0b251f6-46d5-4352-824d-99b1c3554633', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('d0b251f6-46d5-4352-824d-99b1c3554633', foundational, sovereign_can_override_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_can_override_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('d0b251f6-46d5-4352-824d-99b1c3554633', sovereign_can_override_succession_rules, conventional).
narrative_ontology:cs_axiom('d0b251f6-46d5-4352-824d-99b1c3554633', secondary, male_line_preference_is_default_but_not_absolute).
narrative_ontology:cs_axiom_status(male_line_preference_is_default_but_not_absolute, holdable).
narrative_ontology:cs_axiom_grounding('d0b251f6-46d5-4352-824d-99b1c3554633', male_line_preference_is_default_but_not_absolute, conventional).
narrative_ontology:cs_reference_frame('d0b251f6-46d5-4352-824d-99b1c3554633', male_line_absolute_succession_rule).
narrative_ontology:cs_drift_state('d0b251f6-46d5-4352-824d-99b1c3554633', contemporary_historical_consensus, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('d0b251f6-46d5-4352-824d-99b1c3554633', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__base_d2, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d2, dynastic_house).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d2, realm_stability).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d2, male_line_heirs).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__base_d2, male_preference_primogeniture).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets succession rules by sovereign act, maintains dynastic continuity through male-line preference but can override via Pragmatic Sanction for female succession when necessary.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d2, dynastic_house, agenda_setter,
    institutional, generational, arbitrage, national).

% Benefits from clear succession rules that prevent civil war over inheritance; stability is the primary coordination good.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d2, realm_stability, beneficiary,
    organized, generational, mobile, national).

% Receive inheritance preference under the rule but accept sovereign overrides as legitimate expressions of dynastic will.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d2, male_line_heirs, beneficiary,
    powerful, biographical, mobile, national).

% Are excluded from succession by the rule but can gain access through sovereign override; their claims are treated as rebellions if unsanctioned.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d2, female_line_claimants, excluded,
    powerless, biographical, trapped, national).

% Study the historical application and political function of Salic Law across European kingdoms; provide analysis but do not participate in succession decisions.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d2, succession_scholars, observer,
    analytical, civilizational, analytical, continental).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes and civil war by establishing a clear, stable rule for inheritance that all parties recognize as legitimate unless overridden by sovereign authority.
% TRANSFER_FUNCTION: Moves the expectation of inheritance from potential female-line claimants to male-line heirs, unless the sovereign acts to alter the expectation via legislative override.
% ABSENT_VOICES: Female-line claimants who accept the sovereign's authority to override the rule would object if present; they are excluded from formal succession councils but can petition through court channels.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would revert to the closest blood relation regardless of gender, potentially triggering disputes over proximity and legitimacy in kingdoms that had long operated under male-line expectations.
% FOUNDING_PROBLEM: Early Frankish kingdoms needed a rule to prevent partition of the realm among multiple heirs, which weakened royal power and invited external conquest.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers such as Widukind of Corvey attest that the original problem of partible inheritance threatening royal authority was largely solved by the 10th century through primogeniture practices, making the strict Salic rule a later formalization of an already-dead problem.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__base_d2, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__base_d2, 0.4, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__base_d2_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.4) because the rule imposes a cost on female-line claimants by default but allows relief through sovereign act, limiting net extraction. Suppression is low (0.3) because the constraint's persistence relies on legitimacy and habit, not coercion; challenges are treated as illegitimate, not suppressed by force. Theater ratio is low (0.2) because the rule's function is largely real coordination, with minimal performative maintenance. The rule's accessibility collapse is moderate (0.6) as alternatives exist but are socially disfavored; resistance is low-moderate (0.35) as opposition is infrequent and usually lacks institutional support.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter (dynastic house) experiences the constraint as a flexible tool for dynastic management, while excluded female-line claimants experience it as a barrier to inheritance that can only be bypassed through sovereign favor. This divergence arises from the power to initiate override versus the lack of formal succession standing, not from coercive suppression.
 *
 * DIRECTIONALITY LOGIC:
 *   The dynastic house is the agenda_setter and near-beneficiary (d ~0.2) as it gains stability and can exercise override power. Realm stability and male-line heirs are beneficiaries (d ~0.1) as they gain coordination benefits with minimal cost. Female-line claimants are excluded with trapped exit (d ~0.8) as they lack formal succession rights but can seek sovereign sanction; their exclusion is structural but not coercive, as the rule's legitimacy depends on acceptance of sovereign authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrous because its coordination function (preventing succession disputes) remains functionally relevant in historical contexts where clear rules prevent fragmentation. It persists not by inertia but by active legitimacy; when the founding problem of partible inheritance became obsolete, the rule's override mechanism allowed adaptation rather than rigid enforcement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    override_legitimacy_threshold,
    'What structural conditions must be met for a sovereign override of Salic Law to be seen as legitimate rather than as a violation of the rule itself?',
    'Historical analysis of override cases (e.g., Pragmatic Sanction of 1713) to identify thresholds of necessity, consensus, and procedural formality that determined acceptance.',
    'If legitimacy depends on narrow conditions, the constraint functions more as a Snare with extractive barriers; if broad, it remains a Rope with adaptive coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(override_legitimacy_threshold, empirical, 'Legitimacy thresholds for sovereign override of succession rules').

omega_variable(
    female_claimant_coalition_potential,
    'Could female-line claimants form effective coalitions to challenge the rule, or are they structurally prevented from doing so by dynastic marriage alliances and lack of independent territorial power?',
    'Genealogical and territorial analysis of female-line claimants in overlapping successions to assess their capacity for coordinated action.',
    'If coalition potential is low, the exclusion is more structurally entrenched; if high, the rule faces latent coordinated opposition that could shift its classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(female_claimant_coalition_potential, conceptual, 'Structural capacity for female-line claimant coordination against the rule').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__base_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
