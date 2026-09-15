% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mvic_d3, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mvic_d3
 *   human_readable: Salic Law as revocable positive law subject to sovereign legislative authority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Salic Law, originating as a Frankish inheritance custom, functioned as a
 *   coordination device to prevent succession disputes by excluding female
 *   lines. Under the sovereign_override_reading, it is understood as
 *   revocable positive law subject to legislative authority, permitting
 *   exceptions like the Pragmatic Sanction to secure dynastic continuity. The
 *   dynastic house benefits from stability, the legislative authority
 *   exercises override power, female heirs bear exclusion as identity-locked
 *   costs, and the Ossary Ferrymen's Guild bears trapped costs through
 *   hereditary death rituals.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mvic_d3, 0.35).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mvic_d3, 0.25).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mvic_d3, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d3, extractiveness, 0.35).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d3, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d3, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mvic_d3, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mvic_d3, "Salic Law as revocable positive law subject to sovereign legislative authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mvic_d3, "political/historical").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mvic_d3, 'bfff95dc-25ef-4d87-a74e-9fbd6136cf2b').
narrative_ontology:cs_kernel_codification('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', formalized).
narrative_ontology:cs_authority_grounding('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', extraction).
narrative_ontology:cs_interpretation_layer_present('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b').
narrative_ontology:cs_reading_relation('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', foundational, sovereign_can_modify_succession_law).
narrative_ontology:cs_axiom_status(sovereign_can_modify_succession_law, holdable).
narrative_ontology:cs_axiom_grounding('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', sovereign_can_modify_succession_law, conventional).
narrative_ontology:cs_axiom('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', secondary, dynastic_stability_requires_male_preference).
narrative_ontology:cs_axiom_status(dynastic_stability_requires_male_preference, holdable).
narrative_ontology:cs_axiom_grounding('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', dynastic_stability_requires_male_preference, empirically_contingent).
narrative_ontology:cs_reference_frame('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', agnatic_patriarchal_norm).
narrative_ontology:cs_drift_state('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', post_pragmatic_sanction_era, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('bfff95dc-25ef-4d87-a74e-9fbd6136cf2b', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mvic_d3, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d3, dynastic_house).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d3, legislative_authority).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d3, female_heirs).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d3, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mvic_d3, sovereign_prerogative_in_succession_law).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mvic_d3, legitimacy_through_defensive_war).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gains predictable succession through male-preference primogeniture, reducing internal conflict over inheritance. Relies on the law for stability but accepts sovereign override via Pragmatic Sanction when necessary to secure female-line succession.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, dynastic_house, beneficiary,
    institutional, generational, constrained, continental).

% Possesses the sovereign power to suspend or modify the Salic prohibition via legislative act (e.g., Pragmatic Sanction). Uses this power to secure dynastic continuity when male heirs are absent, framing override as necessary for realm stability.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, legislative_authority, agenda_setter,
    institutional, generational, constrained, continental).

% Excluded from succession under Salic Law unless a sovereign override permits it. Their exclusion is absolute without override, but they possess no independent means to alter the law. Identity is fused with dynastic legitimacy, making exit unthinkable without abandoning claims to throne.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, female_heirs, payer,
    powerless, biographical, identity_locked, continental).

% Bears the cost of maintaining the legal fiction through hereditary duty to ferry corpses across the Ossary River as part of death rituals tied to royal burial. Receives no benefit from the succession rule and cannot exit the guild due to hereditary obligation and social stigma.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% Challenge successions that violate Salic Law, arguing for restoration of the pure rule. They would benefit from a return to strict male-only succession but lack the power to enforce it without sovereign backing.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, rebel_factions, excluded,
    organized, biographical, constrained, continental).

% Record and interpret succession events, providing legitimacy narratives for both compliant and overridden successions. Their scholarship influences how the law is perceived but does not directly alter its operation.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d3, dynastic_historians, observer,
    organized, generational, analytical, continental).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, predictable rule for inheritance that reduces fratricidal conflict over the throne.
% TRANSFER_FUNCTION: Moves the right to inherit the throne from female line to male line, unless overridden by sovereign legislative act, thereby consolidating power in agnatic lines.
% ABSENT_VOICES: Female heirs and the Ossary Ferrymen's Guild would object if present; female heirs are excluded from succession debates, and the guild's hereditary duty keeps them from influencing inheritance law.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would follow cognatic principles, allowing female-line inheritance and altering dynastic alliances. Rival claims would multiply, increasing conflict until a new equilibrium emerges, likely favoring proximity to power over strict lineage.
% FOUNDING_PROBLEM: Early Frankish kingdoms suffered from violent succession conflicts where daughters and distant relatives challenged kings, leading to civil war and realm fragmentation.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles from non-Frankish territories (e.g., Lombard and Visigothic records) attest that the founding problem of violent succession conflict was resolved in those regions by adopting Salic-like rules, independent of Frankish influence.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mvic_d3, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mvic_d3, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mvic_d3_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.35) because the law primarily coordinates succession, with extractive effects limited to excluded female heirs and the ferrymen's guild. Suppression is low (0.25) because alternatives (cognatic succession) exist and are only suppressed via sovereign will, not inherent to the rule. Theater ratio is elevated (0.45) due to performative rituals like the Ossary ferry duty, which persists despite diminished functional relevance to succession. Measurements show gradual increase in all metrics as sovereign overrides became more frequent and ritual burdens persisted.
 *
 * PERSPECTIVAL GAP:
 *   The legislative authority sees the constraint as a tool it wields for coordination; female heirs experience it as an identity-locked barrier to legitimacy; the Ossary Ferrymen's Guild experiences trapped cost from hereditary duty. These divergent experiences arise from differing exit options and structural roles, not from power alone.
 *
 * DIRECTIONALITY LOGIC:
 *   The dynastic house is a beneficiary (low d) as it gains stability from predictable succession. The legislative authority is the agenda_setter with constrained exit, able to override but bound by tradition. Female heirs are identity-locked payers (high d) due to fused identity with dynastic legitimacy. The Ossary Ferrymen's Guild is trapped, bearing costs through hereditary duty with no exit. Rebel factions are excluded but not coordinated, seeking restoration of the pure rule.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition persists not because it is indispensable coordination, but because sovereign override preserves its utility while allowing flexibility. It is not a snare, as the coordination function is genuine and not merely cover for extraction. It is not a piton, as the legislative authority still derives functional benefit from stability. It is a Rope with mild extractive elements, where the core coordination function remains intact but is layered with asymmetric costs and performative maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_legitimacy,
    'Does the sovereign''s power to override Salic Law derive from inherent authority or from societal acceptance of the override as necessary for realm stability?',
    'Analysis of contemporaneous justifications for Pragmatic Sanctions: if overrides are framed as emergency necessities accepted by nobles and clergy, legitimacy is sociological; if framed as inherent sovereign prerogative, it is authoritative.',
    'If legitimacy is sociological, the constraint operates as conditional coordination dependent on elite consensus; if authoritative, the sovereign''s power to modify succession law is structurally greater, increasing extraction potential.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_legitimacy, empirical, 'Source of legitimacy for sovereign override of succession law').

omega_variable(
    ferrymen_guild_persistence,
    'Why does the Ossary Ferrymen''s Guild persist in its hereditary duty despite the diminishing functional link between ferry duty and royal succession?',
    'Investigation of guild records and social stigma data: if persistence is due to shame or exclusion from other livelihoods, it is internalized; if due to legal enforcement or economic dependence on guild privileges, it is structural.',
    'If persistence is internalized, the suppression experienced by the guild is higher than the structural measure suggests, as members carry the duty psychologically even if legally released.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ferrymen_guild_persistence, conceptual, 'Whether the Ossary Ferrymen''s Guild''s duty is structurally enforced or internalized').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mvic_d3, 500, 1500).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t500, salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 500, 0.3).
narrative_ontology:measurement(sali_tr_t750, salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 750, 0.35).
narrative_ontology:measurement(sali_tr_t1000, salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 1000, 0.4).
narrative_ontology:measurement(sali_tr_t1250, salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 1250, 0.42).
narrative_ontology:measurement(sali_tr_t1500, salic_prohibition__sovereign_override_reading__mvic_d3, theater_ratio, 1500, 0.45).

% Extraction over time
narrative_ontology:measurement(sali_be_t500, salic_prohibition__sovereign_override_reading__mvic_d3, base_extractiveness, 500, 0.2).
narrative_ontology:measurement(sali_be_t750, salic_prohibition__sovereign_override_reading__mvic_d3, base_extractiveness, 750, 0.25).
narrative_ontology:measurement(sali_be_t1000, salic_prohibition__sovereign_override_reading__mvic_d3, base_extractiveness, 1000, 0.3).
narrative_ontology:measurement(sali_be_t1250, salic_prohibition__sovereign_override_reading__mvic_d3, base_extractiveness, 1250, 0.33).
narrative_ontology:measurement(sali_be_t1500, salic_prohibition__sovereign_override_reading__mvic_d3, base_extractiveness, 1500, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t500, salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 500, 0.15).
narrative_ontology:measurement(sali_su_t750, salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 750, 0.18).
narrative_ontology:measurement(sali_su_t1000, salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 1000, 0.22).
narrative_ontology:measurement(sali_su_t1250, salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 1250, 0.24).
narrative_ontology:measurement(sali_su_t1500, salic_prohibition__sovereign_override_reading__mvic_d3, suppression_requirement, 1500, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
