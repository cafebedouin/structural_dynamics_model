% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mvic_d2, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: salic_prohibition__sovereign_override_reading__mvic_d2
 *   human_readable: Salic Law as revocable positive law subject to sovereign legislative authority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Salic Law originated as a Frankish custom restricting inheritance to male
 *   agnates, later codified and applied to succession in various European
 *   monarchies. This reading treats it as revocable positive law subject to
 *   sovereign legislative authority, meaning the monarch can override it via
 *   statute (e.g., Pragmatic Sanction) to permit female succession when
 *   dynastic continuity is at stake. The constraint coordinates by preventing
 *   succession disputes through a default rule, but extracts via exclusion of
 *   female lines and imposition of residual obligations (e.g., on the Ossary
 *   Ferrymen's Guild). The sovereign's override power creates a beneficiary
 *   role for the reigning monarch and male-line heirs, while female claimants
 *   remain excluded and identity-locked due to dependence on sovereign favor.
 *   The Ossary Ferrymen's Guild bears costs without benefits, reflecting
 *   historical implementation remnants.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mvic_d2, 0.42).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mvic_d2, 0.35).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mvic_d2, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d2, extractiveness, 0.42).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d2, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d2, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mvic_d2, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mvic_d2, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mvic_d2, "Salic Law as revocable positive law subject to sovereign legislative authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mvic_d2, "political/historical").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mvic_d2, 'bc09dfe1-894c-468b-ae07-886041175e54').
narrative_ontology:cs_kernel_codification('bc09dfe1-894c-468b-ae07-886041175e54', formalized).
narrative_ontology:cs_authority_grounding('bc09dfe1-894c-468b-ae07-886041175e54', extraction).
narrative_ontology:cs_interpretation_layer_present('bc09dfe1-894c-468b-ae07-886041175e54').
narrative_ontology:cs_reading_relation('bc09dfe1-894c-468b-ae07-886041175e54', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('bc09dfe1-894c-468b-ae07-886041175e54', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('bc09dfe1-894c-468b-ae07-886041175e54', foundational, sovereign_legislative_override).
narrative_ontology:cs_axiom_status(sovereign_legislative_override, holdable).
narrative_ontology:cs_axiom_grounding('bc09dfe1-894c-468b-ae07-886041175e54', sovereign_legislative_override, conventional).
narrative_ontology:cs_axiom('bc09dfe1-894c-468b-ae07-886041175e54', secondary, dynastic_continuity_via_override).
narrative_ontology:cs_axiom_status(dynastic_continuity_via_override, holdable).
narrative_ontology:cs_axiom_grounding('bc09dfe1-894c-468b-ae07-886041175e54', dynastic_continuity_via_override, instrumental).
narrative_ontology:cs_created_at('bc09dfe1-894c-468b-ae07-886041175e54', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mvic_d2, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d2, male_line_heirs).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mvic_d2, reigning_monarch).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mvic_d2, dynastic_rivals).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mvic_d2, agnatic_succession_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Inherit the throne by default under Salic Law unless the sovereign exercises override power; their position is secure absent sovereign intervention but vulnerable to legislative acts that permit female succession.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, male_line_heirs, beneficiary,
    powerful, generational, mobile, continental).

% Possesses the authority to override Salic Law via legislative act (e.g., Pragmatic Sanction) to permit female succession; exercises this power to secure dynastic continuity but faces political risk when doing so.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, reigning_monarch, agenda_setter,
    institutional, biographical, constrained, continental).

% Barred from succession by Salic Law unless the sovereign overrides it; their claim to the throne depends entirely on the monarch's discretionary legislative act, creating dependency on sovereign favor.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, female_claimants, excluded,
    powerless, generational, identity_locked, continental).

% Bears the arrangement's costs through inherited obligations tied to Salic Law's historical implementation; receives none of the benefits and cannot exit the obligation due to guild-bound status and territorial immobility.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% Challenge successions they deem illegitimate (e.g., female successions via override), bearing costs of rebellion and war; benefit only if they succeed in installing a preferred heir.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, dynastic_rivals, payer,
    organized, generational, constrained, continental).

% Enacts or rejects sovereign override acts (e.g., Pragmatic Sanction); mediates between monarch and realm, bearing costs of political negotiation and instability when overrides are contested.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, legislative_assembly, agenda_setter,
    organized, biographical, mobile, national).

% Study Salic Law's origin, evolution, and application across polities; provide analysis but do not bear costs or collect benefits from its operation.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mvic_d2, historical_scholars, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, neutral rule of male-line inheritance that requires no ongoing adjudication.
% TRANSFER_FUNCTION: Moves the expectation of succession from potential female claimants to male-line heirs, unless overridden by sovereign legislative act.
% ABSENT_VOICES: Female claimants and their supporters would object if present; they are excluded from succession councils and inheritance debates by the law's terms.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would default to cognatic or proximity-based rules, enabling female lines to inherit and altering dynastic outcomes across European history; claimants previously barred would advance, and override mechanisms would become obsolete.
% FOUNDING_PROBLEM: Early Frankish kingdoms lacked a clear succession rule, leading to frequent fratricidal conflict and partition of the realm upon a king's death.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles (e.g., Fredegar) attest that succession disputes were common and destructive under partible inheritance; later Roman law influence and canon law provided alternative models but were not adopted, confirming the problem's historical reality.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mvic_d2, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mvic_d2, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mvic_d2_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42 at interval end) because the constraint primarily coordinates succession but excludes female lines and imposes residual burdens; suppression is lower (0.35) as persistence relies more on institutional acceptance than coercion, though override acts require political theater. Theater ratio is low (0.18) because the core coordination function is genuine, with limited performative enforcement. Measurements show gradual increase in extractiveness over time as override acts became more frequent and succession politics more complex, but the constraint never became highly extractive due to the sovereign's discretionary override power.
 *
 * PERSPECTIVAL GAP:
 *   From the monarch's perspective, Salic Law is a tool for dynastic management they can override; from female claimants' perspective, it is a barrier they cannot surmount without sovereign favor; from the Ossary Ferrymen's Guild, it is a burden with no benefit. These divergent experiences arise from structural differences in exit options and power, not from mislabeling—the engine computes per-seat classifications from this data.
 *
 * DIRECTIONALITY LOGIC:
 *   The reigning monarch and male-line heirs are beneficiaries (low d): the monarch gains flexibility to secure dynastic continuity, and heirs benefit from default inheritance unless overridden. Female claimants are excluded and identity-locked (high d): they cannot inherit without sovereign override, making their fate dependent on the monarch's discretion. The Ossary Ferrymen's Guild is trapped (high d): they bear historical costs with no exit. Dynastic rivals are constrained payers (moderate-high d): they bear rebellion costs but can benefit if successful. The legislative assembly has mobile exit, able to engage or disengage from override politics.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved mandatrophy because it continues to coordinate succession disputes in theory, though in practice override acts have altered its function. The founding problem (preventing succession conflict) is dead—later systems developed other mechanisms—but the constraint persists due to institutional inertia and ceremonial use, making it a candidate for piton classification if coordination further atrophies. However, the sovereign override power maintains a residual coordination function, keeping it in the rope range for now.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_discretion,
    'How frequently and under what conditions do sovereigns actually exercise override power to permit female succession, and is this discretion constrained by norms or law?',
    'Historical analysis of override acts (e.g., Pragmatic Sanction of 1713) correlated with succession crises, dynastic extinction risks, and contemporary political opposition.',
    'If override power is exercised routinely and with low constraint, the constraint leans toward rope; if rarely and only under extreme duress, it approaches snare due to systematic exclusion of female lines.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_discretion, empirical, 'The frequency and conditionality of sovereign override acts under Salic Law.').

omega_variable(
    ossary_ferrymen_burden_origin,
    'What is the origin of the Ossary Ferrymen''s Guild''s obligation under Salic Law, and does it represent a historical implementation remnant or an active extraction mechanism?',
    'Archival research into guild charters, toll records, and succession-related expenditures in regions where Salic Law was applied, comparing pre- and post-succession-reform periods.',
    'If the burden is a dormant historical remnant with no active enforcement, it contributes to theater_ratio; if actively maintained as a cost-bearing obligation, it increases suppression and extractiveness for that group.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ossary_ferrymen_burden_origin, empirical, 'Whether the Ossary Ferrymen''s Guild''s obligation is a live cost or historical remnant.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mvic_d2, 500, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t500, salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 500, 0.05).
narrative_ontology:measurement(sali_tr_t900, salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 900, 0.08).
narrative_ontology:measurement(sali_tr_t1300, salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 1300, 0.12).
narrative_ontology:measurement(sali_tr_t1600, salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 1600, 0.15).
narrative_ontology:measurement(sali_tr_t1800, salic_prohibition__sovereign_override_reading__mvic_d2, theater_ratio, 1800, 0.18).

% Extraction over time
narrative_ontology:measurement(sali_be_t500, salic_prohibition__sovereign_override_reading__mvic_d2, base_extractiveness, 500, 0.15).
narrative_ontology:measurement(sali_be_t900, salic_prohibition__sovereign_override_reading__mvic_d2, base_extractiveness, 900, 0.25).
narrative_ontology:measurement(sali_be_t1300, salic_prohibition__sovereign_override_reading__mvic_d2, base_extractiveness, 1300, 0.35).
narrative_ontology:measurement(sali_be_t1600, salic_prohibition__sovereign_override_reading__mvic_d2, base_extractiveness, 1600, 0.4).
narrative_ontology:measurement(sali_be_t1800, salic_prohibition__sovereign_override_reading__mvic_d2, base_extractiveness, 1800, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__mvic_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
