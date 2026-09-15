% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mben_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mben_d2, []).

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
    narrative_ontology:coordination_type/2,
    narrative_ontology:boltzmann_floor_override/2,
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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mben_d2
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   This constraint story interprets the Salic prohibition on female
 *   succession as revocable positive law subject to sovereign legislative
 *   authority, rather than as immutable custom or divine mandate. The
 *   Vetterlein Custodial Trust benefits from the arrangement through managed
 *   succession-related revenues without bearing its costs, while dynastic
 *   claimants relying on female lines bear exclusion costs unless overridden
 *   by sovereign act. Feudal lords are excluded from direct succession but
 *   influence outcomes through military allegiance. Ecclesiastical
 *   authorities observe but do not enforce. The sovereign legislature holds
 *   agenda-setting power to modify the law via acts like the Pragmatic
 *   Sanction. The framing emphasizes legal flexibility and sovereign
 *   supremacy over fixed tradition.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mben_d2, 0.25).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mben_d2, 0.15).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mben_d2, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d2, extractiveness, 0.25).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d2, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d2, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d2, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d2, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mben_d2, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mben_d2, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mben_d2, "political/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mben_d2, '6dcf985c-975b-4e6b-99aa-b606a9d7f3ec').
narrative_ontology:cs_kernel_codification('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', fixed_text).
narrative_ontology:cs_authority_grounding('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', extraction).
narrative_ontology:cs_interpretation_layer_present('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec').
narrative_ontology:cs_reading_relation('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', foundational, sovereign_can_amend_succession_law).
narrative_ontology:cs_axiom_status(sovereign_can_amend_succession_law, holdable).
narrative_ontology:cs_axiom_grounding('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', sovereign_can_amend_succession_law, conventional).
narrative_ontology:cs_axiom('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', foundational, salic_prohibition_is_positive_not_natural_law).
narrative_ontology:cs_axiom_status(salic_prohibition_is_positive_not_natural_law, holdable).
narrative_ontology:cs_axiom_grounding('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', salic_prohibition_is_positive_not_natural_law, conventional).
narrative_ontology:cs_reference_frame('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', immutable_custom_framework).
narrative_ontology:cs_drift_state('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', post_pragmatic_sanction_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('6dcf985c-975b-4e6b-99aa-b606a9d7f3ec', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mben_d2, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mben_d2, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d2, dynastic_claimants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from the dynastic succession arrangement through managed landholdings and administrative fees; bears no direct costs of the constraint and can exit via financial liquidation or institutional dissociation.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d2, vetterlein_custodial_trust, beneficiary,
    organized, generational, arbitrage, continental).

% Assert succession claims through marriage or lineage; face exclusion if their claim relies on female-line inheritance not validated by sovereign sanction; exit options limited to armed rebellion or acquiescence.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d2, dynastic_claimants, payer,
    moderate, biographical, constrained, continental).

% Hold regional power and influence succession through military support; would prefer predictable inheritance rules but are constrained by sovereign prerogative to alter the law; exit via rebellion or defection to rival claimants.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d2, feudal_lords, excluded,
    organized, generational, constrained, continental).

% Provide religious legitimation for succession claims; comment on the morality of female rule and sovereign prerogative but do not enforce the constraint; maintain analytical distance from political enforcement.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d2, ecclesiastical_authorities, observer,
    institutional, generational, analytical, continental).

% Possesses authority to amend or suspend the Salic prohibition via legislative act (e.g., Pragmatic Sanction); sets the rules of succession and bears administrative costs of enforcement; can exit via abdication or loss of power.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d2, sovereign_legislature, agenda_setter,
    institutional, generational, arbitrage, continental).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, male-preference rule for dynastic inheritance, reducing ambiguity in moments of royal death.
% TRANSFER_FUNCTION: Moves the material and symbolic benefits of succession from potential female-line claimants to male-line dynasties or their appointed heirs, unless overridden by sovereign legislative act.
% ABSENT_VOICES: Female-line dynasts and their supporters are structurally excluded from succession unless validated by sovereign sanction; they would argue for equal inheritance rights but lack institutional power to enforce their claims.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would proceed via cognatic principles, enabling female-line inheritance and altering the balance of power among noble houses; the sovereign’s prerogative to override would become irrelevant, and dynastic stability would depend on acceptance of bilateral succession norms.
% FOUNDING_PROBLEM: Early Frankish succession was marked by violent partition among male heirs, weakening the realm and inviting external conquest; the Salic rule aimed to consolidate inheritance in a single male line to preserve territorial integrity.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary feudal records and chronicles from the 9th–10th centuries attest that the founding problem of fraternal conflict over partition is no longer live; later historians (e.g., Stubbs, Bachrach) confirm the obsolescence of the original fragmentation threat outside the benefiting parties.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mben_d2, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mben_d2, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mben_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mben_d2, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mben_d2, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mben_d2_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__mben_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because the constraint primarily coordinates succession and only incidentally excludes female lines, with override mechanisms reducing harm. Suppression is low (0.15) as compliance stems from habit and institutional inertia rather than coercion; exit is constrained but not fully blocked. Theater ratio (0.30) reflects performative elements in succession rituals and legitimation discourses that exceed strict functional need. Measurements show gradual increase over the medieval period as sovereign assertions of override power became more frequent and institutionalized.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign’s seat, the constraint is a flexible tool for dynastic management; from excluded female-line claimants, it is a barrier to legitimacy removable only by sovereign favor. The engine computes this divergence from declared beneficiaries, victims, and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust and sovereign legislature are structural beneficiaries (low directionality: constraint subsidizes their interests). Dynastic claimants using female-line arguments are targets (high directionality: bear costs of exclusion). Feudal lords are excluded stakeholders with constrained exit but no direct costs or benefits. Ecclesiastical authorities are analytical observers with no stake in the outcome.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition as sovereign-positive law avoids mislabeling coordination as extraction because it acknowledges the constraint’s genuine function in preventing succession conflict while recognizing its asymmetrical impact. It is not a snare because override mechanisms exist and suppression is low; not a piton because the coordination function remains active and not purely theatrical. It is classified as Rope due to net beneficiary status and minimal coercive overhead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_vary,
    'Does the sovereign’s authority to override the Salic prohibition reflect genuine legislative supremacy or merely episodic concession during succession crises?',
    'Analysis of frequency and durability of override acts: if overrides are routine and survive succession, they indicate legislative supremacy; if rare and reversed, they suggest episodic concession.',
    'If overrides reflect genuine supremacy, the constraint coordinates with flexible oversight; if merely episodic, it functions as a soft snare where exclusion persists absent sovereign favor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_vary, empirical, 'Nature of sovereign override authority in succession law').

omega_variable(
    beneficiary_detachment,
    'Is the Vetterlein Custodial Trust a true beneficiary collecting surplus without cost, or does it bear hidden administrative or legitimacy costs tied to the constraint’s operation?',
    'Financial audits of the Trust’s succession-related income versus expenditures on estate management, legal defense, and political lobbying.',
    'If hidden costs exist, the beneficiary/victim binary is oversimplified and the constraint may extract more than modeled; if costs are truly absent, the Trust’s position as net beneficiary holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_detachment, empirical, 'Whether the Vetterlein Custodial Trust bears offsetting costs from the constraint').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mben_d2, 500, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t500, salic_prohibition__sovereign_override_reading__mben_d2, theater_ratio, 500, 0.1).
narrative_ontology:measurement(sali_tr_t900, salic_prohibition__sovereign_override_reading__mben_d2, theater_ratio, 900, 0.18).
narrative_ontology:measurement(sali_tr_t1300, salic_prohibition__sovereign_override_reading__mben_d2, theater_ratio, 1300, 0.24).
narrative_ontology:measurement(sali_tr_t1800, salic_prohibition__sovereign_override_reading__mben_d2, theater_ratio, 1800, 0.3).

% Extraction over time
narrative_ontology:measurement(sali_be_t500, salic_prohibition__sovereign_override_reading__mben_d2, base_extractiveness, 500, 0.1).
narrative_ontology:measurement(sali_be_t900, salic_prohibition__sovereign_override_reading__mben_d2, base_extractiveness, 900, 0.15).
narrative_ontology:measurement(sali_be_t1300, salic_prohibition__sovereign_override_reading__mben_d2, base_extractiveness, 1300, 0.2).
narrative_ontology:measurement(sali_be_t1800, salic_prohibition__sovereign_override_reading__mben_d2, base_extractiveness, 1800, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t500, salic_prohibition__sovereign_override_reading__mben_d2, suppression_requirement, 500, 0.05).
narrative_ontology:measurement(sali_su_t900, salic_prohibition__sovereign_override_reading__mben_d2, suppression_requirement, 900, 0.08).
narrative_ontology:measurement(sali_su_t1300, salic_prohibition__sovereign_override_reading__mben_d2, suppression_requirement, 1300, 0.12).
narrative_ontology:measurement(sali_su_t1800, salic_prohibition__sovereign_override_reading__mben_d2, suppression_requirement, 1800, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(salic_prohibition__sovereign_override_reading__mben_d2, identity_coordination).
narrative_ontology:boltzmann_floor_override(salic_prohibition__sovereign_override_reading__mben_d2, 0.08).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
