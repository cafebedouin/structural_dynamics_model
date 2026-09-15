% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__base_d3, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__base_d3
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: constitutional_law/political_history
 *
 * SUMMARY:
 *   Salic Law, as interpreted under the sovereign_override_reading, is a
 *   revocable rule of positive law that defaults to excluding females from
 *   succession but permits the sovereign to override this default via
 *   legislative act (e.g., Pragmatic Sanction). The constraint functions as a
 *   coordination device by providing a clear succession rule, but enables
 *   extraction through the sovereign's power to suspend the rule for
 *   political advantage, creating asymmetric outcomes where male-line heirs
 *   benefit by default, female heirs are excluded unless the sovereign acts,
 *   and the sovereign gains discretion over succession at the cost of
 *   legitimacy risks when overriding. The theater_ratio reflects the
 *   performative aspect of invoking sovereign authority to justify
 *   exceptions, while the suppression metric reflects the structural weight
 *   of the default exclusion and the enforcement of loyalist opposition to
 *   challenges.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__base_d3, 0.4).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__base_d3, 0.6).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__base_d3, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d3, extractiveness, 0.4).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d3, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d3, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__base_d3, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__base_d3, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__base_d3, "constitutional_law/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__base_d3, '696f437a-4035-4768-96f8-107c7f49f3d0').
narrative_ontology:cs_kernel_codification('696f437a-4035-4768-96f8-107c7f49f3d0', fixed_text).
narrative_ontology:cs_authority_grounding('696f437a-4035-4768-96f8-107c7f49f3d0', extraction).
narrative_ontology:cs_interpretation_layer_present('696f437a-4035-4768-96f8-107c7f49f3d0').
narrative_ontology:cs_reading_relation('696f437a-4035-4768-96f8-107c7f49f3d0', salic_prohibition__immutable_mandate_reading__base_d3, influences).
narrative_ontology:cs_reading_relation('696f437a-4035-4768-96f8-107c7f49f3d0', salic_prohibition__cognatic_reversion_reading__base_d3, forecloses).
narrative_ontology:cs_axiom('696f437a-4035-4768-96f8-107c7f49f3d0', foundational, sovereign_legislative_supremacy_over_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_legislative_supremacy_over_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('696f437a-4035-4768-96f8-107c7f49f3d0', sovereign_legislative_supremacy_over_succession_rules, conventional).
narrative_ontology:cs_axiom('696f437a-4035-4768-96f8-107c7f49f3d0', foundational, dynastic_continuity_requires_adaptive_succession_mechanisms).
narrative_ontology:cs_axiom_status(dynastic_continuity_requires_adaptive_succession_mechanisms, holdable).
narrative_ontology:cs_axiom_grounding('696f437a-4035-4768-96f8-107c7f49f3d0', dynastic_continuity_requires_adaptive_succession_mechanisms, instrumental).
narrative_ontology:cs_created_at('696f437a-4035-4768-96f8-107c7f49f3d0', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__base_d3, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d3, dynastic_heirs_male_line).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d3, sovereign_authority).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__base_d3, female_heirs_excluded_by_default).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__base_d3, patrilineal_dynastic_continuity).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__base_d3, male_preference_primogeniture).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Inherit the throne by default under Salic Law; benefit from automatic succession rights without needing sovereign intervention, though their position depends on the sovereign's continued recognition of the law.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d3, dynastic_heirs_male_line, beneficiary,
    powerful, generational, constrained, national).

% Possesses the legislative power to override Salic Law via sovereign act (e.g., Pragmatic Sanction), enabling female succession; extracts political stability and dynastic continuity by selectively suspending the prohibition; bears the risk of legitimacy challenges when overriding.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d3, sovereign_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Barred from succession by default under Salic Law; must rely on exceptional sovereign intervention to inherit, which is politically costly and rare; experience exclusion as a structural feature of the dynastic order unless the sovereign acts to include them.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d3, female_heirs_excluded_by_default, payer,
    powerless, biographical, identity_locked, national).

% Challenge the sovereign's interpretation or override of Salic Law, claiming either strict adherence or alternative succession rules; excluded from legitimate succession unless they prevail in conflict or gain recognition; their claims are treated as rebellious against legitimate authority.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d3, dynastic_pretenders, excluded,
    moderate, biographical, trapped, national).

% Uphold Salic Law as the legitimate framework for succession, viewing sovereign overrides as temporary and exceptional; defend dynastic continuity against pretenders and support the sovereign only when acting within or minimally deviating from the Salic framework.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d3, dynastic_loyalists, observer,
    organized, generational, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession crises by establishing a clear, rule-based default for dynastic inheritance, reducing ambiguity in royal succession.
% TRANSFER_FUNCTION: Moves the default right of succession from female heirs to male-line heirs, with the sovereign retaining the power to reallocate succession rights via legislative act.
% ABSENT_VOICES: Female heirs and their supporters would object to the default exclusion and advocate for cognatic succession, but are structurally excluded from the succession process unless the sovereign intervenes.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would default to cognatic principles or become entirely contingent on sovereign designation, leading to increased succession disputes, fragmentation of dynastic claims, and potential civil wars over inheritance.
% FOUNDING_PROBLEM: Early Frankish succession was marked by violent partition among male heirs, leading to territorial fragmentation and weakened royal authority; the Salic prohibition on female succession was introduced to preserve the integrity of the royal demesne.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers such as Gregory of Tours attest that the Salic Law was instituted to prevent the division of the kingdom through equal inheritance, a problem observed in the Merovingian era; modern historians of medieval politics outside the dynastic legitimist tradition confirm this functional interpretation.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__base_d3, 0.4, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__base_d3_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.4) because the constraint enables the sovereign to extract political stability and dynastic continuity by selectively permitting female succession, but does not inherently transfer wealth or power in a continuous flow; suppression is higher (0.6) because the default exclusion of females is structurally embedded and requires active defense against challenges from pretenders and loyalists who view overrides as illegitimate; theater_ratio is elevated (0.55) because the constraint's operation often involves theatrical invocations of sovereign authority to legitimize exceptions, particularly in periods of dynastic uncertainty. Measurements show gradual increases in extractiveness and theater ratio over time as sovereign overrides became more frequent and institutionally normalized, while suppression rose slowly as the default rule faced increasing challenges from cognatic claims.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign's perspective, the constraint is a flexible tool for managing succession and preventing crisis; from the male-line heirs' perspective, it is a beneficial coordination mechanism securing their inheritance; from the excluded female heirs' perspective, it is an identity-locked barrier to sovereignty that only yields to exceptional sovereign favor; from the loyalists' perspective, it is a legitimate bulwark against fragmentation that must be defended against both pretenders and sovereign overreach.
 *
 * DIRECTIONALITY LOGIC:
 *   The sovereign_authority is the agenda_setter with arbitrage exit, positioning it near the beneficiary end of directionality (d ≈ 0.2) due to its power to override the constraint and benefit from selective suspensions; dynastic_heirs_male_line are beneficiaries with constrained exit (d ≈ 0.4) as they benefit by default but depend on sovereign non-interference; female_heirs_excluded_by_default are payer targets with identity_locked exit (d ≈ 0.9) as their exclusion is tied to structural identity within the dynastic order and exit requires sovereign intervention, which is rare and costly; dynastic_pretenders are excluded with trapped exit (d ≈ 0.7) as their challenges are framed as rebellions against legitimate authority; dynastic_loyalists are observers with constrained exit (d ≈ 0.5) as they uphold the law as legitimate but lack power to enforce it unilaterally.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction classification because it provides a genuine coordination function: a clear default rule that prevents succession disputes in the absence of sovereign action. It is not a snare because the sovereign's override power is not inherently extractive—it serves the function of enabling adaptive succession when needed. It is not a pure rope because the default rule systematically excludes female heirs, creating asymmetric extraction that requires active enforcement to maintain. The classificatory outcome as Tangled Rope is structurally sound: coordination (default rule) and extraction (sovereign override enabling selective inclusion/exclusion) coexist within the same structure, and the constraint persists only through active enforcement of the default and defense against challenges to overrides.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_discretion_legitimacy,
    'Does the sovereign''s power to override Salic Law strengthen or weaken the long-term legitimacy of the dynastic order?',
    'Historical analysis of succession stability and conflict frequency in periods with frequent sovereign overrides versus periods of strict adherence.',
    'If frequent overrides correlate with increased succession conflict and diminished dynastic prestige, the constraint leans toward snare-like behavior; if overrides correlate with stable transitions and preserved legitimacy, it supports the tangled_rope classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_discretion_legitimacy, empirical, 'Whether sovereign discretion over Salic Law enhances or undermines dynastic legitimacy.').

omega_variable(
    default_rule_naturalness,
    'Is the default exclusion of females under Salic Law a coherent coordination principle or a historically contingent artifact with no intrinsic functional value?',
    'Comparative study of succession practices in cultures with and without Salic-like rules, measuring outcomes in terms of territorial stability, conflict frequency, and dynastic longevity.',
    'If the default rule shows no measurable coordination benefit across contexts, it supports a snare classification; if it consistently reduces succession conflict, it supports the coordination component of the tangled_rope claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(default_rule_naturalness, conceptual, 'Whether the Salic default rule has intrinsic coordination value beyond historical contingency.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__base_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t0, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 0, 0.4).
narrative_ontology:measurement(sali_tr_t10, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 10, 0.42).
narrative_ontology:measurement(sali_tr_t20, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 20, 0.45).
narrative_ontology:measurement(sali_tr_t30, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 30, 0.5).
narrative_ontology:measurement(sali_tr_t40, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 40, 0.52).
narrative_ontology:measurement(sali_tr_t50, salic_prohibition__sovereign_override_reading__base_d3, theater_ratio, 50, 0.55).

% Extraction over time
narrative_ontology:measurement(sali_be_t0, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(sali_be_t10, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 10, 0.3).
narrative_ontology:measurement(sali_be_t20, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(sali_be_t30, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 30, 0.38).
narrative_ontology:measurement(sali_be_t40, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 40, 0.4).
narrative_ontology:measurement(sali_be_t50, salic_prohibition__sovereign_override_reading__base_d3, base_extractiveness, 50, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t0, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(sali_su_t10, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(sali_su_t20, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(sali_su_t30, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 30, 0.57).
narrative_ontology:measurement(sali_su_t40, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 40, 0.59).
narrative_ontology:measurement(sali_su_t50, salic_prohibition__sovereign_override_reading__base_d3, suppression_requirement, 50, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
