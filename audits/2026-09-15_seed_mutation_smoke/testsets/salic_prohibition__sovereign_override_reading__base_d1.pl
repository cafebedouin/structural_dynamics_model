% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__base_d1, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__base_d1
 *   human_readable: Salic Prohibition as Sovereign-Override Positive Law
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   Salic Law, originating in Frankish custom, prohibited inheritance through
 *   the female line. Under the sovereign-override reading, it is understood
 *   as revocable positive law subject to sovereign legislative authority, not
 *   as an immutable divine or natural mandate. This reading permits female
 *   succession via acts like the Pragmatic Sanction, treats challengers to
 *   such overrides as rebels against legitimate authority, and frames
 *   defensive wars to protect dynastic continuity as legitimate exercises of
 *   sovereignty. The law functions primarily as a coordination device for
 *   dynastic stability, with extraction being minimal and largely incidental
 *   to its role in preventing succession conflict.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__base_d1, 0.3).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__base_d1, 0.1).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__base_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d1, extractiveness, 0.3).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d1, accessibility_collapse, 0.15).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__base_d1, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__base_d1, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__base_d1, "Salic Prohibition as Sovereign-Override Positive Law").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__base_d1, "political/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__base_d1, 'f98af6c7-aa19-475f-8562-8c9dbb7d0837').
narrative_ontology:cs_kernel_codification('f98af6c7-aa19-475f-8562-8c9dbb7d0837', formalized).
narrative_ontology:cs_authority_grounding('f98af6c7-aa19-475f-8562-8c9dbb7d0837', extraction).
narrative_ontology:cs_interpretation_layer_present('f98af6c7-aa19-475f-8562-8c9dbb7d0837').
narrative_ontology:cs_reading_relation('f98af6c7-aa19-475f-8562-8c9dbb7d0837', salic_prohibition__immutable_mandate_reading__base_d1, influences).
narrative_ontology:cs_reading_relation('f98af6c7-aa19-475f-8562-8c9dbb7d0837', salic_prohibition__cognatic_reversion_reading__base_d1, coexists_with).
narrative_ontology:cs_axiom('f98af6c7-aa19-475f-8562-8c9dbb7d0837', foundational, sovereign_legislative_supremacy).
narrative_ontology:cs_axiom_status(sovereign_legislative_supremacy, holdable).
narrative_ontology:cs_axiom_grounding('f98af6c7-aa19-475f-8562-8c9dbb7d0837', sovereign_legislative_supremacy, conventional).
narrative_ontology:cs_axiom('f98af6c7-aa19-475f-8562-8c9dbb7d0837', foundational, salic_law_as_revocable_positive_law).
narrative_ontology:cs_axiom_status(salic_law_as_revocable_positive_law, holdable).
narrative_ontology:cs_axiom_grounding('f98af6c7-aa19-475f-8562-8c9dbb7d0837', salic_law_as_revocable_positive_law, conventional).
narrative_ontology:cs_reference_frame('f98af6c7-aa19-475f-8562-8c9dbb7d0837', dynastic_custom_and_tradition).
narrative_ontology:cs_drift_state('f98af6c7-aa19-475f-8562-8c9dbb7d0837', absolute_monarchy_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('f98af6c7-aa19-475f-8562-8c9dbb7d0837', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__base_d1, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d1, dynastic_house).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d1, nobility).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__base_d1, realm_stability).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__base_d1, legitimist_faction).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__base_d1, reformist_faction).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__base_d1, male_line_primogenitur).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__base_d1, dynastic_continuity_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The ruling dynasty benefits from the Salic prohibition as it secures undisputed succession for male heirs, reducing internal conflict and external invasion risks tied to disputed inheritance. The house can invoke the law to reject female-line claims without needing to justify each case on merit.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, dynastic_house, beneficiary,
    institutional, generational, mobile, national).

% The nobility benefits from predictable succession that avoids civil wars over inheritance. Male-preference primogeniture provides a clear rule that minimizes succession crises and protects their estates from fracturing due to rival claims.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, nobility, beneficiary,
    organized, generational, mobile, national).

% Female-line claimants are structurally excluded from succession under Salic Law. They would argue for equal inheritance rights but are barred by the rule itself, which they experience as a fundamental limit on their political identity and dynastic aspirations. Exit requires rejecting the Salic framework entirely, which for many is tantamount to rejecting their own legitimacy within the realm.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, female_line_claimants, excluded,
    powerless, biographical, identity_locked, national).

% The sovereign holds the power to override Salic Law via legislative act (e.g., Pragmatic Sanction), thereby permitting female succession when politically expedient. This authority is not constrained by the law but uses it as a tool for managing succession, treating it as revocable positive law subject to sovereign will.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, sovereign_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Legitimists bear the cost of Salic Law's enforcement when it blocks their preferred female-line candidate. They accept the law as binding unless overridden by sovereign authority, and thus resist changes that would undermine its authority, even when those changes might benefit them in specific cases. Their exit is identity-locked because their political identity is tied to upholding the Salic rule as expressions of divine or traditional order.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, legitimist_faction, payer,
    moderate, biographical, identity_locked, national).

% Reformists bear intermittent costs when Salic Law blocks their preferred succession outcome, but they view the law as a mutable political tool rather than a sacred boundary. They agitate for change through legal or political channels and accept sovereign overrides as legitimate, so their exit is mobile — they can work within the system to alter the law without rejecting the state itself.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, reformist_faction, payer,
    moderate, biographical, mobile, national).

% Foreign powers are excluded from direct succession but seek to influence it to install client rulers. They benefit from Salic Law's clarity when it prevents unstable female-line successions that could invite intervention, but they also seek to override it via diplomacy or war when a female-line alliance serves their interests. Their exit is mobile as they can shift tactics between supporting or opposing the law based on real-time advantage.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, foreign_powers, excluded,
    organized, generational, mobile, continental).

% Scholars analyze Salic Law as a historical and legal phenomenon, debating its origins, scope, and legitimacy. They do not benefit from or bear costs of the rule itself but contribute to the interpretive framework that shapes how political actors understand and invoke it.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__base_d1, historical_scholars, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a clear, rule-based succession mechanism that prevents disputed inheritance and reduces the likelihood of civil war over royal succession.
% TRANSFER_FUNCTION: Transmits the expectation of male-line succession from the current ruler to the next generation, excluding female-line heirs unless overridden by sovereign authority.
% ABSENT_VOICES: Female-line claimants and their descendants are structurally absent from the succession conversation; they would argue for equal inheritance rights but are excluded by the very rule that defines their exclusion.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would default to cognatic principles, enabling female-line inheritance and altering the dynastic trajectories of European monarchies. This would trigger realignment of alliances, shift power toward houses with strong female-line claims, and increase the frequency of succession disputes as competing lineages press their claims.
% FOUNDING_PROBLEM: Early medieval Germanic societies lacked clear succession rules, leading to frequent fratricide, civil war, and external invasion when kings died without an undisputed heir.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chroniclers such as Gregory of Tours attest that succession crises were a persistent source of instability in Merovingian and Carolingian courts, and that the adoption of clear inheritance rules reduced such conflicts. Modern historians of medieval law confirm that Salic Law emerged as a response to this specific problem of succession violence.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__base_d1, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__base_d1, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__base_d1_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.3 at interval end) because Salic Law, as positive law, does not inherently transfer wealth or status from one group to another; its main function is coordinative. Suppression is low (0.1) because the constraint does not rely on coercion to persist — its force comes from habitual acceptance and legislative sovereignty, not active enforcement. Theater ratio is negligible (0.05) as there is little performative maintenance; the rule's persistence is due to its embeddedness in legal tradition and sovereign discretion, not theatrical compliance. The downward-sloping resistance (0.4) reflects declining reliance on the law as absolutist monarchies asserted unilateral succession rights, making the rule increasingly irrelevant to actual power dynamics.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats (dynastic house, nobility), Salic Law appears as a benign coordination tool that prevents destructive succession conflicts. From the excluded/payer seats (female-line claimants, legitimists), it appears as a binding constraint on political aspiration, albeit one that can be overridden by sovereign authority. The engine computes this divergence from the structural data — beneficiaries experience low effective extraction due to subsidy-like effects, while identity-locked targets experience higher effective extraction despite modest base extractiveness.
 *
 * DIRECTIONALITY LOGIC:
 *   The dynastic house and nobility are beneficiaries (low d) as they gain stability and predictability from male-line primogeniture. Female-line claimants and legitimists are excluded or pay costs (high d) due to identity-locked exit — their political identity is fused with accepting or rejecting the Salic framework. The sovereign authority is the agenda-setter with arbitrage exit (low d), able to override the law at will. Reformists bear intermittent costs but have mobile exit, working within the system to change the law. Foreign powers are excluded but can shift strategies, giving them mobile exit at the continental level.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition persists not because it solves an active coordination problem, but because of institutional inertia and the symbolic weight of tradition in monarchical systems. Its mandate has outlived its original function (preventing succession violence in early medieval Germanic societies), yet it remains in force due to habitual use, sovereign discretion, and its role as a legitimizing framework. This is classic mandatrophy: a constraint that once coordinated now endures through theatrical maintenance and identity-locked belief, not because it continues to solve the founding problem.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_legitimacy,
    'Does the sovereign''s authority to override Salic Law derive from inherent political power or from a higher constitutional or divine order that constrains even the sovereign?',
    'Historical analysis of sovereignty doctrines and coronation oaths: if oaths bind the sovereign to fundamental laws, override authority is derivative; if sovereignty is declared absolute, override authority is inherent.',
    'If override authority is inherent, Salic Law functions as pure coordination with sovereign discretion; if derivative, it retains extractive potential as a higher-order constraint on sovereign power.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_legitimacy, conceptual, 'The source of sovereign authority to override succession rules.').

omega_variable(
    salic_law_as_coord_device,
    'Is the primary function of Salic Law coordination (preventing succession conflict) or extraction (excluding female-line claimants to preserve male-line privilege)?',
    'Comparative historical analysis: successions governed by Salic Law vs. cognatic systems in terms of civil war frequency, external invasion, and dynastic stability metrics.',
    'If coordination is primary, the law is a rope with minimal extraction; if extraction is primary, it functions as a snare or tangled rope depending on enforceability and victim identification.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(salic_law_as_coord_device, empirical, 'Whether Salic Law''s main purpose is coordinative or extractive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__base_d1, 500, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t500, salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 500, 0.02).
narrative_ontology:measurement(sali_tr_t900, salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 900, 0.03).
narrative_ontology:measurement(sali_tr_t1300, salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 1300, 0.04).
narrative_ontology:measurement(sali_tr_t1600, salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 1600, 0.04).
narrative_ontology:measurement(sali_tr_t1800, salic_prohibition__sovereign_override_reading__base_d1, theater_ratio, 1800, 0.05).

% Extraction over time
narrative_ontology:measurement(sali_be_t500, salic_prohibition__sovereign_override_reading__base_d1, base_extractiveness, 500, 0.1).
narrative_ontology:measurement(sali_be_t900, salic_prohibition__sovereign_override_reading__base_d1, base_extractiveness, 900, 0.15).
narrative_ontology:measurement(sali_be_t1300, salic_prohibition__sovereign_override_reading__base_d1, base_extractiveness, 1300, 0.2).
narrative_ontology:measurement(sali_be_t1600, salic_prohibition__sovereign_override_reading__base_d1, base_extractiveness, 1600, 0.25).
narrative_ontology:measurement(sali_be_t1800, salic_prohibition__sovereign_override_reading__base_d1, base_extractiveness, 1800, 0.3).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__base_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
