% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__msun_d1, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__msun_d1
 *   human_readable: Salic Prohibition as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: constitutional_law/political_history
 *
 * SUMMARY:
 *   This constraint story models the Salic prohibition as revocable positive
 *   law subject to sovereign legislative authority — a reading in which the
 *   rule is not natural or divine law but a human-made instrument of dynastic
 *   governance, retainable, modifiable, or abrogable by the sovereign. The
 *   kernel of Salic Law is contested: one reading treats it as immutable
 *   mandate (immutable_mandate_reading), another as a Frankish anachronism
 *   misapplied beyond its origin (cognatic_reversion_reading). This reading
 *   holds that the sovereign may override the prohibition via legislative act
 *   (e.g., Pragmatic Sanction) to permit female succession when dynastic
 *   continuity is at risk, framing challengers as rebels and defensive war as
 *   legitimate to protect the ordained line.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__msun_d1, 0.42).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__msun_d1, 0.55).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__msun_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d1, extractiveness, 0.42).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d1, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d1, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d1, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__msun_d1, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__msun_d1, "Salic Prohibition as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__msun_d1, "constitutional_law/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__msun_d1).
narrative_ontology:has_sunset_clause(salic_prohibition__sovereign_override_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__msun_d1, '034c03d3-4754-4b23-ae0e-bc8ffb08b71c').
narrative_ontology:cs_kernel_codification('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', formalized).
narrative_ontology:cs_authority_grounding('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', extraction).
narrative_ontology:cs_interpretation_layer_present('034c03d3-4754-4b23-ae0e-bc8ffb08b71c').
narrative_ontology:cs_reading_relation('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', foundational, sovereign_can_override_salic_law).
narrative_ontology:cs_axiom_status(sovereign_can_override_salic_law, holdable).
narrative_ontology:cs_axiom_grounding('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', sovereign_can_override_salic_law, conventional).
narrative_ontology:cs_axiom('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', foundational, dynastic_continuity_justifies_succession_override).
narrative_ontology:cs_axiom_status(dynastic_continuity_justifies_succession_override, holdable).
narrative_ontology:cs_axiom_grounding('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', dynastic_continuity_justifies_succession_override, deontological).
narrative_ontology:cs_created_at('034c03d3-4754-4b23-ae0e-bc8ffb08b71c', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__msun_d1, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d1, male_line_dynasts).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d1, sovereign_legislative_authority).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__msun_d1, excluded_female_heirs).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d1, male_preference_in_succession).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d1, sovereign_prerogative_in_dynastic_matters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Benefit from the presumption of male-line succession, which excludes female heirs and consolidates inheritance within agnatic branches. Their position depends on the constraint's operation but they do not administer it.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d1, male_line_dynasts, beneficiary,
    powerful, generational, constrained, national).

% Possesses the authority to modify or suspend the Salic prohibition via legislative act (e.g., Pragmatic Sanction). Administers the constraint and can alter its application to permit female succession when dynastic continuity is threatened.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d1, sovereign_legislative_authority, agenda_setter,
    institutional, generational, constrained, national).

% Are barred from succession by the Salic rule despite proximity in bloodline. Their exclusion is a structural cost they bear, and their identity as potential heirs is fused with the dynastic line, making exit from the role unthinkable without renunciation of self-concept.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d1, excluded_female_heirs, payer,
    powerless, biographical, identity_locked, national).

% Support the principle of dynastic continuity but debate the means: some uphold Salic Law as traditional, others accept sovereign override as necessary for stability. They do not bear costs or collect gains directly but influence legitimacy.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d1, dynastic_loyalists, observer,
    organized, generational, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes and civil war by establishing a clear, predictable rule for inheritance that all parties accept as binding unless overridden by sovereign authority.
% TRANSFER_FUNCTION: Moves the right of succession from female-line heirs to male-line heirs, unless the sovereign exercises legislative authority to permit female succession via a Pragmatic Sanction or similar instrument.
% ABSENT_VOICES: Excluded female heirs and their supporters would object if present; they argue the rule is unjust and based on archaic gender norms, but are structurally excluded from the succession process and often lack institutional platforms to challenge it effectively.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would revert to proximity of bloodline regardless of gender, enabling female-headed dynasties and altering the historical trajectory of European monarchies; loyalists would see this as a restoration of natural order, while traditionalists would view it as destabilizing innovation.
% FOUNDING_PROBLEM: Early Frankish kingdoms faced repeated succession crises, civil wars, and partition of territory due to lack of clear inheritance rules, threatening dynastic and state continuity.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles (e.g., Gregory of Tours) document the violent succession conflicts among Frankish heirs prior to the consolidation of Salic Rule; later imperial diplomas and legal commentaries confirm the rule was adopted to prevent such fragmentation.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__msun_d1, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__msun_d1, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__msun_d1_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the constraint excludes female heirs from succession, imposing a structural cost, but allows for sovereign override, which mitigates permanence of exclusion. Suppression is higher (0.55) because the rule depends on active enforcement to exclude female lines and deter challenges, though override mechanisms reduce coercive pressure. Theater ratio is low (0.25) because the coordination function (preventing succession conflict) remains substantively present, and override provisions are genuine tools of governance, not mere pretense. Accessibility collapse is high (0.70) because understanding the rule reveals that female-line succession is structurally barred absent sovereign intervention, collapsing alternative inheritance paths. Resistance is moderate (0.40) because excluded heirs and sympathizers may resist, but the availability of sovereign override provides a legitimate outlet, reducing the incentive for illegitimate challenge.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary (male-line dynasts) experiences the constraint as a stabilizing tradition that secures their position; the victim (excluded female heirs) experiences it as an unjust barrier to their legitimate aspirations, mitigated only by the uncertain prospect of sovereign override; the agenda_setter (sovereign) experiences it as a tool of dynastic management — valuable for preventing conflict but requiring active judgment to deploy override mechanisms when necessary. These divergent experiences arise from structural roles, not subjective bias.
 *
 * DIRECTIONALITY LOGIC:
 *   Male-line dynasts are beneficiaries (low d): they gain from the presumption of male-line preference without administering the rule. Sovereign legislative authority is the agenda_setter: it holds power to modify the constraint and bears responsibility for its administration, placing it in a coordinative role with moderate directionality. Excluded female heirs are victims (high d): they bear the cost of exclusion, are powerless to change the rule unilaterally, and are identity-locked to the role of potential heir, making exit from this self-concept psychologically and socially fraught. The engine computes directionality from these declarations: beneficiaries derive low d (subsidy/low extraction), victims derive high d (high extraction), and the agenda_setter sits near symmetric due to its dual role in coordination and administration.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction (snare) because it provides genuine coordination: preventing succession disputes and civil war through clear rules. It avoids pure coordination (rope) because the exclusion of female heirs constitutes asymmetric extraction — someone is coordinated (male-line heirs, sovereign) and someone pays through the same structure (excluded female heirs). It requires active enforcement to maintain the exclusion and deter challenges, satisfying the Tangled Rope gate. The sunset clause (expiry 2031) confirms its status as positive law, not natural law, and the sovereign override mechanism allows for adaptation, reducing the risk of mandatrophy. If the override power were absent, the constraint might degrade into a piton; as structured, it remains a functional, if contested, instrument of dynastic governance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_legitimacy,
    'Is the sovereign''s authority to override the Salic prohibition a legitimate exercise of power or an extra-constitutional usurpation that undermines the rule of law?',
    'Historical analysis of override instances (e.g., Pragmatic Sanction of 1713): whether they followed established legislative forms, were accepted by key estates, and contributed to long-term dynastic stability.',
    'If legitimate, the constraint functions as a coordinated instrument of governance with built-in adaptability; if illegitimate, it operates as a snare where extraction is justified by a false pretense of authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_legitimacy, empirical, 'Whether sovereign override of Salic Law is a valid legal mechanism or a pretense for extraction.').

omega_variable(
    identity_locked_female_heirs,
    'Are excluded female heirs identity-locked to the role of potential successor, or could they reconcile to alternative roles within the dynastic structure (e.g., regent, consort, aristocrat)?',
    'Biographical study of historical female figures excluded by Salic Law: whether they pursued succession claims to the end, accepted alternative positions with dignity, or experienced psychological distress from the role foreclosure.',
    'If identity-locked, their suffering is profound and exit is psychologically costly, increasing effective extraction; if reconcilable, the constraint''s cost is lower and more akin to displaced ambition than existential loss.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(identity_locked_female_heirs, empirical, 'Whether the exclusion of female heirs creates identity-locked victims with no viable exit from the heir self-concept.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__msun_d1, 0, 1).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d1_tr_t0, salic_prohibition__sovereign_override_reading__msun_d1, theater_ratio, 0, 0.25).

% Extraction over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d1_be_t0, salic_prohibition__sovereign_override_reading__msun_d1, base_extractiveness, 0, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__msun_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
