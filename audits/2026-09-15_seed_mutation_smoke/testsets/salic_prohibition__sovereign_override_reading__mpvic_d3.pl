% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [RESOLVED MANDATROPHY]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mpvic_d3, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mpvic_d3
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: political/historical
 *
 * SUMMARY:
 *   Under the sovereign_override_reading, Salic Law is not a fixed natural or
 *   divine mandate but a revocable rule of positive law subject to the
 *   legislative authority of the sovereign. The sovereign may issue a
 *   pragmatic sanction to override the prohibition, permitting female
 *   succession or altering the line of inheritance. This reading views the
 *   Salic rule as a coordination device that prevents succession
 *   fragmentation, but one that enables asymmetric extraction: the sovereign
 *   and direct heir line benefit from the concentration of succession rights,
 *   while cadet branches bear the costs of exclusion with no compensatory
 *   benefits. The cadet branches are identity_locked, as their noble identity
 *   and political aspirations are fused with the dynastic claim, making exit
 *   from the constraint unthinkable without renunciation of status.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d3, 0.68).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mpvic_d3, 0.52).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mpvic_d3, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d3, extractiveness, 0.68).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d3, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d3, resistance, 0.33).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mpvic_d3, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mpvic_d3, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mpvic_d3, "political/historical").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__mpvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mpvic_d3, 'b7f378a5-bc79-49cf-973a-132a06fa3d59').
narrative_ontology:cs_kernel_codification('b7f378a5-bc79-49cf-973a-132a06fa3d59', fixed_text).
narrative_ontology:cs_authority_grounding('b7f378a5-bc79-49cf-973a-132a06fa3d59', extraction).
narrative_ontology:cs_interpretation_layer_present('b7f378a5-bc79-49cf-973a-132a06fa3d59').
narrative_ontology:cs_reading_relation('b7f378a5-bc79-49cf-973a-132a06fa3d59', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('b7f378a5-bc79-49cf-973a-132a06fa3d59', salic_prohibition__cognatic_reversion_reading, coexists_with).
narrative_ontology:cs_axiom('b7f378a5-bc79-49cf-973a-132a06fa3d59', foundational, sovereign_legislative_prerogative_over_succession).
narrative_ontology:cs_axiom_status(sovereign_legislative_prerogative_over_succession, holdable).
narrative_ontology:cs_axiom_grounding('b7f378a5-bc79-49cf-973a-132a06fa3d59', sovereign_legislative_prerogative_over_succession, deontological).
narrative_ontology:cs_axiom('b7f378a5-bc79-49cf-973a-132a06fa3d59', secondary, dynastic_continuity_through_pragmatic_sanction).
narrative_ontology:cs_axiom_status(dynastic_continuity_through_pragmatic_sanction, holdable).
narrative_ontology:cs_axiom_grounding('b7f378a5-bc79-49cf-973a-132a06fa3d59', dynastic_continuity_through_pragmatic_sanction, instrumental).
narrative_ontology:cs_reference_frame('b7f378a5-bc79-49cf-973a-132a06fa3d59', agnatic_primogeniture_as_divine_ordinance).
narrative_ontology:cs_drift_state('b7f378a5-bc79-49cf-973a-132a06fa3d59', contemporary_constitutional_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('b7f378a5-bc79-49cf-973a-132a06fa3d59', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mpvic_d3, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d3, sovereign_monarch).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d3, direct_heir_line).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mpvic_d3, cadet_branches).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mpvic_d3, sovereign_prerogative_doctrine).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mpvic_d3, dynastic_continuity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the legislative authority to amend or suspend the Salic prohibition via pragmatic sanction; benefits from the ability to select heirs based on political expediency rather than strict agnatic primogeniture; must defend the arrangement against dynastic challengers.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d3, sovereign_monarch, agenda_setter,
    institutional, generational, constrained, national).

% The senior agnatic line whose inheritance rights are secured by the Salic prohibition; benefits from the exclusion of cadet branches and female lines; relies on the sovereign's restraint to maintain legitimacy.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d3, direct_heir_line, beneficiary,
    powerful, generational, constrained, national).

% Junior lines of the royal house whose succession rights are extinguished by the Salic prohibition; bear the costs of exclusion from the throne with no compensatory benefits; identity fused with dynastic claim makes exit unthinkable without renunciation of status.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d3, cadet_branches, payer,
    moderate, generational, identity_locked, national).

% Foreign rulers or nobles who assert claims through female lines or cadet branches; would object if admitted to succession debates but are barred by the Salic rule; their exclusion enables dynastic war as a tool of statecraft.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d3, dynastic_challengers, excluded,
    organized, biographical, trapped, national).

% Representative assemblies that could theoretically advise on succession modifications but lack binding authority; their opinions are solicited during crises of succession but carry no enforcement power.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d3, estates_general, observer,
    organized, biographical, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, unambiguous rule of agnatic primogeniture that eliminates competing claims through female lines.
% TRANSFER_FUNCTION: Moves the right to inherit the throne from cadet branches and female lines to the direct agnatic heir, concentrating succession wealth and authority in a single lineage.
% ABSENT_VOICES: Cadet branch members and female-line descendants would object if present; they are systematically excluded from succession councils and inheritance debates by the Salic rule itself.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, cadet branches and female-line heirs would immediately assert succession claims, triggering widespread dynastic conflicts as competing lineages vie for the throne; the direct agnatic line would lose its monopoly on inheritance.
% FOUNDING_PROBLEM: Early Frankish succession was plagued by violent partition among equal heirs, leading to territorial fragmentation and weakening of royal authority against external threats.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chronicles (e.g., Fredegar) attest the founding problem was live during the Merovingian period; modern historical consensus from non-dynastic scholars confirms the problem is obsolete in the context of primogeniture-stable nation-states.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mpvic_d3, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mpvic_d3, 0.68, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mpvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__sovereign_override_reading__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderately high (0.68) because the Salic prohibition systematically transfers inheritance rights from cadet branches to the direct agnatic line, concentrating wealth and power. Suppression is moderate (0.52) because while the rule is entrenched, it can be overridden by sovereign act (e.g., Pragmatic Sanction), leaving alternatives partially open. Theater ratio is moderate (0.41) reflecting the performative emphasis on dynastic continuity and divine right rhetoric that obscures the rule's contingency on sovereign will. The measurements show a gradual increase in extractiveness and suppression over time as the rule became more entrenched in constitutional practice, even while retaining its revocable nature.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign's position, the Salic rule is a flexible tool of dynastic management that they can adapt via pragmatic sanction; from the cadet branches' position, the same rule is an immutable barrier to their political aspirations, enforced through identity-locked claims to succession. This divergence in lived experience — flexibility vs. entrapment — drives the per-seat classification differences the engine computes.
 *
 * DIRECTIONALITY LOGIC:
 *   The sovereign_monarch is the structural beneficiary (controls the rules, can issue pragmatic sanctions — d near beneficiary end). The direct_heir_line benefits from the exclusion of rivals (d low but not zero due to identity constraints on relinquishing claim). Cadet_branches are the primary targets (bear costs of exclusion, identity_locked exit — d high). Dynastic_challengers are excluded rather than coordinated — their exclusion enables the sovereign to use dynastic war as a tool of enforcement. The estates_general has mobile exit and no direct stake, placing it near the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition under this reading exhibits mandatrophy: its original function (preventing Merovingian-style partition) is obsolete in the context of stable primogeniture and external threat environments, yet the constraint persists due to institutional inertia and the sovereign's interest in maintaining a pliable succession tool. The engine's classification as tangled_rope captures this hybrid nature — genuine coordination function (dispute prevention) coupled with asymmetric extraction (sovereign and heir benefit at cadet branch expense) requiring active enforcement to maintain.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_prerogative_vs_dynastic_right,
    'Does the sovereign''s authority to override Salic Law via pragmatic sanction represent a legitimate constitutional prerogative or an extra-constitutional usurpation of dynastic rights?',
    'Comparative analysis of succession crises where pragmatic sanctions were issued versus those where they were contested, tracking legitimacy outcomes and dynastic conflict frequency.',
    'If legitimate, the constraint operates as a tuned coordination device with conditional extraction; if usurpation, it functions as a snare where the sovereign extracts succession rights under cover of legal continuity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_prerogative_vs_dynastic_right, empirical, 'Whether the sovereign''s override authority is constitutionally grounded or a power grab').

omega_variable(
    cadet_branch_identity_lock_mechanism,
    'Is the cadet branches'' identity_locked status primarily driven by political ambition (seeking throne access) or by social status loss (renunciation of princely rank)?',
    'Prosopographic study of cadet branch members who accepted compensation (e.g., appanages) versus those who pursued claims, correlating outcomes with documented motivations in personal correspondence and chronicles.',
    'If political ambition dominates, the identity lock is fragile and responsive to material concessions; if status loss dominates, the lock is robust and persists even with compensation.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(cadet_branch_identity_lock_mechanism, empirical, 'Whether cadet branch resistance stems from throne-seeking or status preservation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mpvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t0, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 0, 0.25).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t10, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 10, 0.29).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t20, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 20, 0.33).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t30, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 30, 0.37).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t40, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 40, 0.39).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_tr_t50, salic_prohibition__sovereign_override_reading__mpvic_d3, theater_ratio, 50, 0.41).

% Extraction over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t0, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t10, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t20, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t30, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 30, 0.63).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t40, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_be_t50, salic_prohibition__sovereign_override_reading__mpvic_d3, base_extractiveness, 50, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t0, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t10, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t20, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t30, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 30, 0.48).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t40, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 40, 0.5).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mpvic_d3_su_t50, salic_prohibition__sovereign_override_reading__mpvic_d3, suppression_requirement, 50, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
