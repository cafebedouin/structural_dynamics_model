% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mpvic_d2, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mpvic_d2
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: constitutional_law/political_history
 *
 * SUMMARY:
 *   Salic Law, originating as a Frankish custom, functioned as a succession
 *   rule excluding females and cadet branches from inheritance. Under the
 *   sovereign_override_reading, it is understood as revocable positive law
 *   subject to sovereign legislative authority, allowing the reigning
 *   sovereign to modify or suspend the rule via acts like the Pragmatic
 *   Sanction. This reading sees the constraint as a coordination device that
 *   prevents succession conflict but enables asymmetric extraction where the
 *   sovereign dynasty benefits by suppressing cadet branch claims, while
 *   cadet branches bear the costs of exclusion. The kernel context identifies
 *   this as one reading of the contested Salic Law kernel, distinct from the
 *   immutable_mandate_reading (which treats it as natural/divine law) and the
 *   cognatic_reversion_reading (which sees it as a non-binding Frankish
 *   anachronism).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d2, 0.58).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mpvic_d2, 0.65).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mpvic_d2, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d2, extractiveness, 0.58).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d2, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mpvic_d2, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mpvic_d2, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mpvic_d2, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mpvic_d2, "constitutional_law/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__mpvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mpvic_d2, '0f5072fb-968a-4ea0-abfc-d4017a15227e').
narrative_ontology:cs_kernel_codification('0f5072fb-968a-4ea0-abfc-d4017a15227e', fixed_text).
narrative_ontology:cs_authority_grounding('0f5072fb-968a-4ea0-abfc-d4017a15227e', extraction).
narrative_ontology:cs_interpretation_layer_present('0f5072fb-968a-4ea0-abfc-d4017a15227e').
narrative_ontology:cs_reading_relation('0f5072fb-968a-4ea0-abfc-d4017a15227e', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('0f5072fb-968a-4ea0-abfc-d4017a15227e', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('0f5072fb-968a-4ea0-abfc-d4017a15227e', foundational, sovereign_can_override_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_can_override_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('0f5072fb-968a-4ea0-abfc-d4017a15227e', sovereign_can_override_succession_rules, conventional).
narrative_ontology:cs_axiom('0f5072fb-968a-4ea0-abfc-d4017a15227e', secondary, succession_stability_requires_male_preference).
narrative_ontology:cs_axiom_status(succession_stability_requires_male_preference, holdable).
narrative_ontology:cs_axiom_grounding('0f5072fb-968a-4ea0-abfc-d4017a15227e', succession_stability_requires_male_preference, empirically_contingent).
narrative_ontology:cs_reference_frame('0f5072fb-968a-4ea0-abfc-d4017a15227e', salic_as_frankish_custom).
narrative_ontology:cs_drift_state('0f5072fb-968a-4ea0-abfc-d4017a15227e', post_pragmatic_sanction_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('0f5072fb-968a-4ea0-abfc-d4017a15227e', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mpvic_d2, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d2, reigning_sovereign_dynasty).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mpvic_d2, cadet_branches_of_royal_house).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mpvic_d2, dynastic_loyalists).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__mpvic_d2, dynastic_continuity_through_male_line).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces succession rules via legislative acts like the Pragmatic Sanction; benefits from consolidating dynastic control and suppressing rival cadet branch claims; can modify or abolish the rule through sovereign authority.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d2, reigning_sovereign_dynasty, agenda_setter,
    institutional, generational, arbitrage, continental).

% Barred from succession by Salic Law; bear the direct cost of excluded inheritance and dynastic marginalization; must accept sovereign decrees or rebel to assert claims, facing suppression if they resist.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d2, cadet_branches_of_royal_house, payer,
    moderate, biographical, constrained, continental).

% Have strategic interests in dynastic succession but are excluded from formal influence; may support cadet branches as proxies to influence internal politics without direct intervention.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d2, foreign_powers, excluded,
    organized, generational, mobile, continental).

% Support the reigning dynasty and Salic Law as guarantors of stability and legitimate succession; benefit from predictable inheritance and lack of succession crises; can shift allegiance if sovereign legitimacy weakens.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d2, dynastic_loyalists, beneficiary,
    organized, biographical, mobile, continental).

% Interpret Salic Law as historical custom, positive law, or natural principle; provide doctrinal justification for both sovereign override and immutable mandate readings; their analyses influence political legitimacy but do not enforce succession rules.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mpvic_d2, legal_scholars, observer,
    analytical, civilizational, analytical, continental).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes and civil war by establishing a clear, universally known rule of male-only inheritance within the royal house.
% TRANSFER_FUNCTION: Moves succession eligibility and associated dynastic privileges, titles, and resources from female lines and cadet branches to the senior male line, subject to sovereign legislative override.
% ABSENT_VOICES: Female members of the royal house and their descendants would object to exclusion from succession but are structurally barred from influencing inheritance rules; cadet branches resist but lack sovereign power to change the rule unilaterally.
% DISAPPEARANCE_RATIONALE: If Salic Law vanished overnight, succession would revert to cognatic principles, enabling female and cadet branch claims; dynastic unity would fracture as rival branches assert equal rights, likely triggering partition, conflict, or negotiated power-sharing arrangements.
% FOUNDING_PROBLEM: Early Frankish succession was unstable due to partible inheritance and rival claims among royal heirs, leading to frequent civil wars and territorial fragmentation.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers like Gregory of Tours attest that the founding problem of succession-induced civil war was live in the Merovingian and early Carolingian periods; modern historians of medieval law confirm the problem is dead for later periods due to primogeniture and territorial stability, but the Salic rule persists as a traditionalist safeguard.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mpvic_d2, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mpvic_d2, 0.58, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mpvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mpvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__sovereign_override_reading__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.58 at interval end) because the sovereign can override Salic Law, reducing its extractive potential; suppression is higher (0.65) due to the need to enforce exclusion of cadet branches and deter rebellion. Theater ratio is low (0.25) as the coordination function—preventing succession disputes—remains genuinely functional. Accessibility collapse (0.40) reflects that cognatic succession remains a legible alternative, though suppressed. Resistance (0.45) indicates cadet branches and loyalists occasionally challenge the rule but rarely succeed without sovereign backing. Measurements show gradual increase in extractiveness and suppression as sovereigns increasingly used the rule for dynastic consolidation rather than pure conflict prevention.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign’s position, Salic Law is a coordination tool they wield to maintain dynastic control; from cadet branches, it is an enforced extraction device that excludes them from inheritance. The engine computes this divergence from the structural data—}}><|tool_call_begin|> The claim of tangled_rope reflects the genuine coordination function (preventing succession conflict) combined with asymmetric extraction (sovereign benefits, cadet branches pay), requiring active enforcement to suppress cadet branch claims and uphold the rule.
 *
 * DIRECTIONALITY LOGIC:
 *   The reigning sovereign dynasty is the structural beneficiary (sets the rule, can override it, benefits from consolidated control—d near beneficiary end). Cadet branches are the targets (excluded from succession, bear costs of marginalization—d near target end). Foreign powers and dynastic loyalists sit near symmetric: foreign powers have strategic interests but no direct stake; loyalists benefit from stability but accept sovereign authority. The sovereign’s arbitrage exit option reflects ability to change the rule unilaterally, while cadet branches are constrained—exit requires rebellion or acceptance of exclusion.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic Law constraint exhibits mandatrophy: its original function (preventing Frankish succession civil wars) is dead, yet it persists as a traditionalist safeguard and tool for sovereign control. The founding problem is dead, but the arrangement continues due to institutional inertia and the sovereign’s interest in using it to manage succession. This prevents mislabeling pure coordination (rope) or pure extraction (snare)—it is a hybrid where coordination persists but is increasingly leveraged for extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_legitimacy,
    'Is the sovereign’s authority to override Salic Law a legitimate constitutional power or an extra-legal assertion of force?',
    'Analysis of historical succession crises: if overrides were routinely accepted as lawful by estates, nobility, and successor states, the power is legitimate; if overrides required civil war or foreign intervention to enforce, they are extra-legal.',
    'If legitimate, the constraint operates as a coordinated tool with conditional extraction; if extra-legal, the extraction component is amplified and the coordination function is undermined by coercive dominance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_legitimacy, empirical, 'Whether sovereign override of Salic Law rests on legal authority or power alone').

omega_variable(
    cadet_branch_coalition_potential,
    'Could cadet branches form effective coalitions to resist Salic Law despite individual power disadvantages?',
    'Historical cases of coordinated cadet branch resistance: if coalitions successfully altered succession outcomes or forced sovereign concessions, coalition power is viable; if resistance remained fragmented and easily suppressed, coalitions are ineffective.',
    'If cadet branches can coalition, the constraint’s extraction is vulnerable to coordinated resistance; if not, the sovereign’s extractive advantage is structurally reinforced by fragmentation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cadet_branch_coalition_potential, empirical, 'Whether cadet bands can overcome power asymmetry through coalition').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mpvic_d2, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t0, salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(sali_tr_t25, salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 25, 0.15).
narrative_ontology:measurement(sali_tr_t50, salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 50, 0.2).
narrative_ontology:measurement(sali_tr_t75, salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 75, 0.23).
narrative_ontology:measurement(sali_tr_t100, salic_prohibition__sovereign_override_reading__mpvic_d2, theater_ratio, 100, 0.25).

% Extraction over time
narrative_ontology:measurement(sali_be_t0, salic_prohibition__sovereign_override_reading__mpvic_d2, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(sali_be_t25, salic_prohibition__sovereign_override_reading__mpvic_d2, base_extractiveness, 25, 0.5).
narrative_ontology:measurement(sali_be_t50, salic_prohibition__sovereign_override_reading__mpvic_d2, base_extractiveness, 50, 0.55).
narrative_ontology:measurement(sali_be_t75, salic_prohibition__sovereign_override_reading__mpvic_d2, base_extractiveness, 75, 0.57).
narrative_ontology:measurement(sali_be_t100, salic_prohibition__sovereign_override_reading__mpvic_d2, base_extractiveness, 100, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t0, salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(sali_su_t25, salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 25, 0.55).
narrative_ontology:measurement(sali_su_t50, salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 50, 0.6).
narrative_ontology:measurement(sali_su_t75, salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 75, 0.63).
narrative_ontology:measurement(sali_su_t100, salic_prohibition__sovereign_override_reading__mpvic_d2, suppression_requirement, 100, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
