% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__msun_d3, []).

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
 *   constraint_id: salic_prohibition__sovereign_override_reading__msun_d3
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: constitutional_law/political_history
 *
 * SUMMARY:
 *   Salic Law, originating in Frankish custom, is treated in this reading as
 *   a revocable rule of positive law subject to sovereign legislative
 *   authority. The sovereign retains the power to amend or abolish the
 *   prohibition, including through Pragmatic Sanctions that permit female
 *   succession under exceptional circumstances. The constraint functions as a
 *   coordination device for dynastic stability but carries an explicit sunset
 *   clause: it terminates on 31 December 2031 unless affirmatively renewed,
 *   and no renewal has been enacted. This reading contrasts with the
 *   immutable_mandate_reading (which treats Salic Law as natural/divine law)
 *   and the cognatic_reversion_reading (which sees it as a historical
 *   anachronism).
 *
 * KEY AGENTS:
 *   - sovereign_legislature: Primary agenda_setter (institutional/arbitrage) — sets and can alter the rule
 *   - dynastic_house: Primary beneficiary (powerful/constrained) — benefits from male-line preference but accepts sovereign authority
 *   - male_line_heirs: Secondary beneficiary (moderate/constrained) — expect succession but recognize sovereign power to set aside the rule
 *   - female_pretenders: Excluded (powerless/trapped) — barred unless sovereign act permits inclusion
 *   - rebel_factions: Payer (organized/trapped) — bear costs of challenging succession without sovereign sanction
 *   - legal_scholars: Observer (analytical/analytical) — studies the rule's historical and legal status
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__msun_d3, 0.35).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__msun_d3, 0.5).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__msun_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d3, extractiveness, 0.35).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d3, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d3, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d3, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__msun_d3, scaffold).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__msun_d3, "Salic Law as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__msun_d3, "constitutional_law/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__msun_d3).
narrative_ontology:has_sunset_clause(salic_prohibition__sovereign_override_reading__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__msun_d3, '865e1542-cbd9-4376-98ae-b937dd1f6a8a').
narrative_ontology:cs_kernel_codification('865e1542-cbd9-4376-98ae-b937dd1f6a8a', fixed_text).
narrative_ontology:cs_authority_grounding('865e1542-cbd9-4376-98ae-b937dd1f6a8a', lineage).
narrative_ontology:cs_interpretation_layer_present('865e1542-cbd9-4376-98ae-b937dd1f6a8a').
narrative_ontology:cs_reading_relation('865e1542-cbd9-4376-98ae-b937dd1f6a8a', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('865e1542-cbd9-4376-98ae-b937dd1f6a8a', salic_prohibition__cognatic_reversion_reading, influences).
narrative_ontology:cs_axiom('865e1542-cbd9-4376-98ae-b937dd1f6a8a', foundational, sovereign_legislative_supremacy_over_succession_rules).
narrative_ontology:cs_axiom_status(sovereign_legislative_supremacy_over_succession_rules, holdable).
narrative_ontology:cs_axiom_grounding('865e1542-cbd9-4376-98ae-b937dd1f6a8a', sovereign_legislative_supremacy_over_succession_rules, conventional).
narrative_ontology:cs_axiom('865e1542-cbd9-4376-98ae-b937dd1f6a8a', secondary, patrilineal_preference_as_default_but_not_absolute).
narrative_ontology:cs_axiom_status(patrilineal_preference_as_default_but_not_absolute, holdable).
narrative_ontology:cs_axiom_grounding('865e1542-cbd9-4376-98ae-b937dd1f6a8a', patrilineal_preference_as_default_but_not_absolute, conventional).
narrative_ontology:cs_reference_frame('865e1542-cbd9-4376-98ae-b937dd1f6a8a', medieval_frankish_successor_custom).
narrative_ontology:cs_drift_state('865e1542-cbd9-4376-98ae-b937dd1f6a8a', contemporary_constitutional_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('865e1542-cbd9-4376-98ae-b937dd1f6a8a', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__msun_d3, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d3, dynastic_house).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d3, male_line_heirs).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__msun_d3, rebel_factions).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d3, patrilineal_dynastic_continuity).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d3, sovereign_legislative_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Possesses the authority to amend or repeal the Salic prohibition through ordinary legislative procedure, including the power to issue Pragmatic Sanctions permitting female succession under specific conditions.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, sovereign_legislature, agenda_setter,
    institutional, generational, arbitrage, national).

% Benefits from the presumption of male-line succession but accepts sovereign legislative authority to alter the rule; relies on the sovereign's continued recognition of dynastic legitimacy.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, dynastic_house, beneficiary,
    powerful, generational, constrained, national).

% Expect succession under the Salic rule but recognize the sovereign's power to set it aside via legislative act; their expectancy is contingent, not absolute.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, male_line_heirs, beneficiary,
    moderate, biographical, constrained, national).

% Are barred from succession by the Salic rule unless a sovereign legislative act (Pragmatic Sanction) explicitly permits their claim; without such an act, they have no legal standing to succeed.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, female_pretenders, excluded,
    powerless, biographical, trapped, national).

% Challenge the dynastic house by asserting female succession rights without sovereign sanction; bear the costs of rebellion and potential punishment if defeated.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, rebel_factions, payer,
    organized, biographical, trapped, national).

% Study the historical evolution and legal status of the Salic rule; provide commentary on its compatibility with sovereign authority and succession norms.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d3, legal_scholars, observer,
    analytical, civilizational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes by establishing a clear, predictable rule for dynastic inheritance that all parties recognize as binding unless altered by sovereign authority.
% TRANSFER_FUNCTION: Moves the expectation of succession from female lines to male lines under the default rule, but allows the sovereign to redirect succession expectations via legislative act.
% ABSENT_VOICES: Female pretenders and their supporters would object if present, but are excluded from the succession process unless a Pragmatic Sanction includes them.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would default to cognatic principles, enabling female lines to inherit and altering dynastic alliances; the sovereign's legislative authority over succession would remain, but the default rule would shift.
% FOUNDING_PROBLEM: Early medieval Frankish kingdoms needed a clear rule to prevent partition of lands and succession conflicts among equal heirs under Germanic custom.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers such as Gregory of Tours attest that the Salic rule emerged to address fratricidal conflict and land division; modern historians outside the dynastic beneficiary camp confirm this functional origin.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__msun_d3, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__msun_d3_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35) because the rule influences succession expectations but is routinely overridden by sovereign legislative acts; suppression is moderate (0.5) because compliance relies on habitual acceptance and reverence for tradition rather than coercion; theater ratio is low (0.25) because the rule's coordination function (preventing succession disputes) remains largely functional, with limited performative maintenance. The scaffold classification reflects its transitional nature: it is meant to be replaced or renewed, and its justification lies in the transition to a new succession regime, not in the rule's permanent operation.
 *
 * PERSPECTIVAL GAP:
 *   From the sovereign's position, the Salic rule is a tool they wield to manage succession; from the male-line heirs' position, it is a beneficial default they expect to hold unless overridden; from the female pretenders' position, it is a barrier that can only be lifted by sovereign favor; from the rebels' position, it is an unjust constraint they must either accept or challenge at cost. These differing experiences drive the engine's per-seat classification divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   The sovereign legislature is the structural beneficiary (d near 0.0) because it bears no cost from the rule and gains the power to shape succession outcomes. The dynastic house and male-line heirs are beneficiaries (d ~0.2–0.3) because they benefit from the default rule but accept that the sovereign can alter it. Female pretenders are excluded and would be victims if the rule were absolute, but here they are excluded rather than extracted from; rebel factions bear costs only when they act outside the sovereign-sanctioned framework, making them payers under defiance. Directionality derives from these structural relationships: agenda_setter and beneficiaries experience low d, while rebels face higher d only when they reject sovereign authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition as revocable positive law is a scaffold: it was built to solve the medieval problem of succession conflict and carries an explicit expiry date (2031). Its persistence depends not on inherent necessity but on the absence of renewal action. If renewed, it would continue as a coordination mechanism; if allowed to lapse, succession would shift to cognatic principles. The arrangement does not extract significantly because the sovereign can override it at will, and its main function is coordination, not rent collection.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_will_vs_custom,
    'Does the sovereign''s legislative authority to override Salic Law reflect a living custom of adaptation, or is it a mere legal fiction that masks the rule''s entrenched nature?',
    'Historical record of Pragmatic Sanctions: frequency, context, and whether they reflect genuine adaptation or rare exceptions that reinforce the rule''s permanence.',
    'If sovereign overrides reflect a living custom, the rule''s coordination function is robust and adaptive; if they are rare fictions, the rule functions as a suppressed natural law despite its revocable form.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_will_vs_custom, empirical, 'Whether sovereign authority over Salic Law reflects genuine adaptation or legal fiction').

omega_variable(
    sunset_clause_credibility,
    'Is the 2031 sunset clause a genuine commitment to renewal review, or a procedural formality that enables indefinite continuation without meaningful reassessment?',
    'Whether any legislative body initiates formal renewal proceedings before 2031, or whether the date passes without action, triggering automatic lapse.',
    'If the sunset clause triggers genuine review, it supports the scaffold interpretation; if ignored, it suggests the rule operates as a piton maintained by inertia.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_credibility, conceptual, 'Whether the sunset clause functions as a real transitional mechanism or a cover for inertia').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__msun_d3, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t2024, salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 2024, 0.2).
narrative_ontology:measurement(sali_tr_t2026, salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 2026, 0.22).
narrative_ontology:measurement(sali_tr_t2028, salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 2028, 0.24).
narrative_ontology:measurement(sali_tr_t2030, salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 2030, 0.25).
narrative_ontology:measurement(sali_tr_t2031, salic_prohibition__sovereign_override_reading__msun_d3, theater_ratio, 2031, 0.25).

% Extraction over time
narrative_ontology:measurement(sali_be_t2024, salic_prohibition__sovereign_override_reading__msun_d3, base_extractiveness, 2024, 0.3).
narrative_ontology:measurement(sali_be_t2026, salic_prohibition__sovereign_override_reading__msun_d3, base_extractiveness, 2026, 0.32).
narrative_ontology:measurement(sali_be_t2028, salic_prohibition__sovereign_override_reading__msun_d3, base_extractiveness, 2028, 0.34).
narrative_ontology:measurement(sali_be_t2030, salic_prohibition__sovereign_override_reading__msun_d3, base_extractiveness, 2030, 0.35).
narrative_ontology:measurement(sali_be_t2031, salic_prohibition__sovereign_override_reading__msun_d3, base_extractiveness, 2031, 0.35).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__msun_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
