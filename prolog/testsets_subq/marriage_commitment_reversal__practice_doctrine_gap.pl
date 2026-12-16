% ============================================================================
% CONSTRAINT STORY: marriage_commitment_reversal__practice_doctrine_gap
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-05-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_reversal__practice_doctrine_gap, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: marriage_commitment_reversal__practice_doctrine_gap
 *   human_readable: Section 132 Preserved While Public Plural-Marriage Practice Is Suspended
 *   domain: religious_institutional_history/commitment_systems/political_theology
 *
 * SUMMARY:
 *   The constraint is the institutional gap that opened when LDS leadership
 *   publicly suspended plural marriage after the 1890 Manifesto while
 *   continuing to teach Section 132 as a standing marriage-commitment
 *   principle. Public compliance was performed for federal anti-polygamy
 *   enforcement, but plural marriages continued in claimed-legal
 *   jurisdictions through 1904, when a second manifesto tightened the public
 *   posture. This reading treats the gap itself as the constraint: it
 *   coordinates a single community's marriage and salvation order, preserves
 *   institutional legal standing, and distributes the costs of ambiguity onto
 *   members who received a double message. It does not adjudicate whether the
 *   suspension was sincere; it analyzes how a preserved principle and a
 *   suspended practice were administered together.
 *
 * KEY AGENTS:
 *   - lds_institutional_leadership: agenda setter and institutional beneficiary (institutional/arbitrage) â administers the doctrine-practice gap
 *   - general_membership: primary payer (moderate/identity_locked) â bears bewilderment and interpretive burden
 *   - fundamentalist_members: payer and schismatic dissenter (moderate/constrained) â takes the preserved doctrine literally
 *   - plural_marriage_women: excluded payer (powerless/trapped) â bears material and status risk without voice
 *   - federal_anti_polygamy_officials: external observer and enforcer (institutional/analytical) â receives public compliance signals
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_reversal__practice_doctrine_gap, 0.8).
domain_priors:suppression_score(marriage_commitment_reversal__practice_doctrine_gap, 0.7).
domain_priors:theater_ratio(marriage_commitment_reversal__practice_doctrine_gap, 0.65).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__practice_doctrine_gap, extractiveness, 0.8).
narrative_ontology:constraint_metric(marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 0.65).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_reversal__practice_doctrine_gap, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(marriage_commitment_reversal__practice_doctrine_gap, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_reversal__practice_doctrine_gap, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_reversal__practice_doctrine_gap, "Section 132 Preserved While Public Plural-Marriage Practice Is Suspended").
narrative_ontology:topic_domain(marriage_commitment_reversal__practice_doctrine_gap, "religious_institutional_history/commitment_systems/political_theology").

domain_priors:requires_active_enforcement(marriage_commitment_reversal__practice_doctrine_gap).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_reversal__practice_doctrine_gap, 'f591e377-3438-4986-960f-e6c65582cd2b').
narrative_ontology:cs_kernel_codification('f591e377-3438-4986-960f-e6c65582cd2b', fixed_text).
narrative_ontology:cs_authority_grounding('f591e377-3438-4986-960f-e6c65582cd2b', lineage).
narrative_ontology:cs_interpretation_layer_present('f591e377-3438-4986-960f-e6c65582cd2b').
narrative_ontology:cs_reading_relation('f591e377-3438-4986-960f-e6c65582cd2b', marriage_commitment_reversal__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('f591e377-3438-4986-960f-e6c65582cd2b', marriage_commitment_reversal__endogenous_reinterpretation_reading, influences).
narrative_ontology:cs_axiom('f591e377-3438-4986-960f-e6c65582cd2b', foundational, doctrine_and_practice_can_legitimately_diverge).
narrative_ontology:cs_axiom_status(doctrine_and_practice_can_legitimately_diverge, holdable).
narrative_ontology:cs_axiom_grounding('f591e377-3438-4986-960f-e6c65582cd2b', doctrine_and_practice_can_legitimately_diverge, conventional).
narrative_ontology:cs_axiom('f591e377-3438-4986-960f-e6c65582cd2b', secondary, institutional_continuity_is_a_legitimate_interpretive_constraint).
narrative_ontology:cs_axiom_status(institutional_continuity_is_a_legitimate_interpretive_constraint, holdable).
narrative_ontology:cs_axiom_grounding('f591e377-3438-4986-960f-e6c65582cd2b', institutional_continuity_is_a_legitimate_interpretive_constraint, instrumental).
narrative_ontology:cs_reference_frame('f591e377-3438-4986-960f-e6c65582cd2b', section_132_principle_in_force).
narrative_ontology:cs_drift_state('f591e377-3438-4986-960f-e6c65582cd2b', post_manifesto_public_compliance, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f591e377-3438-4986-960f-e6c65582cd2b', '').
narrative_ontology:cs_kernel_id(marriage_commitment_reversal__practice_doctrine_gap, marriage_commitment_reversal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_reversal__practice_doctrine_gap, lds_institutional_leadership).
narrative_ontology:constraint_victim(marriage_commitment_reversal__practice_doctrine_gap, general_membership).
narrative_ontology:constraint_victim(marriage_commitment_reversal__practice_doctrine_gap, fundamentalist_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(marriage_commitment_reversal__practice_doctrine_gap, plural_marriage_women).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers Section 132 as standing doctrine while directing public compliance with anti-polygamy law. Preserves institutional continuity and legal standing by keeping the principle authoritative but the public practice officially suspended; can shift emphasis between doctrinal and legal tracks. Collects discretionary authority and institutional survival from the ambiguity.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__practice_doctrine_gap, lds_institutional_leadership, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__practice_doctrine_gap, lds_institutional_leadership, beneficiary).

% Receives a double message: Section 132 is taught as eternal principle while plural marriage is publicly disavowed. Experiences betrayal, bewilderment, and interpretive burden; family and kinship expectations are unsettled. Exit means leaving community and kin networks, so most remain and absorb the ambiguity.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__practice_doctrine_gap, general_membership, payer,
    moderate, biographical, identity_locked, regional).

% Take the preserved doctrine literally and continue or defend plural marriage. Face discipline, excommunication, and schism; organize separate communities. Bear the cost of the gap as dissenters who are cast as unfaithful to the institution while claiming fidelity to its doctrine.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__practice_doctrine_gap, fundamentalist_members, payer,
    moderate, generational, constrained, regional).

% Enter plural marriages after the public suspension, often in claimed-legal jurisdictions. Their marital status, economic security, and children's legitimacy depend on secrecy and legal ambiguity. They are not party to the doctrinal-practice negotiation and bear its material and reputational risks.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__practice_doctrine_gap, plural_marriage_women, excluded,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_reversal__practice_doctrine_gap, plural_marriage_women, payer).

% Enforce anti-polygamy statutes and monitor public compliance. Receive the Manifesto as a compliance signal while lacking access to internal doctrine and practice. Their enforcement pressure sets the external boundary against which the gap is managed.
narrative_ontology:constraint_stakeholder(marriage_commitment_reversal__practice_doctrine_gap, federal_anti_polygamy_officials, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_reversal__practice_doctrine_gap, lds_institutional_leadership).
narrative_ontology:fixing_cost_class(marriage_commitment_reversal__practice_doctrine_gap, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single community's marriage, sealing, and kinship order while allowing it to remain a legally recognizable institution under hostile marriage law; coordinates doctrinal authority, public compliance, and membership boundary maintenance.
% TRANSFER_FUNCTION: Moves interpretive authority and public legitimacy toward institutional leadership; transfers the costs of ambiguity onto general membership (bewilderment, betrayal), fundamentalists (schism), and plural wives (material insecurity), while preserving institutional survival and legal standing.
% ABSENT_VOICES: Plural wives and their children, fundamentalist dissenters, and ordinary members who experienced the double message were not in the negotiation over doctrine and public practice. They would object to the ambiguity and its distribution of costs. Federal officials are present as external observers but do not adjudicate doctrine.
% DISAPPEARANCE_RATIONALE: If the gap vanished overnight, either Section 132 would be formally reinterpreted or retired (doctrinal crisis) or plural marriage would resume publicly (legal crisis). Membership, fundamentalist, and institutional arrangements would reorganize around the new settlement.
% FOUNDING_PROBLEM: How to preserve a scriptural marriage-commitment principle while ending a legally and politically unsustainable public practice after 1890.
% FOUNDING_PROBLEM_CORROBORATION: Institutional leadership attests the problem as legal survival and public order; fundamentalist dissenters and independent historians attest that the doctrinal principle remained authoritative and the gap imposed costs on members. Federal legal records corroborate the enforcement pressure, and member diaries corroborate the double message. No single benefiting party's account is sufficient.
narrative_ontology:disappearance_verdict(marriage_commitment_reversal__practice_doctrine_gap, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_reversal__practice_doctrine_gap, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_reversal__practice_doctrine_gap, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_reversal__practice_doctrine_gap, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_reversal__practice_doctrine_gap, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_reversal__practice_doctrine_gap_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_commitment_reversal__practice_doctrine_gap, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_commitment_reversal__practice_doctrine_gap_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed tangled_rope because the gap has a real coordination function (it keeps a marriage and kinship system and a legal institution intact) and asymmetric extraction (membership clarity is sacrificed; fundamentalists are pushed into schism; plural wives carry hidden risk). Extractiveness is high at the interval end (0.8) because the ambiguity transfers interpretive and material costs while preserving leadership discretion. Suppression is 0.7 because public compliance and discipline are actively enforced. Theater is 0.65 because public disavowal and continued practice coexist. Accessibility collapse is 0.6 because exit is costly but real. Resistance is 0.45 because fundamentalists and members resisted. All three temporal metrics share one time grid.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat, the gap is prudential: preserve the eternal principle, avoid federal seizure, keep the community intact. From the general membership seat, the same structure is a double message: the principle is true but its practice is disavowed. From the fundamentalist seat, it is betrayal and a reason for schism. From the plural wife's seat, it is a secretive dependency. From the federal observer's seat, it looks like compliance. The engine should compute different seat types from these positions.
 *
 * DIRECTIONALITY LOGIC:
 *   Leadership is declared beneficiary and agenda setter; its directionality sits near the beneficiary end because it gains institutional survival and discretionary authority. General membership and fundamentalists are in the victim set and carry payer roles; their directionality sits near the target end, modulated by identity lock and constrained exit. Plural wives are an excluded seat with trapped exit, so their effective extraction is high even though they are not in the formal victim array. Federal officials are observers with analytical exit, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The public-compliance mandate outlived its clear function once legal pressure was managed, but the doctrinal principle remained authoritative; the gap became a standing arrangement. Classifying it as tangled rope rather than pure snare matters because a real coordination function remains: marriage sealing, kinship order, and institutional continuity. Classifying it as rope rather than tangled rope would miss the asymmetric costs borne by members and fundamentalists. The ambiguity is not mere theater; it is an active allocation of interpretive authority.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the marriage-commitment reversal structurally located: in the preserved doctrine/practice gap, in exogenous legal coercion, or in endogenous reinterpretation?',
    'Compare the textual record of Section 132, the public statements surrounding the 1890 and 1904 manifestos, and evidence of continued plural marriages in claimed-legal jurisdictions. The reading is structural: it asks which mechanism carries the extraction, not which narrative is sincere.',
    'If exogenous coercion carries the constraint, the extraction belongs primarily to state enforcement and the beneficiary is the state; if endogenous reinterpretation carries it, the doctrinal kernel itself changed; if the practice-doctrine gap carries it, institutional leadership is the beneficiary and membership clarity is the sacrificed good. This changes the victim set and seat directionalities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locus of the reversal across the kernel''s readings.').

omega_variable(
    section_132_constraint_identity,
    'Is the preserved Section 132 principle and the suspended public practice one constraint or two?',
    'Apply the epsilon-invariance test: measure extraction against the doctrinal principle alone and against the public-compliance regime alone. If the values differ materially, decompose into separate stories linked by network.affects_constraints.',
    'If two constraints, the high extraction is a property of the compliance regime and the doctrinal principle may be a low-extraction commitment; if one, the ambiguity itself is the extractive mechanism. The choice affects whether the claimed type is tangled rope or a pair of rope/snare stories.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(section_132_constraint_identity, conceptual, 'Constraint identity: one ambiguous structure or two linked constraints.').

omega_variable(
    dual_track_intent,
    'Was the gap a deliberate dual-track legitimation strategy or an unresolved institutional drift?',
    'Leadership correspondence and records of authorized or tolerated plural marriages from 1890 to 1904, compared with public denials and disciplinary actions.',
    'If deliberate, the leadership seat is a direct beneficiary and the constraint is actively managed; if drift, the theater ratio is higher and the structure is closer to a piton or snare. This affects the suppression and directionality readings.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dual_track_intent, empirical, 'Deliberate dual-track strategy versus drift.').

omega_variable(
    membership_cost_distribution,
    'How is the extraction distributed across general membership, fundamentalist dissenters, and plural wives?',
    'Diaries, schism records, and household and legal records of plural marriages in the interval.',
    'If general membership bears high bewilderment and low coordination benefit, the constraint is snare-like; if coordination benefit is high and costs concentrate on dissenters and hidden wives, it is more tangled rope. The distribution changes per-seat directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(membership_cost_distribution, empirical, 'Distribution of extraction among affected seats.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_reversal__practice_doctrine_gap, 1890, 1904).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t1890, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1890, 0.4).
narrative_ontology:measurement(marr_tr_t1893, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1893, 0.48).
narrative_ontology:measurement(marr_tr_t1896, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1896, 0.55).
narrative_ontology:measurement(marr_tr_t1899, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1899, 0.6).
narrative_ontology:measurement(marr_tr_t1902, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1902, 0.63).
narrative_ontology:measurement(marr_tr_t1904, marriage_commitment_reversal__practice_doctrine_gap, theater_ratio, 1904, 0.65).

% Extraction over time
narrative_ontology:measurement(marr_be_t1890, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1890, 0.62).
narrative_ontology:measurement(marr_be_t1893, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1893, 0.68).
narrative_ontology:measurement(marr_be_t1896, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1896, 0.72).
narrative_ontology:measurement(marr_be_t1899, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1899, 0.76).
narrative_ontology:measurement(marr_be_t1902, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1902, 0.79).
narrative_ontology:measurement(marr_be_t1904, marriage_commitment_reversal__practice_doctrine_gap, base_extractiveness, 1904, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t1890, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1890, 0.55).
narrative_ontology:measurement(marr_su_t1893, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1893, 0.6).
narrative_ontology:measurement(marr_su_t1896, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1896, 0.64).
narrative_ontology:measurement(marr_su_t1899, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1899, 0.67).
narrative_ontology:measurement(marr_su_t1902, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1902, 0.69).
narrative_ontology:measurement(marr_su_t1904, marriage_commitment_reversal__practice_doctrine_gap, suppression_requirement, 1904, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_reversal__practice_doctrine_gap, identity_coordination).
narrative_ontology:affects_constraint(marriage_commitment_reversal__practice_doctrine_gap, exogenous_override_reading).
narrative_ontology:affects_constraint(marriage_commitment_reversal__practice_doctrine_gap, endogenous_reinterpretation_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the marriage_commitment_reversal kernel; it is linked to the exogenous_override and endogenous_reinterpretation readings as sibling constraints. The readings share a kernel but differ in where they locate the reversal and therefore in their beneficiary/victim structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
