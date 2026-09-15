% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mvic_d2, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mvic_d2
 *   human_readable: Physical Appropriation Reading of the Takings Clause Boundary
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause boundary, which holds that only direct physical
 *   seizures or permanent physical occupations of property trigger the
 *   compensation requirement of the Fifth Amendment. Under this reading,
 *   government retains broad regulatory power to diminish property value
 *   without compensation, and property owners bear such losses as background
 *   risk. The victim set is narrow: only those experiencing direct physical
 *   appropriation are recognized as having a compensable taking. The Ossary
 *   Ferrymen's Guild exemplifies a group bearing costs under non-compensable
 *   regulatory restrictions, highlighting the constraint's extraction
 *   function despite its coordination veneer.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 0.75).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 0.65).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d2, extractiveness, 0.75).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d2, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d2, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mvic_d2, tangled_rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mvic_d2, "Physical Appropriation Reading of the Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mvic_d2, "constitutional_law/property_rights").

domain_priors:requires_active_enforcement(takings_clause_boundary__physical_appropriation_reading__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mvic_d2, '151ee964-e730-41ff-a835-94b21b76cbf0').
narrative_ontology:cs_kernel_codification('151ee964-e730-41ff-a835-94b21b76cbf0', fixed_text).
narrative_ontology:cs_authority_grounding('151ee964-e730-41ff-a835-94b21b76cbf0', lineage).
narrative_ontology:cs_interpretation_layer_present('151ee964-e730-41ff-a835-94b21b76cbf0').
narrative_ontology:cs_reading_relation('151ee964-e730-41ff-a835-94b21b76cbf0', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('151ee964-e730-41ff-a835-94b21b76cbf0', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('151ee964-e730-41ff-a835-94b21b76cbf0', foundational, physical_appropriation_as_core_taking).
narrative_ontology:cs_axiom_status(physical_appropriation_as_core_taking, holdable).
narrative_ontology:cs_axiom_grounding('151ee964-e730-41ff-a835-94b21b76cbf0', physical_appropriation_as_core_taking, deontological).
narrative_ontology:cs_reference_frame('151ee964-e730-41ff-a835-94b21b76cbf0', founding_era_takings_understanding).
narrative_ontology:cs_drift_state('151ee964-e730-41ff-a835-94b21b76cbf0', contemporary_regulatory_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('151ee964-e730-41ff-a835-94b21b76cbf0', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mvic_d2, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mvic_d2, government_entities).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mvic_d2, property_owners_subject_to_physical_appropriation).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mvic_d2, ossary_ferrymen_s_guild).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mvic_d2, physical_takings_compensation_requirement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the boundary of when physical appropriation triggers compensation; exercises eminent domain and police power; benefits from ability to seize land for public use without compensation when not deemed a physical taking under this reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, government_entities, agenda_setter,
    institutional, generational, constrained, national).

% Loses land through direct physical seizure or permanent occupation without compensation when government action falls under this reading's narrow definition of a taking; bears the full loss of property value and use; exit is blocked by identity fusion with land ownership and lack of alternative equivalent property.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, property_owners_subject_to_physical_appropriation, payer,
    powerless, biographical, identity_locked, national).

% Bears costs of regulatory restrictions on river access and docking rights under the guise of non-compensable regulation; receives no direct benefit from the constraint; members experience identity-locked entrapment due to generational dependence on specific riverways.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, ossary_ferrymen_s_guild, payer,
    powerless, biographical, identity_locked, local).

% Advocates for broadening takings compensation to include regulatory losses that go 'too far'; would object to the physical appropriation reading's narrow scope but are not part of the immediate enforcement or victim set; can exit through advocacy and scholarship.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, regulatory_takings_reading_proponents, excluded,
    organized, biographical, mobile, national).

% Supports per se takings rules for permanent physical occupations and total value elimination; would critique the physical appropriation reading for being too narrow in some cases and too broad in others; maintains analytical exit via legal academia.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, categorical_takings_reading_proponents, excluded,
    organized, biographical, mobile, national).

% Analyze the doctrinal coherence and historical fidelity of the physical appropriation reading; observe debates without direct stake in enforcement outcomes.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d2, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines the limited circumstances under which government must compensate property owners for takings, reducing litigation and providing clear rules for public projects.
% TRANSFER_FUNCTION: Shifts the full economic loss of physically seized or permanently occupied property from the owner to the public treasury when compensation is required; otherwise, leaves losses with the owner.
% ABSENT_VOICES: The Ossary Ferrymen's Guild and others suffering non-compensable regulatory losses would object if present; they are excluded due to diffuse impact and lack of standing under this reading's narrow victim set.
% DISAPPEARANCE_RATIONALE: If the physical appropriation reading vanished overnight, government would face compensation claims for many more regulatory actions, significantly increasing the cost of regulation and potentially chilling public projects; property owners would gain new avenues to recover losses from non-physical takings.
% FOUNDING_PROBLEM: Determine when government interference with property rights requires compensation under the Takings Clause to prevent uncompensated takings that violate the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Historians of constitutional law and founding-era legal scholars attest that the framers' primary concern was direct government appropriation of property, not regulatory diminution of value; this view is corroborated by early state constitutions and colonial charters focusing on physical seizures.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 0.75, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.75) because the constraint allows government to extract substantial value from property owners through non-compensable regulation while limiting compensation to narrow cases of physical appropriation. Suppression (0.65) reflects the structural difficulty of challenging regulatory takings that fall outside the physical appropriation definition, though legal avenues exist for asymmetric challenges. Theater ratio remains low (0.25) as the coordination function of providing clear rules for eminent domain is genuine, though increasingly overshadowed by extraction through regulatory loopholes. The measurements show a steady increase in extractiveness and suppression over time, reflecting the accretion of regulatory power and the narrowing of compensable takings through judicial doctrine.
 *
 * PERSPECTIVAL GAP:
 *   From the government's seat, the constraint appears as a necessary coordination tool defining clear limits on compensation obligations, enabling efficient public works. From the victim seats, it operates as an engineered extraction mechanism where regulatory power is expanded to avoid compensation while physical appropriation is narrowly defined to maintain doctrinal coherence. The engine computes this divergence from the declared structural data — beneficiaries get low directionality (damping extraction), victims get high directionality (amplifying extraction).
 *
 * DIRECTIONALITY LOGIC:
 *   Government entities are structural beneficiaries (d near 0.0): they set the rules, benefit from uncompensated takings through regulatory power, and retain eminent domain authority without payment in many cases. Property owners subject to physical appropriation are full targets (d near 1.0): they bear direct losses with identity-locked exit due to fusion with land ownership and lack of equivalent alternatives. The Ossary Ferrymen's Guild similarly experiences identity-locked entrapment (d near 1.0) due to generational dependence on specific riverways and inability to exit regulatory burdens without abandoning livelihood. Excluded parties like regulatory takings proponents have mobile exit via advocacy and scholarship.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy: its original function of preventing uncompensated government takings has been subverted into a tool for enabling regulatory extraction without compensation. The narrow victim set preserves the appearance of fidelity to the Takings Clause while allowing broad regulatory power to operate unchecked. This is not pure coordination (rope) because asymmetric extraction exists — some are coordinated (government enabled to act) while others pay through lost property value. It is not pure extraction (snare) because a genuine coordination function exists in defining clear rules for eminent domain. Thus, it is a tangled rope: coordination and extraction are structurally fused, requiring active enforcement (judicial doctrine) to maintain the balance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    narrow_victim_set_legitimacy,
    'Is the limitation of compensable takings to only direct physical seizures or permanent physical occupations structurally justified by the Takings Clause''s text and history, or does it serve to enable uncompensated regulatory extraction?',
    'Historical analysis of state ratification debates, early state court decisions applying the Takings Clause, and comparative analysis of colonial property protection norms.',
    'If the narrow reading is not historically grounded, the constraint''s extractiveness is unjustified and its classification should shift toward snare; if validated, the tangled rope structure reflects a deliberate balance between coordination and extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrow_victim_set_legitimacy, empirical, 'Whether the physical appropriation reading correctly identifies the Takings Clause''s core concern').

omega_variable(
    regulatory_extraction_threshold,
    'At what point does regulatory diminution of property value become so substantial that it should be considered a taking requiring compensation, regardless of physical appropriation?',
    'Empirical studies measuring the economic impact of regulatory losses on property owners compared to historical compensation thresholds for physical takings, coupled with jurisprudential analysis of Penn Central factors.',
    'If a clear threshold exists where regulatory losses equivalent to physical takings should be compensated, the constraint''s suppression is understated and its extractiveness misaligned; if no such threshold exists, the current doctrine may reflect a principled boundary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_extraction_threshold, empirical, 'Whether regulatory losses can ever reach a level necessitating compensation under the Takings Clause').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mvic_d2, 1791, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t1791, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 1791, 0.05).
narrative_ontology:measurement(taki_tr_t1850, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 1850, 0.08).
narrative_ontology:measurement(taki_tr_t1900, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 1900, 0.12).
narrative_ontology:measurement(taki_tr_t1950, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 1950, 0.18).
narrative_ontology:measurement(taki_tr_t2000, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 2000, 0.22).
narrative_ontology:measurement(taki_tr_t2026, takings_clause_boundary__physical_appropriation_reading__mvic_d2, theater_ratio, 2026, 0.25).

% Extraction over time
narrative_ontology:measurement(taki_be_t1791, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 1791, 0.1).
narrative_ontology:measurement(taki_be_t1850, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 1850, 0.25).
narrative_ontology:measurement(taki_be_t1900, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 1900, 0.4).
narrative_ontology:measurement(taki_be_t1950, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 1950, 0.55).
narrative_ontology:measurement(taki_be_t2000, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 2000, 0.65).
narrative_ontology:measurement(taki_be_t2026, takings_clause_boundary__physical_appropriation_reading__mvic_d2, base_extractiveness, 2026, 0.75).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t1791, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 1791, 0.05).
narrative_ontology:measurement(taki_su_t1850, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 1850, 0.15).
narrative_ontology:measurement(taki_su_t1900, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 1900, 0.25).
narrative_ontology:measurement(taki_su_t1950, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 1950, 0.35).
narrative_ontology:measurement(taki_su_t2000, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 2000, 0.5).
narrative_ontology:measurement(taki_su_t2026, takings_clause_boundary__physical_appropriation_reading__mvic_d2, suppression_requirement, 2026, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
