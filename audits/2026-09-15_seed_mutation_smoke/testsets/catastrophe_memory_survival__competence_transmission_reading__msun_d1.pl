% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__msun_d1, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__msun_d1
 *   human_readable: Ritual Competence Transmission for Catastrophe Memory Survival
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint models the competence transmission reading of the
 *   catastrophe_memory_survival kernel, where ritual encodes and transmits
 *   practical survival knowledge (timing, resource management, family
 *   protocols, adaptation strategies). The arrangement carries an explicit
 *   sunset clause terminating on 31 December 2031 unless affirmatively
 *   renewed. Diaspora communities benefit by extracting adaptive capacity
 *   from the ritual form without bearing full maintenance costs, while
 *   communities that lose practical content while maintaining form are
 *   excluded and vulnerable. The claim of rope reflects genuine coordination
 *   in preserving survival knowledge, while the metrics reflect moderate
 *   extractiveness due to knowledge decay in some communities and low
 *   suppression as participation remains voluntary.
 *
 * KEY AGENTS:
 *   - diaspora_communities: Primary beneficiary (organized/mobile) — gains adaptive capacity
 *   - communities_losing_practical_content: Excluded (powerless/constrained) — maintains form without practical content
 *   - ritual_practitioners_maintaining_form: Agenda setter (moderate/constrained) — administers tradition unaware of knowledge loss
 *   - anthropological_observers: Analytical seat — studies form-content gap
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 0.38).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 0.25).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d1, extractiveness, 0.38).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d1, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d1, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d1, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d1, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__msun_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__msun_d1, "Ritual Competence Transmission for Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__msun_d1, "religious_studies/collective_memory/ritual_practice").

narrative_ontology:has_sunset_clause(catastrophe_memory_survival__competence_transmission_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__msun_d1, '681985bd-8218-4c8c-b1db-80fd84cc65b8').
narrative_ontology:cs_kernel_codification('681985bd-8218-4c8c-b1db-80fd84cc65b8', formalized).
narrative_ontology:cs_authority_grounding('681985bd-8218-4c8c-b1db-80fd84cc65b8', lineage).
narrative_ontology:cs_interpretation_layer_present('681985bd-8218-4c8c-b1db-80fd84cc65b8').
narrative_ontology:cs_reading_relation('681985bd-8218-4c8c-b1db-80fd84cc65b8', catastrophe_memory_survival__symbol_survival_reading__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('681985bd-8218-4c8c-b1db-80fd84cc65b8', catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, influences).
narrative_ontology:cs_axiom('681985bd-8218-4c8c-b1db-80fd84cc65b8', foundational, practical_knowledge_is_encoded_in_ritual_form).
narrative_ontology:cs_axiom_status(practical_knowledge_is_encoded_in_ritual_form, holdable).
narrative_ontology:cs_axiom_grounding('681985bd-8218-4c8c-b1db-80fd84cc65b8', practical_knowledge_is_encoded_in_ritual_form, empirically_contingent).
narrative_ontology:cs_created_at('681985bd-8218-4c8c-b1db-80fd84cc65b8', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__msun_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__msun_d1, diaspora_communities).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__msun_d1, practical_survival_knowledge_transmission).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gain adaptive capacity through access to practical survival knowledge encoded in ritual form; they extract usable timing, resource management, and family protocols without bearing the full cost of maintaining the ritual tradition in situ.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d1, diaspora_communities, beneficiary,
    organized, generational, mobile, global).

% Maintain ritual forms but have lost the practical survival knowledge component; they perform the rites without access to the adaptive timing, resource management, or family protocols originally encoded, leaving them vulnerable to catastrophe despite apparent continuity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d1, communities_losing_practical_content, excluded,
    powerless, biographical, constrained, local).

% Preserve and transmit ritual forms, believing they maintain survival knowledge; they administer the tradition and enforce adherence to the encoded practices, unaware that practical content has degraded while symbolic form persists.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d1, ritual_practitioners_maintaining_form, agenda_setter,
    moderate, biographical, constrained, local).

% Study the ritual tradition and identify the gap between symbolic form and practical content; they provide external validation of knowledge loss or retention but do not participate in the transmission or enforcement of the practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d1, anthropological_observers, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits critical survival knowledge across generations through standardized ritual performance, ensuring communities retain adaptive timing, resource management, and family protocols for catastrophe readiness.
% TRANSFER_FUNCTION: Moves practical survival knowledge from experienced practitioners to novices via ritual enactment, embedding timing, resource management, and family protocols in symbolic action that can be decoded under stress.
% ABSENT_VOICES: Communities that have lost practical content while maintaining form would object if present; they are excluded from decision-making because their ritual performance appears intact, masking the knowledge gap that leaves them vulnerable.
% DISAPPEARANCE_RATIONALE: If the ritual transmission constraint vanished overnight, communities would lose the structured mechanism for encoding and transmitting practical survival knowledge; adaptation would rely on individual experience or informal networks, leading to fragmented, inconsistent catastrophe readiness and increased vulnerability during crises.
% FOUNDING_PROBLEM: Early human communities faced recurrent catastrophes with no reliable way to preserve and transmit hard-won survival knowledge across generations, leading to repeated loss of adaptive capacity and preventable vulnerability.
% FOUNDING_PROBLEM_CORROBORATION: Disaster preparedness agencies and indigenous knowledge holders attest that the founding problem remains live; external validation from outside the benefiting diaspora communities confirms that practical survival knowledge decay is a persistent challenge in ritual traditions worldwide.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 0.38, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__msun_d1_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.38) because while diaspora communities gain adaptive capacity, the constraint does not extract substantial value from any group; suppression is low (0.25) because ritual participation is generally voluntary and alternatives exist outside the tradition. Theater ratio is low (0.22) indicating most activity serves the actual coordination function of knowledge transmission rather than performance. Accessibility collapse is moderate (0.5) as alternatives like informal teaching or written guides exist but lack the embedded, stress-decodable format of ritual. Resistance is low-moderate (0.35) as there is little active opposition to the tradition itself, though knowledge loss creates implicit vulnerability.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora community's perspective, the constraint is a beneficial knowledge transfer mechanism they can access with low cost. From the excluded communities' perspective, the same structure operates as a vulnerability trap: they maintain the ritual form but lose the practical content, leaving them unprepared for catastrophe. The agenda-setter practitioners see themselves as knowledge preservers but are structurally positioned between benefit and cost due to their role in maintaining a degrading system.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are structural beneficiaries (d ≈ 0.2): they gain adaptive capacity without bearing the cost of maintaining the ritual in situ. Communities losing practical content are excluded and vulnerable (d ≈ 0.8): they perform the rites but lack the survival knowledge, making them dependent on the tradition without receiving its benefits. Ritual practitioners maintaining form are agenda setters (d ≈ 0.4): they administer the tradition and believe they preserve knowledge, but their exit is constrained by identity and social ties. The directionality reflects that beneficiaries experience low/negative effective extraction while excluded victims experience positive extraction due to their vulnerability despite apparent participation.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy because it retains a genuine coordination function — transmitting practical survival knowledge — and includes a sunset clause that forces renewal or extinction. The extraction is moderate and asymmetrical (benefiting diaspora communities while excluding those losing practical content), but the coordination function prevents it from being pure extraction. The sunset clause ensures the arrangement is not maintained by inertia alone, as renewal requires active affirmation of its continued utility.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_knowledge_decay_threshold,
    'At what point does ritual form become so detached from practical content that continued performance actively hinders adaptation by creating false confidence?',
    'Longitudinal studies comparing catastrophe outcomes in communities with high ritual form retention but low practical knowledge validation via stress-decodable probes.',
    'If a threshold exists beyond which ritual performance increases vulnerability, the constraint may shift from rope to snare for excluded communities as the coordination function degrades into maladaptive mimicry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_knowledge_decay_threshold, empirical, 'The point at which ritual form loses practical fidelity and becomes a liability').

omega_variable(
    diaspora_extraction_ethics,
    'Is it ethically permissible for diaspora communities to extract practical survival knowledge from ritual traditions without bearing the full cost of maintaining those traditions in situ?',
    'Community deliberation protocols involving source-community knowledge holders and diaspora representatives to negotiate fair exchange or stewardship arrangements.',
    'If deemed impermissible, the beneficiary role of diaspora communities may be contested, potentially reclassifying the constraint as more extractive or requiring benefit-sharing mechanisms.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(diaspora_extraction_ethics, preference, 'Whether knowledge extraction by diaspora communities constitutes fair exchange or appropriation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__msun_d1, 0, 31).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__msun_d1, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__competence_transmission_reading__msun_d1, theater_ratio, 10, 0.2).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__msun_d1, theater_ratio, 20, 0.22).
narrative_ontology:measurement(cata_tr_t31, catastrophe_memory_survival__competence_transmission_reading__msun_d1, theater_ratio, 31, 0.22).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__msun_d1, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__competence_transmission_reading__msun_d1, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__msun_d1, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(cata_be_t31, catastrophe_memory_survival__competence_transmission_reading__msun_d1, base_extractiveness, 31, 0.38).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__msun_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
