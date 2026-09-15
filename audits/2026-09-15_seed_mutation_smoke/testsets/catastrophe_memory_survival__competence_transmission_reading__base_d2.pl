% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__base_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__base_d2
 *   human_readable: Ritual as Competence Transmission Mechanism
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint story examines ritual as a mechanism for transmitting
 *   practical survival knowledge — including timing of agricultural
 *   activities, resource management techniques, family protocols during
 *   crises, and adaptation strategies for environmental changes. The
 *   competence_transmission_reading views ritual primarily as an adaptive
 *   coordination mechanism that solves the problem of preserving functional
 *   knowledge across generations, particularly in contexts of migration,
 *   displacement, or environmental volatility. While ritual forms may persist
 *   symbolically, this reading emphasizes the extraction of practical utility
 *   from ritual participation, where diaspora communities benefit from access
 *   to inherited adaptation strategies while communities that maintain ritual
 *   form but lose practical content bear the cost of functional knowledge
 *   loss. The kernel is contested by alternative readings that prioritize
 *   symbolic identity preservation (symbol_survival_reading) or dual
 *   symbolic-practical encoding (hybrid_encoding_reading).
 *
 * KEY AGENTS:
 *   - diaspora_communities: Primary beneficiary (moderate power, mobile exit) — gains adaptive capacity through transmitted knowledge
 *   - communities_losing_practical_content: Primary target (powerless power, constrained exit) — maintains ritual form but loses practical survival knowledge
 *   - ritual_practitioners_and_elders: Agenda setter (organized power, constrained exit) — attempts to transmit both symbolic and functional dimensions of ritual
 *   - external_observers_and_researchers: Analytical seat — studies the transmission process without direct participation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__base_d2, 0.48).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__base_d2, 0.32).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__base_d2, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d2, extractiveness, 0.48).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d2, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d2, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d2, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__base_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__base_d2, "Ritual as Competence Transmission Mechanism").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__base_d2, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__base_d2, 'c219775b-2b67-4f7a-a724-2d8aa0877f1e').
narrative_ontology:cs_kernel_codification('c219775b-2b67-4f7a-a724-2d8aa0877f1e', distributed).
narrative_ontology:cs_authority_grounding('c219775b-2b67-4f7a-a724-2d8aa0877f1e', practice).
narrative_ontology:cs_interpretation_layer_present('c219775b-2b67-4f7a-a724-2d8aa0877f1e').
narrative_ontology:cs_reading_relation('c219775b-2b67-4f7a-a724-2d8aa0877f1e', catastrophe_memory_survival__symbol_survival_reading__base_d2, coexists_with).
narrative_ontology:cs_reading_relation('c219775b-2b67-4f7a-a724-2d8aa0877f1e', catastrophe_memory_survival__hybrid_encoding_reading__base_d2, influences).
narrative_ontology:cs_axiom('c219775b-2b67-4f7a-a724-2d8aa0877f1e', foundational, practical_knowledge_is_primary_survival_value).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_value, holdable).
narrative_ontology:cs_axiom_grounding('c219775b-2b67-4f7a-a724-2d8aa0877f1e', practical_knowledge_is_primary_survival_value, empirically_contingent).
narrative_ontology:cs_created_at('c219775b-2b67-4f7a-a724-2d8aa0877f1e', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__base_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__base_d2, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__base_d2, communities_losing_practical_content).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gain adaptive capacity through access to transmitted practical survival knowledge, enabling better resource management and adaptation in new environments without needing to reinvent solutions.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d2, diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Maintain ritual forms but lose embedded practical survival knowledge (timing, resource management, family protocols, adaptation strategies), creating a gap between ceremonial practice and functional competence.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d2, communities_losing_practical_content, payer,
    powerless, biographical, constrained, local).

% Transmit ritual forms and associated practical knowledge, attempting to preserve both symbolic and functional dimensions while facing pressures of cultural disruption and knowledge loss.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d2, ritual_practitioners_and_elders, agenda_setter,
    organized, generational, constrained, local).

% Study ritual practices to document and analyze the transmission of practical survival knowledge, contributing to academic understanding without direct participation in the constraint.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d2, external_observers_and_researchers, observer,
    analytical, immediate, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the reliable transmission of practical survival knowledge across generations and groups, ensuring critical adaptation strategies are not lost during periods of upheaval or migration.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, family protocols, adaptation strategies) from elder knowledge-holders to younger generations and diaspora communities through ritual participation and instruction.
% ABSENT_VOICES: Communities that have completely abandoned ritual practice and thus lack access to this transmission channel; they would critique the constraint as irrelevant to their survival strategies but are not present in the transmission process.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, communities would lose a structured channel for transmitting practical survival knowledge, leading to increased trial-and-error learning, potential loss of adaptation strategies, and greater vulnerability during environmental or social crises until alternative transmission mechanisms emerge.
% FOUNDING_PROBLEM: Early human groups faced recurrent catastrophes (floods, droughts, migrations) requiring reliable transmission of practical survival knowledge to ensure group persistence across generations.
% FOUNDING_PROBLEM_CORROBORATION: Anthropological studies of disaster-prone communities and historical records of ritualized knowledge transmission outside the immediate beneficiary set corroborate that the founding problem remains live.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d2, 0.48, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__base_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__base_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_survival__competence_transmission_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.48) because while practical knowledge transmission provides real adaptive benefits, there is some loss in translation and not all embedded knowledge is perfectly conveyed or applicable in new contexts. Suppression is low (0.32) because the constraint does not actively suppress alternatives; communities can and do develop other knowledge transmission mechanisms, though ritual remains a culturally salient channel. Theater ratio is low (0.15) because the practical knowledge transmission function is largely intact and not significantly displaced by performative elements. Accessibility collapse is moderate (0.40) because while alternatives to ritual-based knowledge transmission exist (oral tradition outside ritual, written records, direct instruction), they are not as culturally embedded or widely trusted in many contexts. Resistance is low (0.20) because the constraint faces little active opposition; critiques tend to focus on inefficiencies rather than fundamental objections to the transmission mechanism itself.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora communities' position, the constraint is experienced as a valuable source of adaptive knowledge that enhances survival capacity. From the communities losing practical content position, the same structure is experienced as a hollow form that consumes effort without delivering the practical benefits it once did, creating a gap between participation and outcome. The agenda setters experience the constraint as a coordination challenge they actively manage, trying to preserve both symbolic and functional dimensions amid cultural disruption.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are structural beneficiaries (gain adaptive knowledge without bearing transmission costs — d near beneficiary end). Communities losing practical content are targets (maintain form but lose functional content — d near target end). Ritual practitioners and elders are agenda setters who coordinate transmission but do not primarily collect the extraction (their d is moderate due to their role in maintaining the system). External observers have analytical exit and thus neutral directionality. The engine computes per-seat directionality from these structural declarations.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy; the practical knowledge transmission function remains sufficiently valued that communities continue to invest in maintaining both the ritual forms and their embedded practical content. There is no significant atrophy of the core function that would shift the constraint toward piton-like behavior, nor is there theatrical maintenance masking a lost function. The balance between coordination and extraction remains stable, with the coordination function (reliable knowledge transmission) continuing to justify the constraint's persistence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_knowledge_extraction_efficiency,
    'What proportion of embedded practical survival knowledge is successfully extracted and applied through ritual participation, versus lost or degraded in transmission?',
    'Longitudinal studies comparing knowledge retention and application in communities with strong ritual transmission versus those using alternative transmission mechanisms, controlling for environmental pressures and migration patterns.',
    'If extraction efficiency is low, the constraint''s coordination function may be overstated and extraction component relatively higher; if high, the practical knowledge transmission framing is strengthened as a genuine coordination mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_knowledge_extraction_efficiency, empirical, 'Efficiency of practical knowledge extraction from ritual participation').

omega_variable(
    knowledge_loss_vs_form_persistence,
    'Is the loss of practical survival knowledge while maintaining ritual form primarily due to cultural disruption, changing environmental contexts, or intentional simplification of transmitted content?',
    'Comparative analysis of knowledge loss patterns across different types of catastrophes (sudden vs. slow-onset disasters) and correlation with measures of cultural disruption, environmental change, and ritual simplification efforts.',
    'If loss is primarily due to cultural disruption or environmental change, the constraint may require adaptation rather than indicating functional decay; if due to intentional simplification, it suggests a strategic shift in what knowledge is considered transmittable through ritual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_loss_vs_form_persistence, empirical, 'Mechanism behind practical knowledge loss despite ritual form persistence').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__base_d2, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 20, 0.11).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 40, 0.12).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 60, 0.13).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 80, 0.14).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_survival__competence_transmission_reading__base_d2, theater_ratio, 100, 0.15).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 40, 0.42).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 60, 0.45).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 80, 0.47).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_survival__competence_transmission_reading__base_d2, base_extractiveness, 100, 0.48).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__base_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
