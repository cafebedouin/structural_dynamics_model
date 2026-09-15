% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mpvic_d2
 *   human_readable: Ritual as Competence Transmission System
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint reading views ritual as a system for encoding and
 *   transmitting practical survival knowledge — timing of seasonal
 *   migrations, identification of edible/resources, family conflict
 *   resolution protocols, and adaptation strategies — through embodied
 *   practice and repetition. The system operates in pre-literate or
 *   low-literacy contexts where written knowledge transfer is unreliable.
 *   Adolescents bear the cognitive burden of mastering complex protocols
 *   before adulthood, while diaspora communities gain adaptive capacity from
 *   this knowledge in displacement contexts. The claim is that this is
 *   fundamentally a coordination mechanism (Rope) for solving
 *   intergenerational knowledge transfer, though extraction occurs as
 *   adolescents bear transmission costs without direct benefit.
 *
 * KEY AGENTS:
 *   - adolescents: powerless/trapped identity_locked — bears transmission burden
 *   - diaspora_communities: organized/mobile — gains adaptive capacity from transmitted knowledge
 *   - elders_and_knowledge_keepers: organized/constrained — administers transmission without extraction
 *   - communities_losing_practical_content: powerless/trapped — maintains form without practical content
 *   - anthropological_observers: analytical/analytical — studies the system externally
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 0.58).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 0.42).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, extractiveness, 0.58).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, "Ritual as Competence Transmission System").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, "religious_studies/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, '979b09ab-5813-42d1-8e80-5c6f98094731').
narrative_ontology:cs_kernel_codification('979b09ab-5813-42d1-8e80-5c6f98094731', fixed_text).
narrative_ontology:cs_authority_grounding('979b09ab-5813-42d1-8e80-5c6f98094731', lineage).
narrative_ontology:cs_interpretation_layer_present('979b09ab-5813-42d1-8e80-5c6f98094731').
narrative_ontology:cs_reading_relation('979b09ab-5813-42d1-8e80-5c6f98094731', catastrophe_memory_survival__symbol_survival_reading__mpvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('979b09ab-5813-42d1-8e80-5c6f98094731', catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, influences).
narrative_ontology:cs_axiom('979b09ab-5813-42d1-8e80-5c6f98094731', foundational, practical_knowledge_is_primary_survival_mechanism).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('979b09ab-5813-42d1-8e80-5c6f98094731', practical_knowledge_is_primary_survival_mechanism, empirically_contingent).
narrative_ontology:cs_axiom('979b09ab-5813-42d1-8e80-5c6f98094731', foundational, ritual_form_without_practical_content_is_maladaptive).
narrative_ontology:cs_axiom_status(ritual_form_without_practical_content_is_maladaptive, holdable).
narrative_ontology:cs_axiom_grounding('979b09ab-5813-42d1-8e80-5c6f98094731', ritual_form_without_practical_content_is_maladaptive, empirically_contingent).
narrative_ontology:cs_reference_frame('979b09ab-5813-42d1-8e80-5c6f98094731', pre_literate_survival_knowledge_transmission).
narrative_ontology:cs_drift_state('979b09ab-5813-42d1-8e80-5c6f98094731', contemporary_displacement_contexts, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('979b09ab-5813-42d1-8e80-5c6f98094731', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, diaspora_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, adolescents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bear the burden of mastering and transmitting complex ritual protocols before adulthood, receiving no direct benefit while carrying cognitive and temporal costs that limit other educational pursuits.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, adolescents, payer,
    powerless, biographical, identity_locked, local).

% Gain adaptive capacity through transmitted practical knowledge (timing, resource management, family protocols) that enables survival in displacement contexts, though they do not administer the ritual system itself.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, diaspora_communities, beneficiary,
    organized, generational, mobile, global).

% Administer and enforce ritual transmission standards, ensuring protocols are taught correctly but gaining no material extraction from the system's operation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, elders_and_knowledge_keepers, agenda_setter,
    organized, generational, constrained, local).

% Maintain ritual form while losing practical survival knowledge content, unable to access the adaptive benefits due to knowledge discontinuity, and lacking power to revive the competence transmission function.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, communities_losing_practical_content, excluded,
    powerless, biographical, trapped, local).

% Study ritual systems as encoders of practical survival knowledge, analyzing transmission mechanisms without participating in or administering the constraint.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, anthropological_observers, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of transmitting complex, context-dependent survival knowledge across generations in pre-literate or low-literacy societies where written records are unreliable or unavailable.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing of migrations, resource identification, family conflict protocols, adaptation strategies) from knowledgeable elders to adolescents through embodied practice and repetition.
% ABSENT_VOICES: Communities that have lost practical knowledge while maintaining ritual form would object if present; they are excluded due to knowledge discontinuity and lack of power to revive transmission.
% DISAPPEARANCE_RATIONALE: If the ritual transmission system vanished overnight, practical survival knowledge would degrade rapidly in oral societies, leading to maladaptive resource use, increased vulnerability to environmental shocks, and loss of context-specific adaptation strategies that took generations to develop.
% FOUNDING_PROBLEM: The need to transmit life-saving practical knowledge across generations without reliable writing systems or external records in environments where survival depends on context-specific timing, resource management, and adaptive strategies.
% FOUNDING_PROBLEM_CORROBORATION: Disaster response agencies and ethnographic studies of indigenous communities attest that ritual-encoded practical knowledge remains critical for survival in context-specific environments, particularly where climate adaptation requires localized knowledge not captured in written records.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 0.58, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.58) because while adolescents bear significant cognitive and opportunity costs in learning rituals, the system provides genuine coordination value by preserving context-specific survival knowledge that would otherwise be lost. Suppression is moderate-low (0.42) because exit is primarily blocked by identity fusion and knowledge discontinuity rather than overt coercion — alternatives exist but are cognitively inaccessible due to identity-locked transmission burden. Theater ratio is low (0.15) because the practical knowledge function remains largely intact; there is minimal performative drift from the original survival purpose. Resistance is low (0.22) because the constraint is generally accepted as culturally valuable, with pushback mainly coming from those who have lost practical knowledge but lack power to revive the system. Accessibility collapse is high (0.68) because once the ritual system is understood as the primary knowledge transmission mechanism, alternative methods (written records, external education) are often seen as inadequate or illegitimate for context-specific survival knowledge.
 *
 * PERSPECTIVAL GAP:
 *   From the adolescent position, the constraint feels like an imposed cognitive burden with delayed or diffuse benefits; from the elder/knowledge keeper position, it feels like a meaningful cultural duty preserving vital knowledge; from the diaspora community position, it feels like a valuable adaptive resource. These divergent experiences stem from different structural relationships to the knowledge transfer function and exit options, which the engine computes from the declared beneficiary/payer roles and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Adolescents are structural targets (d ≈ 0.7-0.8) due to identity-locked exit options and direct cost-bearing without benefit. Diaspora communities are beneficiaries (d ≈ 0.2-0.3) as they gain adaptive capacity without administering the system. Elders/knowledge keepers are agenda-setters with near-symmetric directionality (d ≈ 0.4-0.5) as they administer the system but gain no material extraction. Communities losing practical content are excluded and trapped (d ≈ 0.8-0.9) due to identity barriers and knowledge discontinuity preventing access to the transmission system.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows low signs of mandatrophy because its core function (transmitting practical survival knowledge) remains operationally intact in many contexts, particularly where environmental adaptation requires localized knowledge. The low theater ratio (0.15) indicates minimal drift from the original survival purpose into pure performance. There is no evidence that the system persists mainly for theatrical compliance — when knowledge transmission fails, communities actively seek to revive practical content rather than maintain empty forms.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_vs_symbolic_knowledge_balance,
    'What is the actual balance between practical survival knowledge and symbolic identity content in ritual transmission across different cultural and environmental contexts?',
    'Comparative ethnographic analysis of ritual content across societies with varying environmental pressures, literacy rates, and displacement histories, coding for practical vs. symbolic elements.',
    'If practical knowledge dominates in high-stress/low-literacy contexts, this reading gains strength; if symbolic content is primary even in practical contexts, the hybrid or symbol-survival readings may be more accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_vs_symbolic_knowledge_balance, empirical, 'Empirical balance of practical versus symbolic knowledge in ritual systems').

omega_variable(
    identity_locked_transmission_burden,
    'Is the identity-locked nature of adolescent transmission burden primarily due to professional identity fusion (career path dependence in knowledge-keeping roles) or religious identity (worldview making exit unthinkable)?',
    'Longitudinal studies of individuals who leave knowledge-keeping roles, measuring whether identity distress stems from loss of professional role or religious cosmology, and tracking post-exit knowledge retention.',
    'If professional identity dominates, interventions could focus on role transition support; if religious identity dominates, knowledge transmission may be more resistant to change even with secular alternatives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_transmission_burden, conceptual, 'Nature of identity-locking in adolescent knowledge transmission burden').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 10, 0.11).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 20, 0.12).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 30, 0.13).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 40, 0.14).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 40, 0.56).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, base_extractiveness, 50, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__mpvic_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
