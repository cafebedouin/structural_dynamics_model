% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mpvic_d3
 *   human_readable: Ritual as Practical Survival Knowledge Transmission
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint story models the competence_transmission_reading of the
 *   catastrophe_memory_survival kernel, where ritual encodes and transmits
 *   practical survival knowledge (timing, resource management, family
 *   protocols, adaptation strategies). The arrangement coordinates knowledge
 *   transmission but extracts effort from adolescents who bear the
 *   transmission burden without direct benefit, while diaspora communities
 *   gain adaptive capacity from the preserved knowledge. The claimed type is
 *   Rope due to genuine coordination function with minimal coercive overhead,
 *   though metrics show moderate extractiveness from the payer seats.
 *
 * KEY AGENTS:
 *   - adolescents: Primary target (powerless/identity_locked) — bears extraction
 *   - diaspora_communities: Primary beneficiary (organized/mobile) — benefits from constraint
 *   - communities_losing_practical_content: Secondary payer (moderate/constrained) — bears costs through lost adaptive capacity
 *   - cultural_anthropologists: Analytical observer — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 0.58).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 0.35).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, extractiveness, 0.58).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, "Ritual as Practical Survival Knowledge Transmission").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, '7722f387-b3e9-441b-8d3c-3159ca1870fb').
narrative_ontology:cs_kernel_codification('7722f387-b3e9-441b-8d3c-3159ca1870fb', distributed).
narrative_ontology:cs_authority_grounding('7722f387-b3e9-441b-8d3c-3159ca1870fb', practice).
narrative_ontology:cs_reading_relation('7722f387-b3e9-441b-8d3c-3159ca1870fb', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('7722f387-b3e9-441b-8d3c-3159ca1870fb', catastrophe_memory_survival__hybrid_encoding_reading, influences).
narrative_ontology:cs_axiom('7722f387-b3e9-441b-8d3c-3159ca1870fb', foundational, practical_survival_knowledge_is_primary).
narrative_ontology:cs_axiom_status(practical_survival_knowledge_is_primary, holdable).
narrative_ontology:cs_axiom_grounding('7722f387-b3e9-441b-8d3c-3159ca1870fb', practical_survival_knowledge_is_primary, empirically_contingent).
narrative_ontology:cs_axiom('7722f387-b3e9-441b-8d3c-3159ca1870fb', secondary, transmission_burden_is_justified_by_adaptive_value).
narrative_ontology:cs_axiom_status(transmission_burden_is_justified_by_adaptive_value, holdable).
narrative_ontology:cs_axiom_grounding('7722f387-b3e9-441b-8d3c-3159ca1870fb', transmission_burden_is_justified_by_adaptive_value, instrumental).
narrative_ontology:cs_created_at('7722f387-b3e9-441b-8d3c-3159ca1870fb', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, communities_losing_practical_content).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, adolescents).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, ritual_adaptive_value_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adolescents bear the burden of mastering practical survival protocols (timing, resource management, family protocols) through ritual participation before adulthood. They receive no direct benefits from the arrangement and cannot exit the transmission burden without social sanction or loss of cultural standing.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, adolescents, payer,
    powerless, biographical, identity_locked, local).

% Diaspora communities gain adaptive capacity through the practical survival knowledge encoded in rituals, using it to navigate displacement and maintain cultural continuity in new environments. They collect benefits from the arrangement without administering it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, diaspora_communities, beneficiary,
    organized, generational, mobile, global).

% Communities that maintain ritual form but lose practical survival content (e.g., due to assimilation, disruption, or knowledge decay) bear costs through reduced adaptive capacity and increased vulnerability to environmental stressors. They are constrained in their ability to recover the lost practical knowledge.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, communities_losing_practical_content, payer,
    moderate, generational, constrained, local).

% Cultural anthropologists study the ritual as a system of practical knowledge transmission, analyzing its adaptive value and transmission mechanisms without bearing costs or collecting benefits from the arrangement.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the transmission of practical survival knowledge across generations within a community, ensuring that timing, resource management, family protocols, and adaptation strategies are preserved and shared.
% TRANSFER_FUNCTION: Moves practical survival knowledge from elder knowledge-holders to adolescents through ritual participation, with diaspora communities benefiting from the preserved knowledge in displaced contexts.
% ABSENT_VOICES: Adolescents who resist the transmission burden and elders who question the practical value of certain rituals are absent from formal transmission spaces; their critiques are often suppressed as disrespect to tradition.
% DISAPPEARANCE_RATIONALE: If the ritual transmission of practical survival knowledge vanished overnight, communities would lose adaptive strategies for environmental challenges, diaspora groups would struggle to maintain cultural continuity in new environments, and adolescents would face increased vulnerability due to lack of transmitted protocols.
% FOUNDING_PROBLEM: Early human communities faced high mortality from environmental mismanagement, poor resource timing, and disrupted family cohesion during catastrophes, requiring a reliable mechanism to transmit hard-won survival knowledge.
% FOUNDING_PROBLEM_CORROBORATION: Disaster response agencies and indigenous knowledge cooperatives attest that practical survival knowledge transmitted through ritual remains critical for community resilience, particularly in climate-vulnerable regions.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 0.58, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.58) because adolescents bear significant effort to master protocols but gain indirect cultural standing; suppression is low (0.35) as participation is largely motivated by cultural identity and community belonging rather than coercion; theater_ratio is low (0.28) indicating the practical knowledge transmission function remains dominant over performative elements. Measurements show gradual increase in extractiveness over time as knowledge decay in some communities increases the relative burden on transmission systems.
 *
 * PERSPECTIVAL GAP:
 *   From the adolescents' position, the arrangement feels like an obligatory burden with deferred cultural returns; from diaspora communities, it is a valuable adaptive resource requiring no direct effort; from communities losing practical content, it is a frustrating shell of practice without substance. These divergent experiences drive the per-seat classification divergence the engine computes.
 *
 * DIRECTIONALITY LOGIC:
 *   Adolescents are full targets (d ≈ 1.0) as they bear the transmission burden without direct benefits and are identity_locked — exit would mean loss of cultural standing and social sanction. Diaspora communities are beneficiaries (d ≈ 0.0) as they gain adaptive capacity without administering the ritual. Communities losing practical content are constrained targets (d ≈ 0.7) as they suffer costs from lost knowledge but maintain some ritual participation. The identity_locked exit for adolescents amplifies their effective extraction despite moderate base extractiveness.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement avoids mandatrophy because the practical knowledge transmission function remains valuable — communities actively maintain rituals for their adaptive utility, not just performative continuity. The claimed Rope type reflects this balance: coordination function persists with extraction limited to the transmission burden rather than exploitative rent-seeking.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_vs_symbolic_knowledge_balance,
    'What is the structural balance between practical survival knowledge and symbolic identity content in the ritual, and how does this affect the transmission burden on adolescents?',
    'Comparative analysis of ritual content across cultures, measuring the proportion of practical survival elements (timing, resource management, protocols) versus symbolic elements (myths, emblems, boundary markers) and correlating with adolescent transmission burden metrics.',
    'If practical knowledge dominates, the constraint leans toward Rope with moderate extractiveness; if symbolic content dominates, it shifts toward Snare as adolescents bear burden for identity maintenance without practical returns.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_vs_symbolic_knowledge_balance, empirical, 'Balance of practical versus symbolic knowledge in ritual transmission').

omega_variable(
    identity_locked_transmission_burden,
    'Is the identity_locked exit option for adolescents primarily driven by professional identity (career path in knowledge transmission), relational identity (family/community role dependence), ideological identity (worldview making exit unthinkable), or institutional identity (the community has ''become'' its function)?',
    'Longitudinal studies tracking adolescents who exit ritual participation, measuring changes in identity markers, social integration, and practical knowledge retention post-exit.',
    'If driven by ideological or institutional identity, the effective extraction is higher than structural suggests due to internalized suppression; if driven by relational or professional identity, exit options may be more viable than identity_locked suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_transmission_burden, conceptual, 'Nature of identity_locked mechanism for adolescents in knowledge transmission').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 20, 0.24).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 30, 0.26).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 40, 0.27).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, theater_ratio, 50, 0.28).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 20, 0.54).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 30, 0.56).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, base_extractiveness, 50, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__mpvic_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
