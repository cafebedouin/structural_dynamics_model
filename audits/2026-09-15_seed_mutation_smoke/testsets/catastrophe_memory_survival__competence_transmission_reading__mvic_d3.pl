% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mvic_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mvic_d3
 *   human_readable: Ritual as Competence Transmission Mechanism
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint models the reading of ritual as primarily encoding and
 *   transmitting practical survival knowledge—timing of planting/harvesting,
 *   resource management techniques, family care protocols, and environmental
 *   adaptation strategies. The Ossary Ferrymen's Guild bears significant
 *   costs (physical labor, emotional toll, time) without receiving practical
 *   knowledge benefits, creating asymmetric extraction. Diaspora communities
 *   benefit by gaining adaptive capacity through ritual participation, while
 *   tradition-bearing communities experience declining practical returns
 *   despite maintaining ritual form. The constraint requires active
 *   enforcement to prevent knowledge decay and maintain transmission
 *   fidelity.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: Primary target (organized/identity_locked) — bears extraction without benefit
 *   - Diaspora communities: Primary beneficiary (moderate/mobile) — gains adaptive survival knowledge
 *   - Tradition-bearing communities: Secondary target (organized/constrained) — pays costs with diminishing practical returns
 *   - Anthropologists: Analytical observer — sees full structure without participating
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 0.45).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 0.25).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, extractiveness, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, "Ritual as Competence Transmission Mechanism").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, "religious_studies/collective_memory").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__competence_transmission_reading__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 'ffae1694-0cd3-48fd-a110-3ac5f42a80d9').
narrative_ontology:cs_kernel_codification('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', distributed).
narrative_ontology:cs_authority_grounding('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', practice).
narrative_ontology:cs_reading_relation('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', catastrophe_memory_survival__symbol_survival_reading__mvic_d3, coexists_with).
narrative_ontology:cs_reading_relation('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, influences).
narrative_ontology:cs_axiom('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', foundational, practical_knowledge_is_primary_survival_function_of_ritual).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_function_of_ritual, holdable).
narrative_ontology:cs_axiom_grounding('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', practical_knowledge_is_primary_survival_function_of_ritual, empirically_contingent).
narrative_ontology:cs_created_at('ffae1694-0cd3-48fd-a110-3ac5f42a80d9', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, tradition_bearing_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, ossary_ferrymen_s_guild).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, practical_survival_knowledge_is_encoded_in_ritual).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Performs ritual duties involving the handling and transport of deceased community members. Receives no practical survival knowledge from the ritual; bears the physical, emotional, and temporal costs of maintaining the ritual form without gaining adaptive capacity. Exit is blocked by professional identity and guild obligations.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, ossary_ferrymen_s_guild, payer,
    organized, biographical, identity_locked, regional).

% Migrant communities that have detached from ancestral lands but retain ritual practices. Gain practical adaptive knowledge (timing, resource management, family protocols) through ritual participation, enhancing survival in new environments. Can modify or abandon rituals as circumstances change.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Communities maintaining ancestral rituals on traditional lands. Experience gradual erosion of practical survival knowledge within ritual forms while continuing to perform them. Bear the cost of maintaining increasingly symbolic practices that no longer confer adaptive advantages. Limited exit due to social cohesion pressures and identity ties.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, tradition_bearing_communities, payer,
    organized, generational, constrained, national).

% Academic researchers studying ritual as a vehicle for survival knowledge transmission. Document both practical content and symbolic forms but do not participate in ritual practice as members of the communities studied.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the reliable transmission of practical survival knowledge across generations and distances, ensuring community adaptation to environmental challenges.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, family protocols, adaptation strategies) from experienced elders and environmental observation to younger members and diaspora communities through ritual participation.
% ABSENT_VOICES: The Ossary Ferrymen's Guild would object if present, as they bear the ritual's costs without receiving its practical benefits. They are excluded from knowledge transmission despite their central role in ritual execution.
% DISAPPEARANCE_RATIONALE: If the ritual constraint vanished overnight, diaspora communities would lose a key mechanism for gaining adaptive survival knowledge, tradition-bearing communities would rapidly abandon practices no longer serving practical functions, and the Ossary Ferrymen's Guild would be relieved of burdensome duties. Knowledge transmission would become more diffuse and less reliable, increasing vulnerability to environmental shocks.
% FOUNDING_PROBLEM: Early human communities faced high mortality from environmental mismanagement due to lack of intergenerational knowledge transfer about seasonal cycles, resource availability, and danger avoidance.
% FOUNDING_PROBLEM_CORROBORATION: Environmental historians and ecological anthropologists attest that seasonal misjudgment remains a leading cause of pre-industrial community vulnerability, confirming the founding problem's persistence outside beneficiary communities.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 0.45, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mvic_d3_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.45) is moderate because while practical knowledge is transmitted, significant portions of ritual effort serve symbolic or boundary-maintenance functions with diminishing returns. Suppression (0.25) is low-to-moderate because exit options exist (especially for diaspora communities), though identity-locked roles like the Ossary Ferrymen's Guild face strong internal barriers. Theater ratio (0.1) is low because the practical knowledge transmission function remains largely intact and not heavily supplanted by performance. Accessibility collapse (0.7) is high because abandoning ritual risks losing access to encoded survival knowledge, especially in isolated communities. Resistance (0.3) is low-to-moderate because the constraint aligns with survival interests, though identity-locked participants may resist change due to professional obligations.
 *
 * PERSPECTIVAL GAP:
 *   From the Ossary Ferrymen's Guild's perspective, the constraint is pure extraction: they perform burdensome duties with no practical knowledge return. From diaspora communities' perspective, it is genuine coordination: they gain adaptive survival knowledge essential for survival in new environments. From tradition-bearing communities' perspective, it is declining coordination: they maintain form but lose practical utility. The engine computes these divergent effective extractions from the structural declarations.
 *
 * DIRECTIONALITY LOGIC:
 *   The Ossary Ferrymen's Guild is identity-locked (d ≈ 0.9) — they bear costs through professional obligation and cannot exit without losing livelihood and identity. Tradition-bearing communities are constrained (d ≈ 0.7) — they maintain ritual form due to social cohesion but gain diminishing practical returns. Diaspora communities are mobile beneficiaries (d ≈ 0.2) — they gain adaptive knowledge and can modify or abandon rituals as needed. The Ossary Ferrymen's Guild receives no practical knowledge, making them pure cost-bearers despite their central ritual role.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved mandatrophy because practical survival knowledge transmission remains partially functional, especially in diaspora communities. While some ritual forms have become symbolic, the core coordination function persists where practical knowledge is still encoded and transmitted. The Ossary Ferrymen's Guild bears costs without benefits, but the constraint still delivers adaptive knowledge to other seats, preventing full degradation into a piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_knowledge_decay_rate,
    'At what rate does practical survival knowledge decay within ritual forms when environmental conditions change rapidly?',
    'Longitudinal studies comparing ritual content with environmental records and measuring adaptive outcomes in communities facing rapid climate shifts.',
    'If decay is rapid, the constraint''s extractiveness increases over time as ritual becomes increasingly symbolic; if slow, practical knowledge transmission remains robust longer than expected.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_knowledge_decay_rate, empirical, 'Rate of practical knowledge erosion in ritual under environmental change').

omega_variable(
    ossary_ferrymen_knowledge_access,
    'Do the Ossary Ferrymen''s Guild members receive any practical survival knowledge through their ritual duties, despite the cost-bearing narrative?',
    'Ethnographic inquiry into whether ferrymen''s duties involve observation or participation in knowledge-encoding activities (e.g., route timing, seasonal awareness, body handling protocols that encode environmental timing).',
    'If they receive practical knowledge, the constraint''s asymmetric extraction is overstated; if not, their identity-locked cost-bearing role is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ossary_ferrymen_knowledge_access, empirical, 'Whether cost-bearers receive practical knowledge through ritual participation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mvic_d3, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
