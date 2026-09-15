% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, []).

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
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__msun_d1
 *   human_readable: Catastrophe Memory Survival - Hybrid Encoding Reading
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint story models the hybrid encoding reading of catastrophe
 *   memory survival, where ritual operates on dual registers: symbolic
 *   boundary-maintenance and embedded practical knowledge, with survival
 *   depending on both. The constraint is structured as a low-extraction
 *   coordination mechanism that enables communities to maintain integrated
 *   ritual practices without requiring theoretical resolution of the
 *   symbolic-practical distinction. The sunset clause reflects an explicit
 *   expiry under the arrangement's own terms: termination on 31 December 2031
 *   unless affirmatively renewed. The beneficiary is surviving communities
 *   that gain resilience from the dual-register function. The excluded
 *   analysts represent those who insist on binary classification, thereby
 *   obscuring the hybrid mechanism. The cultural heritage institutions serve
 *   as analytical observers documenting the practice.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 0.15).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 0.1).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, extractiveness, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, "Catastrophe Memory Survival - Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, "religious_studies/collective_memory/ritual_practice").

narrative_ontology:has_sunset_clause(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 'f2724608-97d6-444b-b8f6-b3beb4b23c90').
narrative_ontology:cs_kernel_codification('f2724608-97d6-444b-b8f6-b3beb4b23c90', distributed).
narrative_ontology:cs_authority_grounding('f2724608-97d6-444b-b8f6-b3beb4b23c90', practice).
narrative_ontology:cs_reading_relation('f2724608-97d6-444b-b8f6-b3beb4b23c90', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('f2724608-97d6-444b-b8f6-b3beb4b23c90', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('f2724608-97d6-444b-b8f6-b3beb4b23c90', foundational, symbolic_and_practical_registers_are_interdependent).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_interdependent, holdable).
narrative_ontology:cs_axiom_grounding('f2724608-97d6-444b-b8f6-b3beb4b23c90', symbolic_and_practical_registers_are_interdependent, empirically_contingent).
narrative_ontology:cs_axiom('f2724608-97d6-444b-b8f6-b3beb4b23c90', foundational, survival_depends_on_unsplit_transmission).
narrative_ontology:cs_axiom_status(survival_depends_on_unsplit_transmission, holdable).
narrative_ontology:cs_axiom_grounding('f2724608-97d6-444b-b8f6-b3beb4b23c90', survival_depends_on_unsplit_transmission, empirically_contingent).
narrative_ontology:cs_created_at('f2724608-97d6-444b-b8f6-b3beb4b23c90', '2026-07-25T10:30:00Z').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, surviving_communities).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, dual_register_survival_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that simultaneously preserve symbolic identity and transmit practical survival knowledge for catastrophe adaptation; benefit from both registers without requiring theoretical separation of the two functions.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, surviving_communities, beneficiary,
    organized, generational, mobile, global).

% Academic researchers who insist ritual must be classified as either purely symbolic or purely practical, thereby obscuring its hybrid function and hindering holistic understanding of its survival mechanisms.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, analysts_forcing_binary_classification, excluded,
    moderate, biographical, mobile, global).

% Document and catalog ritual practices for preservation, often prioritizing either symbolic or practical dimensions based on disciplinary biases, but do not directly bear costs or collect gains from the constraint's operation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, cultural_heritage_institutions, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves both symbolic boundary-maintenance and embedded practical knowledge as interdependent components of cultural survival in catastrophe-prone contexts.
% TRANSFER_FUNCTION: Moves attention, labor, and interpretive focus from analysts seeking binary classification toward communities maintaining integrated ritual practice, without material transfer.
% ABSENT_VOICES: Communities that have lost hybrid encoding due to colonial disruption or modernization pressures; they would attest to the functional integrity of the dual-register model but are absent from academic discourse.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding constraint vanished overnight, surviving communities would lose the integrated framework that binds symbolic identity to practical adaptation, leading to fragmented transmission where either symbolic practice persists without functional knowledge or practical knowledge is transmitted without cultural continuity, ultimately reducing resilience to catastrophe.
% FOUNDING_PROBLEM: Early human societies faced recurrent catastrophes requiring both symbolic cohesion for group solidarity and practical knowledge for immediate survival, but lacked a unified mechanism to ensure both were preserved across generations.
% FOUNDING_PROBLEM_CORROBORATION: Disaster anthropology and indigenous knowledge systems attest that the founding problem is still live, citing ongoing vulnerability to climate-related disasters and the continued efficacy of ritually encoded adaptive practices in multiple regions.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15) because the constraint imposes minimal cost — communities benefit from integrated practice without significant overhead. Suppression is low (0.10) as participation is voluntary and alternatives are not actively blocked. Theater ratio is negligible (0.05) indicating minimal performative deviation from functional integrity. Accessibility collapse is moderate (0.20) as alternative transmission methods exist but are less effective for holistic survival. Resistance is minimal (0.05) as the constraint aligns with community interests and faces little opposition. The temporal measurements show extremely gradual increases across all metrics, reflecting slow institutionalization of hybrid encoding awareness without significant drift toward extraction or suppression.
 *
 * PERSPECTIVAL GAP:
 *   From the communities' perspective, the constraint is a seamless coordination tool that enhances survival without extraction. From the analysts' perspective, the same structure appears as a fragmented practice requiring artificial separation into symbolic and practical components, leading to misdiagnosis of its function. The engine computes this divergence from the structural data — beneficiaries experience low effective extraction, while excluded analysts perceive a need for intervention that does not align with the constraint's actual operation.
 *
 * DIRECTIONALITY LOGIC:
 *   Surviving communities are structural beneficiaries (low directionality): they gain coordinated access to both symbolic and practical survival registers through ritual practice, with the constraint subsidizing their adaptive capacity. Analysts forcing binary classification are excluded, not victimized — they bear no direct costs but are structurally unable to perceive the hybrid mechanism due to disciplinary framing. Cultural heritage institutions are analytical observers with no material stake. The directionality derivation from beneficiary declarations places communities near the beneficiary end (d ≈ 0.15), analysts in a neutral/excluded position, and observers at analytical exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy by maintaining a genuine coordination function: it solves the real problem of preserving both symbolic and practical knowledge for catastrophe survival. The hybrid encoding is not a cover for extraction but an adaptive integration that increases resilience. The sunset clause ensures the arrangement remains transitional by design, preventing inertial persistence. There is no asymmetric benefit capture — gains are diffuse across communities maintaining the practice, and no agenda-setter role exists to administer or enforce the constraint, further reducing extraction potential.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    hybrid_mechanism_opacity,
    'To what extent is the hybrid encoding mechanism opaque to external observation due to its embedded, practice-dependent nature?',
    'Longitudinal participatory observation combining ethnographic detail with disaster outcome tracking to trace how symbolic and practical registers co-function in real-time catastrophe response.',
    'If highly opaque, the constraint''s coordination function may be underestimated by external analysts, leading to mischaracterization as purely symbolic or purely practical; if transparent, the dual-register model is robust to analytical scrutiny.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hybrid_mechanism_opacity, empirical, 'Whether the hybrid encoding mechanism is accessible to external observation or requires participatory practice to discern.').

omega_variable(
    binary_classification_pressure,
    'Does academic and institutional pressure to classify ritual as either symbolic or practical actively degrade the transmission of hybrid encoding in surviving communities?',
    'Comparative study of ritual transmission fidelity in communities exposed to binary classification frameworks versus those operating outside such analytical frameworks, controlling for disaster exposure and modernization pressures.',
    'If pressure degrades transmission, the excluded analysts function as an indirect victim set through epistemic harm; if not, their exclusion remains a framing issue without material consequence to the constraint''s operation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(binary_classification_pressure, conceptual, 'Whether the exclusion of analysts forcing binary classification constitutes active harm to the constraint''s coordination function or merely a misalignment of analytical frameworks.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, 0, 31).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, theater_ratio, 0, 0.02).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, theater_ratio, 10, 0.03).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, theater_ratio, 20, 0.04).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_tr_t31, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, theater_ratio, 31, 0.05).

% Extraction over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, base_extractiveness, 10, 0.13).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, base_extractiveness, 20, 0.14).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_be_t31, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, base_extractiveness, 31, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_su_t0, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_su_t10, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, suppression_requirement, 10, 0.09).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_su_t20, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, suppression_requirement, 20, 0.09).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__msun_d1_su_t31, catastrophe_memory_survival__hybrid_encoding_reading__msun_d1, suppression_requirement, 31, 0.1).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
