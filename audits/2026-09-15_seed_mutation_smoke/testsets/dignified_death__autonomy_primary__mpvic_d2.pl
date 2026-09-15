% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mpvic_d2, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: dignified_death__autonomy_primary__mpvic_d2
 *   human_readable: Autonomy Primary Constraint on Dignified Death
 *   domain: bioethics/medical_law
 *
 * SUMMARY:
 *   This constraint represents the autonomy-primary reading of the dignified
 *   death kernel, where dignity is grounded in self-determination and the
 *   suffering individual holds final authority over timing and method of
 *   death. The arrangement legally permits assisted death under strict
 *   eligibility criteria, creating a structure that coordinates access to a
 *   medical procedure while extracting compliance from clinicians and
 *   imposing burdens on those denied exit. The claimed type is tangled_rope
 *   because the constraint genuinely coordinates access to a desired medical
 *   option for beneficiaries while extracting through eligibility gatekeeping
 *   and compelled participation, requiring active enforcement to maintain the
 *   balance between coordination and asymmetric extraction.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d2, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__mpvic_d2, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mpvic_d2, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d2, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d2, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d2, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mpvic_d2, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mpvic_d2, "Autonomy Primary Constraint on Dignified Death").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mpvic_d2, "bioethics/medical_law").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mpvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mpvic_d2, 'edc99d92-4989-471c-a13f-668011498b55').
narrative_ontology:cs_kernel_codification('edc99d92-4989-471c-a13f-668011498b55', formalized).
narrative_ontology:cs_authority_grounding('edc99d92-4989-471c-a13f-668011498b55', extraction).
narrative_ontology:cs_interpretation_layer_present('edc99d92-4989-471c-a13f-668011498b55').
narrative_ontology:cs_reading_relation('edc99d92-4989-471c-a13f-668011498b55', dignified_death__sanctity_primary__mpvic_d2, forecloses).
narrative_ontology:cs_reading_relation('edc99d92-4989-471c-a13f-668011498b55', dignified_death__relational_autonomy__mpvic_d2, coexists_with).
narrative_ontology:cs_axiom('edc99d92-4989-471c-a13f-668011498b55', foundational, individual_final_authority_over_death).
narrative_ontology:cs_axiom_status(individual_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('edc99d92-4989-471c-a13f-668011498b55', individual_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('edc99d92-4989-471c-a13f-668011498b55', foundational, self_determination_as_dignity).
narrative_ontology:cs_axiom_status(self_determination_as_dignity, holdable).
narrative_ontology:cs_axiom_grounding('edc99d92-4989-471c-a13f-668011498b55', self_determination_as_dignity, deontological).
narrative_ontology:cs_created_at('edc99d92-4989-471c-a13f-668011498b55', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mpvic_d2, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mpvic_d2, autonomous_agent).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d2, denied_exit_individuals).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d2, conscientious_clinicians).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d2, self_determination_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d2, bodily_integrity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises final authority over timing and method of death when legally permitted; benefits from self-determination but bears procedural burdens and jurisdictional variability in access.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d2, autonomous_agent, beneficiary,
    moderate, biographical, mobile, national).

% Suffering individuals whose requests for assisted death are denied by law or institutional policy, forced to endure prolonged suffering against their will, with no legal exit to the desired outcome.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d2, denied_exit_individuals, payer,
    powerless, biographical, trapped, national).

% Clinicians who object to participating in assisted death on moral or religious grounds; face professional pressure, potential marginalization, or career exit if compelled to act against conscience or if they refuse and are excluded from certain roles.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d2, conscientious_clinicians, payer,
    organized, biographical, constrained, national).

% Sets eligibility criteria, procedural safeguards, and reporting requirements for assisted death; enforces compliance through licensing and institutional oversight; collects no direct benefit but derives authority from upholding the legal framework.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d2, state_regulator, agenda_setter,
    institutional, generational, arbitrage, national).

% Evaluates clinician compliance with assisted death laws, investigates complaints, and issues guidance on ethical practice; neither benefits nor bears direct costs but shapes implementation through interpretation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d2, medical_board, observer,
    organized, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legally sanctioned pathway for individuals to exercise self-determination over the timing and method of death, reducing clandestine or unsafe attempts.
% TRANSFER_FUNCTION: Moves decision authority from medical paternalism to the suffering individual, transferring the power to authorize life-termination procedures from clinicians to the patient under strict eligibility criteria.
% ABSENT_VOICES: Individuals with disabilities who fear devaluation of life, and religious communities who oppose assisted death on theological grounds, are often excluded from deliberative spaces where eligibility criteria are set.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, suffering individuals would lose legal access to assisted death, potentially increasing clandestine attempts or prolonged suffering; clinicians would regain full discretion over end-of-life decisions; state regulation of the practice would cease, leaving practice to professional norms and individual conscience.
% FOUNDING_PROBLEM: Early medical practice lacked consistent legal frameworks for assisted dying, leading to inconsistent practices, fear of prosecution for clinicians, and unequal access for suffering individuals seeking self-determination at life's end.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocacy groups and palliative care associations attest that the founding problem of unequal access and legal uncertainty remains live, citing ongoing jurisdictional disparities and reports of clinicians facing legal ambiguity in assisted death cases.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mpvic_d2, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mpvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) reflects the burden on clinicians and denied individuals relative to the benefit exercised by autonomous agents; suppression (0.68) reflects legal penalties for non-compliance and institutional barriers to access; theater ratio (0.41) indicates that while eligibility review and reporting have real functions, a substantial share of enforcement activity defends the gatekeeping function itself rather than patient safety. Measurements were taken on a shared time grid to ensure temporal alignment for drift detection.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary's seat, the constraint enables self-determination and reduces suffering through legal access; from the payer seats, the same structure operates as enforced extraction — clinicians are compelled to participate or leave the profession, and denied individuals are forced to endure suffering against their will. The engine computes this divergence from the structural data — the autonomy-primary reading sees the constraint as tangled_rope due to the entanglement of coordination (access provision) and extraction (gatekeeping and compelled participation).
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous agent is the beneficiary (exercises final authority, gains self-determination — d near beneficiary end). Denied exit individuals are victims (trapped in suffering, no legal exit — d near target end). Conscientious clinicians are victims (constrained exit due to professional role, bear burdens of compliance or career cost — d near target end). The state regulator is the agenda-setter (sets and enforces rules — d near beneficiary end due to authority and arbitrage exit). The medical board is an observer (analytical seat, neither collecting nor paying).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved mandatrophy; the autonomy-primary framing remains live and contested, with the founding problem of unequal access and legal uncertainty persisting. If the mandate (self-determination at life's end) had been fully realized through universal access and no professional compulsion, the constraint might evolve toward a scaffold or rope — but as eligibility criteria vary and conscientious objection creates professional tension, the arrangement persists in its entangled state.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    commuter_kernel_disagreement,
    'What is the structural location of disagreement between the autonomy_primary and sanctity_primary readings of the dignified_death kernel?',
    'Examine whether the core disagreement centers on the moral status of life (sanctity) versus the moral status of agency (autonomy), and whether this disagreement is irreconcilable within a single ethical framework.',
    'If the disagreement is foundational and irreconcilable, the autonomy_primary reading forecloses the sanctity_primary reading; if reconcilable through procedural safeguards, they may coexist.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(commuter_kernel_disagreement, conceptual, 'Whether the autonomy-sanctity disagreement is foundational or procedural.').

omega_variable(
    relational_autonomy_interface,
    'How does the autonomy_primary reading structurally relate to the relational_autonomy reading in the dignified_death kernel?',
    'Determine whether the autonomy_primary view of individual final authority logically excludes distributed decision-making in the relational_autonomy view, or whether both can be held simultaneously in different contexts or by different actors.',
    'If individual final authority is incompatible with distributed authority, the readings foreclose each other; if they address different decision levels (individual vs. familial), they may coexist or influence each other.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(relational_autonomy_interface, conceptual, 'Structural relationship between individual and relational autonomy readings.').

omega_variable(
    clinician_conscience_boundary,
    'To what extent can conscientious objection be accommodated without undermining the autonomy_primary principle of individual final authority?',
    'Analyze jurisdictions with robust conscience protections: if access remains timely and equitable despite objection opt-outs, the boundary is permeable; if access is significantly delayed or denied, the constraint extracts through compelled participation.',
    'If conscience protections create de facto barriers to access, the constraint operates as extraction on both patients (delayed exit) and clinicians (career cost); if access is preserved, the extraction burden on clinicians is mitigated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(clinician_conscience_boundary, empirical, 'Whether conscientious objection functions as a structural barrier to assisted death access.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mpvic_d2, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 0, 0.25).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 5, 0.29).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 10, 0.33).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 15, 0.37).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mpvic_d2, theater_ratio, 20, 0.41).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mpvic_d2, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__mpvic_d2, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mpvic_d2, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__mpvic_d2, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mpvic_d2, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 5, 0.55).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mpvic_d2, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
